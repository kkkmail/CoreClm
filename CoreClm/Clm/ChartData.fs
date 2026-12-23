namespace Clm

open System
open Softellect.Sys.Core
open Softellect.Sys.Primitives
open Softellect.DistributedProcessing.Primitives.Common
open Clm.Substances
open Clm.ModelParams
open ClmSys.ContGenPrimitives
open ClmSys.ModelPrimitives
open Clm.CalculationData
open ClmSys.SolverData
open ClmSys.SolverRunnerPrimitives

module ChartData =

    type TotalSubstData =
        {
            totalData : SubstanceAmount
            minData : SubstanceAmount
            foodData : SubstanceAmount option
            wasteData : SubstanceAmount option
            levelData : array<SubstanceAmount>
        }


    type ChartType =
        | PlotAminoAcids
        | PlotEnantiomericExcess
        | PlotTotalSubst


    type ChartInitData =
        {
            modelDataId : ModelDataId
            defaultValueId : ClmDefaultValueId
            binaryInfo : BinaryInfo
            y0 : InitialConcentration
            tEnd : EvolutionTime
            description : ModelDescription option
        }


    /// The time of a slice as the solver reports it. A decimal holds fewer digits of it, so it is not an EvolutionTime.
    type SliceTime =
        | SliceTime of double

        member this.value = let (SliceTime v) = this in v
        member this.toEvolutionTime : EvolutionTime = this.value |> decimal |> EvolutionTime


    type ChartSliceData =
        {
            t : SliceTime
            aminoAcidsData : array<SubstanceAmount>
            enantiomericExcess : array<EnantiomericExcess>
            totalSubst : TotalSubstData
            sugarData : SubstanceAmount option
            sugarEe : EnantiomericExcess option
            eeData : EeData
        }

        static member create (i : BinaryInfo) (t : SliceTime) (xInput : SubstanceAmounts) (eeData : EeData) : ChartSliceData =
            let amounts = xInput.toNonNegative
            let x = amounts.value
            let totals = i.getTotals amounts

            let getCorrectLD li di =
                let l = if li > 0.0 then li else 0.0
                let d = if di > 0.0 then di else 0.0
                (l, d)

            let getTotal li di =
                let (l, d) = getCorrectLD li di
                l + d |> SubstanceAmount

            let getEe li di =
                let (l, d) = getCorrectLD li di
                (if (l + d) > 0.0 then (l - d) / (l + d) else 0.0) |> EnantiomericExcess

            let getZ f = i.allSubstData.allInd.TryFind (f Z |> ChiralSug) |> Option.bind (fun i -> x.[i.value] |> Some)

            let (z, eeZ) =
                    match getZ Ls, getZ Rs with
                    | Some l, Some d -> getTotal l d |> Some, getEe l d |> Some
                    | _ -> None, None

            {
                t = t
                aminoAcidsData = totals |> List.map (fun e -> getTotal e.leftTotal.value e.rightTotal.value) |> Array.ofList
                enantiomericExcess = totals |> List.map (fun e -> getEe e.leftTotal.value e.rightTotal.value) |> Array.ofList

                totalSubst =
                    let foodIdx = i.allSubstData.allInd.TryFind (AchiralSubst.Food |> Simple)
                    let wasteIdx = i.allSubstData.allInd.TryFind (AchiralSubst.Waste |> Simple)

                    let levelData level =
                        let levelSubst =
                            i.allSubstData.allSubst
                            |> List.filter (fun s -> s.length = level)
                            |> List.map (fun s -> i.allSubstData.allInd.[s].value)

                        levelSubst |> List.sumBy (fun i -> (double level) * x.[i]) |> SubstanceAmount

                    {
                        totalData = i.getTotalSubst amounts
                        minData = xInput.value |> Array.min |> SubstanceAmount // Here we want to watch for negative values in the input data.
                        foodData = Option.bind (fun (i : SubstanceIndex) -> x.[i.value] |> SubstanceAmount |> Some) foodIdx
                        wasteData = Option.bind (fun (i : SubstanceIndex) -> x.[i.value] |> SubstanceAmount |> Some) wasteIdx
                        levelData = [| for level in 1..i.maxPeptideLength.length -> levelData level |]
                    }

                sugarData = z
                sugarEe = eeZ
                eeData = eeData
            }

        static member defaultValue =
            {
                t = SliceTime 0.0
                aminoAcidsData = [| SubstanceAmount 0.0 |]
                enantiomericExcess = [| EnantiomericExcess.zero |]
                totalSubst =
                    {
                        totalData = SubstanceAmount 0.0
                        minData = SubstanceAmount 0.0
                        foodData = None
                        wasteData = None
                        levelData = [| SubstanceAmount 0.0 |]
                    }
                sugarData = None
                sugarEe = None
                eeData = EeData.defaultValue
            }

        member csd.maxEe : EnantiomericExcess =
            csd.enantiomericExcess
            |> Array.map (fun e -> abs e.value)
            |> Array.max
            |> EnantiomericExcess


    type ChartData =
        {
            startedOn : StartedOn
            initData : ChartInitData
            allChartData : list<ChartSliceData>
        }

        static member create i =
            {
                startedOn = StartedOn DateTime.Now
                initData = i
                allChartData = []
            }

        /// Last calculated value of tEnd.
        member cd.tLast : EvolutionTime =
            match cd.allChartData |> List.tryHead with
            | Some c -> c.t.toEvolutionTime
            | None -> EvolutionTime 0.0m

        member cd.progress =
            let tEnd = cd.initData.tEnd.value
            min (max (if tEnd > 0.0m then cd.tLast.value / tEnd else 0.0m) 0.0m) 1.0m

        member cd.eeData =
            match cd.allChartData |> List.tryHead with
            | Some c -> c.eeData
            | None -> EeData.defaultValue


    type ChartDataUpdater () =
        interface IUpdater<ChartInitData, ChartSliceData, ChartData> with
            member _.init i = ChartData.create i
            member _.add a m = { m with allChartData = a :: m.allChartData }
