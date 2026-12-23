namespace FredholmSolver

open Clm.ChartData
open Clm.Substances
open FredholmSolver.EeInfIntModel
open System
open FredholmSolver.Kernel
open FredholmSolver.EeInfDiffModel
open Softellect.Sys.Core
open Softellect.Sys.Primitives
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.Math.Primitives
open Softellect.Math.Models
open Softellect.Math.Evolution

module EeInfChartData =

    type StatData =
        {
            mean : Scalar
            stdDev : Scalar
        }


    type EeInfStatData<'T> =
        {
            eeStatData : StatData
            infStatData : StatData
            invariant : 'T
            total : 'T
            food : 'T
            waste : 'T
        }


    type EeInfChartType =
        | PlotEeMu
        | PlotEeStdDev
        | PlotInfMu
        | PlotInfStdDev
        | PlotKa
        | PlotU
        | PlotGamma

        member ct.fileSuffix =
            match ct with
            | PlotEeMu -> "EeMu"
            | PlotEeStdDev -> "EeStdDev"
            | PlotInfMu -> "InfMu"
            | PlotInfStdDev -> "InfStdDev"
            | PlotKa -> "Ka"
            | PlotU -> "U"
            | PlotGamma -> "Gamma"

    type ChartInitBaseData =
        {
            resultId : RunQueueId
            modelParams : EeInfModelParams
            domain2D : Domain2D
        }


    type ChartInitDiffData =
        {
            baseData : ChartInitBaseData
            y0 : decimal
            tEnd : decimal
        }


    type ChartInitIntData =
        {
            baseData : ChartInitBaseData
            totalMolecules : MoleculeCount
            noOfEpochs : NoOfEpochs
        }


    type ChartSliceDiffData =
        {
            tChart : SliceTime
            progressChart : ProgressData
            statData : EeInfStatData<SubstanceAmount>
            substanceData : SubstanceLinearData option
        }


    type ChartSliceIntData =
        {
            epochNumber : EvolutionEpoch
            progress : decimal
            statData : EeInfStatData<MoleculeCount>
            substanceData : SubstanceIntData option
        }


    type ChartData<'I, 'S> =
        {
            startedOn : StartedOn
            initData : 'I
            allChartData : list<'S>
        }

        static member create i =
            {
                startedOn = StartedOn DateTime.Now
                initData = i
                allChartData = []
            }

    type ChartDiffData = ChartData<ChartInitDiffData, ChartSliceDiffData>
    type ChartIntData = ChartData<ChartInitIntData, ChartSliceIntData>


    let getLastT (cd : ChartDiffData) =
        match cd.allChartData |> List.tryHead with
        | Some c -> c.tChart.value
        | None -> 0.0
        |> decimal


    type ChartDataUpdater<'I, 'S> () =
        interface IUpdater<'I, 'S, ChartData<'I, 'S>> with
            member _.init i = ChartData<'I, 'S>.create i
            member _.add a m = { m with allChartData = a :: m.allChartData }


    type ChartDiffDataUpdater = ChartDataUpdater<ChartInitDiffData, ChartSliceDiffData>
    type ChartIntDataUpdater = ChartDataUpdater<ChartInitIntData, ChartSliceIntData>
    type AsyncChartDiffDataUpdater = AsyncUpdater<ChartInitDiffData, ChartSliceDiffData, ChartDiffData>
    type AsyncChartIntDataUpdater = AsyncUpdater<ChartInitIntData, ChartSliceIntData, ChartIntData>


    type FoodData
        with

        /// Food is counted in molecules, as the total and the invariant are.
        member this.toMoleculeCount : MoleculeCount = MoleculeCount this.value


    let calculateDiffStat (md : EeInfDiffModel) (v : SubstanceLinearData) : EeInfStatData<SubstanceAmount> =
        let n = md.diffModelParams.eeInfModelParams.numberOfMolecules.value
        let u = v.protocell
        let total = (md.kernelData.domain2D.integrateValues u).value
        let inv = md.invariant v
        let mean = md.kernelData.domain2D.mean u
        let stdDev = md.kernelData.domain2D.stdDev u

        {
            eeStatData =
                {
                    mean = mean.x0
                    stdDev = stdDev.x0
                }
            infStatData =
                {
                    mean = mean.x1
                    stdDev = stdDev.x1
                }
            invariant = inv
            total = SubstanceAmount ((double n) * total)
            food = SubstanceAmount v.food
            waste = SubstanceAmount ((double n) * v.waste)
        }


    let calculateIntStat (md : EeInfIntModel) (v : SubstanceIntData) : EeInfStatData<MoleculeCount> =
        let n = int64 md.intModelParams.eeInfModelParams.numberOfMolecules.value
        let u = v.protocell.value
        let total = u.total()
        let inv = md.invariant v
        let mean = md.kernelData.domain2D.mean u
        let stdDev = md.kernelData.domain2D.stdDev u

        {
            eeStatData =
                {
                    mean = mean.x0
                    stdDev = stdDev.x0
                }
            infStatData =
                {
                    mean = mean.x1
                    stdDev = stdDev.x1
                }
            invariant = inv
            total = MoleculeCount (n * total)
            food = v.food.toMoleculeCount
            waste = MoleculeCount (n * v.waste.value)
        }


    let calculateIntStat2 (md : EeInfIntModel2.EeInfIntModel2) (v : EeInfIntModel2.SubstanceData) : EeInfStatData<MoleculeCount> =
        let n = int64 md.intModelParams.eeInfModelParams.numberOfMolecules.value
        let u = v.protocell.value
        let total = u.total()
        let inv = md.invariant v
        let mean = md.model.mean v
        let stdDev = md.model.stdDev v

        {
            eeStatData =
                {
                    mean = mean.x0
                    stdDev = stdDev.x0
                }
            infStatData =
                {
                    mean = mean.x1
                    stdDev = stdDev.x1
                }
            invariant = inv
            total = MoleculeCount (n * total)
            food = v.food.toMoleculeCount
            waste = MoleculeCount (n * v.waste.value)
        }
