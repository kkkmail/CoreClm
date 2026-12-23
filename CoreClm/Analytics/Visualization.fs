namespace Analytics

open Clm.Substances
open ClmSys.ModelPrimitives
open Microsoft.FSharp.Core

open Clm.ModelParams
//open Primitives.GeneralData
open Clm.ChartData
open Plotly.NET
open ChartExt
//open Primitives.GeneralData
open Primitives.ChartPrimitives
open Softellect.Sys.Primitives

module Visualization =

    type Plotter(i : PlotDataInfo, p : ChartData) =
        let getFileName (ct : ChartType) = ct.getFileName (i, p)
        let noOfOutputPoints = p.allChartData.Length - 1
        let allChartData = p.allChartData |> List.rev |> Array.ofList
        let minMax = (0.0, float p.tLast.value)
        let fn = [ for i in 0..(p.initData.binaryInfo.aminoAcids.Length - 1) -> i ]
        let tIdx = [ for i in 0..noOfOutputPoints -> i ]
        let xAxisName = "t"

        let showHtmlChart (show : ChartDisplay) (chart : TextResult) =
            match show with
            | ShowInBrowser -> chart.showHtmlChart()
            | SaveWithoutShowing -> Ok()


        let getDescription h =
            let g s =
                s
                |> List.map (fun (n, e) -> if e <> "" then n + ": " + e else n)
                |> List.map (fun e -> e.Replace("\n", "<br>"))
                |> String.concat ", "

            [
                [
                    "model name", p.initData.modelDataId.modelName
                    "default id", $"%A{p.initData.defaultValueId.value}"
                    "y0", $"%A{p.initData.y0.value}"
                    "number of amino acids", $"%A{p.initData.binaryInfo.aminoAcids.Length}"
                    "max peptide length", $"%A{p.initData.binaryInfo.maxPeptideLength.length}"
                    "number of substances", $"%A{p.initData.binaryInfo.allSubstData.allSubst.Length}"
                ]
                [ "\n\n", "" ]
                [
                    "maxEe", $"%.6f{p.eeData.maxEe.value}"
                    "maxAverageEe", $"%.6f{p.eeData.maxAverageEe.value}"
                    "maxLastEe", $"%.6f{p.eeData.maxLastEe.value}"
                    "maxWeightedAverageAbsEe", $"%.6f{p.eeData.maxWeightedAverageAbsEe.value}"
                ]
                [ "\n\n", "" ]
                (p.initData.binaryInfo.allSubstData.reactionCounts() |> List.sortBy (fun (r, _) -> r.name) |> List.map (fun (r, i) -> r.name, i.value.ToString()))
                [ "\n\n", "" ]
                (p.initData.binaryInfo.allSubstData.rawReactionCounts() |> List.sortBy (fun (r, _) -> r.name) |> List.map (fun (r, i) -> r.name + " (raw)", i.value.ToString()))
                [ "\n\n", "" ]
                [
                    "description", p.initData.description |> Option.map _.value |> Option.defaultValue EmptyString
                ]
            ]
            |> List.map g
            |> String.concat ""
            |> ChartText
            |> toDescription h


        let getAminoAcidsImpl () =
            let getName (s : string) = s.ToUpper() + " + " + s.ToLower()
            let name (i : int) = getName (AminoAcid.toString i)
            let getFuncData i = tIdx |> List.map (fun t -> allChartData.[t].t.value, allChartData.[t].aminoAcidsData.[i].value)
            let fileName = getFileName PlotAminoAcids
            let zName = getName Z.name

            let sugarData =
                match tIdx |> List.map (fun t -> Option.bind (fun (d : SubstanceAmount) -> Some (allChartData.[t].t.value, d.value)) allChartData.[t].sugarData) |> List.choose id with
                | [] -> None
                | x -> Some x

            let charts =
                (fn |> List.map (fun i -> Chart.Line(getFuncData i, Name = name i) |> Some))
                @ [ Option.bind (fun d -> Chart.Line(d, Name = zName) |> Some) sugarData ]
                |> List.choose id

            Chart.combine (charts)
            |> Chart.withXAxisStyle(xAxisName, MinMax = minMax)
            |> Chart.withTemplate ChartTemplates.light
            |> getChart fileName (getDescription (ChartHeading "Amino Acids"))


        let getEnantiomericExcessImpl () =
            let fileName = getFileName PlotEnantiomericExcess

            let ldName (l : string) =
                let d = l.ToLower()
                "(" + l + " - " + d + ") / (" + l + " + " + d + ")"

            let name (i : int) = AminoAcid.toString i |> ldName
            let getFuncData i = tIdx |> List.map (fun t -> allChartData.[t].t.value, allChartData.[t].enantiomericExcess.[i].value)
            let zName = Z.name |> ldName

            let sugarEe =
                match tIdx |> List.map (fun t -> Option.bind (fun (d : EnantiomericExcess) -> Some (allChartData.[t].t.value, d.value)) allChartData.[t].sugarEe) |> List.choose id with
                | [] -> None
                | x -> Some x

            let charts =
                (fn |> List.map (fun i -> Chart.Line(getFuncData i, Name = name i) |> Some))
                @ [ Option.bind (fun d -> Chart.Line(d, Name = zName) |> Some) sugarEe ]
                |> List.choose id

            Chart.combine (charts)
            |> Chart.withXAxisStyle(xAxisName, MinMax = minMax)
            |> Chart.withTemplate ChartTemplates.light
            |> getChart fileName (getDescription (ChartHeading "Enantiomeric Excess"))


        let getTotalSubstImpl () =
            let totalData = tIdx |> List.map (fun t -> allChartData.[t].t.value, allChartData.[t].totalSubst.totalData.value)
            let minData = tIdx |> List.map (fun t -> allChartData.[t].t.value, allChartData.[t].totalSubst.minData.value)
            let fileName = getFileName PlotTotalSubst

            let foodData =
                match tIdx |> List.map (fun t -> Option.bind (fun (d : SubstanceAmount) -> Some (allChartData.[t].t.value, d.value)) allChartData.[t].totalSubst.foodData) |> List.choose id with
                | [] -> None
                | x -> Some x

            let wasteData =
                match tIdx |> List.map (fun t -> Option.bind (fun (d : SubstanceAmount) -> Some (allChartData.[t].t.value, d.value)) allChartData.[t].totalSubst.wasteData) |> List.choose id with
                | [] -> None
                | x -> Some x

            let sugarData =
                match tIdx |> List.map (fun t -> Option.bind (fun (d : SubstanceAmount) -> Some (allChartData.[t].t.value, d.value)) allChartData.[t].sugarData) |> List.choose id with
                | [] -> None
                | x -> Some x

            let levelData level = tIdx |> List.map (fun t -> allChartData.[t].t.value, allChartData.[t].totalSubst.levelData.[level].value)

            let charts =
                [ Chart.Line(totalData, Name = "Total") |> Some; Chart.Line(minData, Name = "Min") |> Some ]
                @ [ Option.bind (fun d -> Chart.Line(d, Name = AchiralSubst.Food.name)|> Some) foodData ]
                @ [ Option.bind (fun d -> Chart.Line(d, Name = AchiralSubst.Waste.name)|> Some) wasteData ]
                @ [ Option.bind (fun d -> Chart.Line(d, Name = Z.name) |> Some) sugarData ]
                @ [ for level in 0..p.initData.binaryInfo.maxPeptideLength.length - 1 -> Chart.Line(levelData level, Name = (level + 1).ToString()) |> Some ]
                |> List.choose id

            Chart.combine(charts)
            |> Chart.withXAxisStyle(xAxisName, MinMax = minMax)
            |> Chart.withTemplate ChartTemplates.light
            |> getChart fileName (getDescription (ChartHeading "Totals"))


        member _.plotAminoAcids (show : ChartDisplay) = getAminoAcidsImpl() |> showHtmlChart show
        member _.plotTotalSubst (show : ChartDisplay) = getTotalSubstImpl() |> showHtmlChart show
        member _.plotEnantiomericExcess (show : ChartDisplay) = getEnantiomericExcessImpl() |> showHtmlChart show

        member _.getAminoAcids () = getAminoAcidsImpl()
        member _.getTotalSubst () = getTotalSubstImpl()
        member _.getEnantiomericExcess () = getEnantiomericExcessImpl()
