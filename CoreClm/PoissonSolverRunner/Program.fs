namespace Softellect.Samples.DistrProc.SolverRunner

open System
open FredholmSolver.Solver
open FredholmSolver.PoissonSolver
open Softellect.Sys
open Softellect.Sys.ExitErrorCodes
open Softellect.Sys.Hosting.ServiceHost
open Softellect.DistributedProcessing.SolverRunner.Implementation
open Softellect.DistributedProcessing.SolverRunner.Program
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.DistributedProcessing.SolverRunner.Primitives
open Softellect.Sys.Primitives
open Softellect.Sys.Core
open Plotly.NET
open Softellect.Analytics.Wolfram
open FredholmSolver.EeInfIntModel
open Softellect.Analytics.AppSettings
open Softellect.Analytics.Primitives
open Softellect.Math.Evolution
open Primitives.ChartPrimitives
open Analytics.ChartExt

module Program =

    let tryGetInputFileName inputFolder (d : PoissonSolverData) = (FileName $"{d.fullName.filePrefix}ee.m").tryGetFullFileName (Some inputFolder)
    let tryGetOutputFileName outputFolder (d : PoissonSolverData) = (FileName $"{d.fullName.filePrefix}ee.png").tryGetFullFileName (Some outputFolder)


    let getEeWolframChart (q : RunQueueId) (d : PoissonSolverData) (c : list<ResultSliceData<PoissonChartData>>) =
        let w = poissonSolverName.solverWolframParams ()

        match tryGetInputFileName w.wolframInputFolder d, tryGetOutputFileName w.wolframOutputFolder d with
        | Ok i, Ok o ->
            let c1 = c |> List.rev
            let t = c1 |> List.map (fun e -> Softellect.Math.Primitives.Scalar (double e.t))

            let d =
                [
                    { dataLabel = "ee mean" |> DataLabel; dataPoints = c1 |> List.mapi (fun j e -> { x = t[j]; y = e.resultData.statData.eeStatData.mean } ) }
                    { dataLabel = "ee stdDev" |> DataLabel; dataPoints = c1 |> List.mapi (fun j e -> { x = t[j]; y = e.resultData.statData.eeStatData.stdDev } ) }
                ]

            getListLinePlot i o ListLineParams.defaultValue d
        | _ ->
            printfn $"getWolframChart - Cannot get data for: {q.unionText}."
            None

    let getCharts (q : RunQueueId) (d : PoissonSolverData) (c : list<ResultSliceData<PoissonChartData>>) =
        printfn $"getChart - q: '{q.unionText}', c.Length: '%A{c.Length}'."

        let charts =
            match c |> List.tryHead with
            | Some _ ->
                [
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.invariant.value)), Name = "Invariant")
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.food.value)), Name = "Food")
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.waste.value)), Name = "Waste")
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.total.value)), Name = "Total")
                ]
            | None -> []

        let chart = Chart.combine charts

        [
            getHtmlChart (FileName $"{d.fullName.filePrefix}subst") (toDescription (ChartHeading "Heading") (ChartText "Text")) chart |> Some
            getEeWolframChart q d c
        ]
        |> List.choose id
        |> Some


    type CommandLineArgs with

        member private commandLineArgs.runSolver () : ProcessExitCode =
            let retVal : ProcessExitCode =
                try
                    let chartGenerator : ResultGenerator<PoissonSolverData, SubstanceIntData, PoissonChartData> =
                        {
                            getResultData = fun d t x ->
                                let chartMod = d.initialData.evolutionParam.chartInterval
                                getChartSliceData d.model d.initialData.evolutionParam.noOfEpochs chartMod x t.toEvolutionEpoch
                            generateResults = fun q d _ c -> getCharts q d c
                            generateDetailedResults = fun _ _ _ _ -> None
                        }

                    let getUserProxy (solverData : PoissonSolverData) : SolverRunnerUserProxy<PoissonSolverData, PoissonProgressData, SubstanceIntData, PoissonChartData> =
                        let solverRunner = solverData.solverRunner

                        let solverProxy : SolverProxy<PoissonSolverData, PoissonProgressData, SubstanceIntData> =
                            {
                                getInitialData = _.getInitialData()
                                getProgressData = None
                                getInvariant = fun d _ x ->
                                    (double (d.model.invariant x).value) / (double d.model.intModelParams.intInitParams.totalMolecules.value) |> RelativeInvariant
                                getOptionalFolder = fun _ _ -> None
                            }

                        {
                            solverRunner = solverRunner
                            solverProxy = solverProxy
                            resultGenerator = chartGenerator
                        }

                    // Call solverRunnerMain<'D, 'P, 'X, 'C>
                    printfn "Calling solverRunnerMain..."
                    solverRunnerMain<PoissonSolverData, PoissonProgressData, SubstanceIntData, PoissonChartData> poissonSolverId getUserProxy commandLineArgs
                with
                | e ->
                    Console.WriteLine($"Exception: %A{e}.")
                    ProcessExitCode CriticalError

            // Console.ReadLine() |> ignore
            retVal


    [<ElevationBoundary(nameof IoBoundary, "the process entry point: argv in, exit code out, per the .NET contract")>]
    [<EntryPoint>]
    let main (argv : string[]) : int =
        let commandLineArgs = CommandLineArgs argv
        commandLineArgs.runSolver().value
