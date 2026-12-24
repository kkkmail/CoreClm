namespace Softellect.Samples.DistrProc.SolverRunner

open System.IO
open FredholmSolver.Common
open FredholmSolver.Solver
open FredholmSolver.PoissonSolver2
open Softellect.Sys
open Softellect.Sys.ExitErrorCodes
open Softellect.Sys.Hosting.ServiceHost
open Softellect.Math.Primitives
open Softellect.Math.Evolution
open Softellect.DistributedProcessing.SolverRunner.Implementation
open Softellect.DistributedProcessing.SolverRunner.Program
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.DistributedProcessing.SolverRunner.Primitives
open Softellect.Sys.Logging
open Softellect.Sys.Primitives
open Plotly.NET
open FredholmSolver.EeInfIntModel2
open Softellect.Analytics.Primitives
open Primitives.ChartPrimitives
open Analytics.ChartExt

module Program =

    // The union text: reports and logs carry it today.
    type ProcessExitCode
        with

        member c.unionText : string = $"ProcessExitCode {c.value}"


    /// Whether a run writes its frames and makes the animation out of them, which slows down the solver.
    type AnimationOutput =
        | CreateAnimation
        | OmitAnimation


    let animationOutput = CreateAnimation


    let getEeData _ (c1 : ResultSliceData<PoissonChartData> list) (t : list<Scalar>) =
        let data =
            [
                { dataLabel = "ee mean" |> DataLabel; dataPoints = c1 |> List.mapi (fun j e -> { x = t[j]; y = e.resultData.statData.eeStatData.mean } ) }
                { dataLabel = "ee stdDev" |> DataLabel; dataPoints = c1 |> List.mapi (fun j e -> { x = t[j]; y = e.resultData.statData.eeStatData.stdDev } ) }
            ]
        Some data


    let getInfData _ (c1 : ResultSliceData<PoissonChartData> list) (t : list<Scalar>) =
        let data =
            [
                { dataLabel = "inf mean" |> DataLabel; dataPoints = c1 |> List.mapi (fun j e -> { x = t[j]; y = e.resultData.statData.infStatData.mean } ) }
                { dataLabel = "inf stdDev" |> DataLabel; dataPoints = c1 |> List.mapi (fun j e -> { x = t[j]; y = e.resultData.statData.infStatData.stdDev } ) }
            ]
        Some data


    let getGammaData (d : PoissonSolverData2) _ _ =
        let g = d.model.intModelParams.eeInfModelParams.gammaFuncValue
        let domain2D = d.model.domain2D

        match g with
        | FredholmSolver.Kernel.GammaFuncValue.SphericalGamma v ->
            Logger.logTrace (fun () -> $"getGammaData - SphericalGamma: %A{v}.")

            let dataPoints =
                domain2D.d0.points.value
                |> List.ofArray
                |> List.map (fun a -> { x = a; y = (g.gammaFunc domain2D).invoke domain2D a Scalar.Zero })

            Logger.logTrace (fun () -> $"getGammaData - SphericalGamma, dataPoints: %A{dataPoints}")
            Some [ { dataLabel = "gamma" |> DataLabel; dataPoints = dataPoints }  ]
        | _ ->
            Logger.logWarn $"getGammaData - Cannot get data for: %A{g}."
            None


    let getKaData (d : PoissonSolverData2) _ _ =
        let k = d.model.intModelParams.eeInfModelParams.kernelParams.kaFuncValue
        let domain2D = d.model.domain2D

        match d.model.intModelParams.eeInfModelParams.kernelParams.kaFuncValue with
        | KaFuncValue.SphericalKa v ->
            Logger.logTrace (fun () -> $"getKaData - SphericalKa: %A{v}.")

            let dataPoints =
                domain2D.d0.points.value
                |> List.ofArray
                |> List.map (fun a -> { x = a; y = (k.kaFunc domain2D).invoke domain2D a Scalar.Zero })

            Logger.logTrace (fun () -> $"getKaData - SphericalKa, dataPoints: %A{dataPoints}")
            Some [ { dataLabel = "ka" |> DataLabel; dataPoints = dataPoints } ]
        | _ ->
            Logger.logWarn $"getKaData - Cannot get data for: %A{k}."
            None


    let getWolframCharts (d : PoissonSolverData2) c =
        [
            getWolframChart poissonSolver2Name d d.fullName c FileSuffix.EeSuffix getEeData
            getWolframChart poissonSolver2Name d d.fullName c FileSuffix.InfSuffix getInfData
            getWolframChart poissonSolver2Name d d.fullName c FileSuffix.GammaSuffix getGammaData
            getWolframChart poissonSolver2Name d d.fullName c FileSuffix.KaSuffix getKaData
        ]
        |> List.choose id


    let getHtmlCharts _ (d : PoissonSolverData2) (c : list<ResultSliceData<PoissonChartData>>) =
        let charts =
            match c |> List.tryHead with
            | Some _ ->
                [|
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.invariant.value)), Name = "Invariant")
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.food.value)), Name = "Food")
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.waste.value)), Name = "Waste")
                    Chart.Line(c |> List.map (fun e -> e.t, d.norm.value * (double e.resultData.statData.total.value)), Name = "Total")
                |]
            | None -> [||]

        let chart = Chart.combine charts

        [
            getHtmlChart (FileName $"{d.fullName.filePrefix}subst") (toDescription (ChartHeading "Heading") (ChartText "Text")) chart |> Some
        ]


    let getCharts (q : RunQueueId) (d : PoissonSolverData2) (c : list<ResultSliceData<PoissonChartData>>) =
        printfn $"getChart - q: '{q.unionText}', c.Length: '%A{c.Length}'."

        getHtmlCharts q d c
        @
        getWolframCharts d c
        |> List.choose id
        |> Some


    type PoissonSolverData2
        with

        /// Makes the animation out of the frames of the run. None when there is no file to return.
        member d.getAnimation () : CalculationResult option =
            try
                match outputAnimation d.model d.initialData with
                | Ok o ->
                    if File.Exists(o.value) then
                        {
                            binaryContent = File.ReadAllBytes(o.value) |> FileByteContent
                            fileName = o
                        }
                        |> BinaryResult
                        |> Some
                    else None
                | Error e ->
                    Logger.logCrit($"Error: %A{e}.")
                    None
            with
            | e ->
                Logger.logCrit($"Exception: %A{e}.")
                None


    let getAllResults (q : RunQueueId) (d : PoissonSolverData2) (c : list<ResultSliceData<PoissonChartData>>) =
        let a =
            match animationOutput with
            | CreateAnimation -> d.getAnimation ()
            | OmitAnimation -> None

        let c = getCharts q d c

        match a, c with
        | Some a1, Some c1 -> a1 :: c1 |> Some
        | Some a1, None -> [ a1 ] |> Some
        | None, Some c1 -> c1 |> Some
        | None, None -> None


    let generateDetailedResults (q : RunQueueId) (d : PoissonSolverData2) (t : EvolutionTime) (x : SubstanceData) =
        try
            let epoch = t.toEvolutionEpoch
            let i = epoch.value
            let noOfEpochs = d.initialData.evolutionParam.noOfEpochs.value
            let frameMod = d.initialData.evolutionParam.frameInterval |> Option.map _.value
            // let chartFrequency = if noOfEpochs <= d.initialData.evolutionParam.maxChartPoints then 1 else noOfEpochs / d.initialData.evolutionParam.maxChartPoints
            Logger.logTrace (fun () -> $"generateDetailedResults - q: {q.unionText}, i: %A{i}, noOfEpochs: %A{noOfEpochs}, frameMod: %A{frameMod}.")

            match frameMod with
            | Some v ->
                if i % v = 0
                then
                    Logger.logTrace (fun () -> $"generateDetailedResults (outputting frame) - q: {q.unionText}, i: %A{i}, noOfEpochs: %A{noOfEpochs}, frameMod: %A{frameMod}.")
                    // outputFrameData d.model d.initialData x i
                    match animationOutput with
                    | CreateAnimation -> outputFramePngData d.model d.initialData x epoch
                    | OmitAnimation -> ()
            | None -> ()
        with
        | e -> Logger.logCrit($"Exception: %A{e}.")

        // We don't want to accumulate the data as we output it during the evolution.
        None


    type CommandLineArgs with

        member private commandLineArgs.runSolver () : ProcessExitCode =
            let retVal : ProcessExitCode =
                try
                    let chartGenerator : ResultGenerator<PoissonSolverData2, SubstanceData, PoissonChartData> =
                        {
                            getResultData = fun d t x ->
                                let chartMod = d.initialData.evolutionParam.chartInterval
                                getChartSliceData2 d.model d.initialData.evolutionParam.noOfEpochs chartMod x t.toEvolutionEpoch
                            // generateResults = fun q d _ c -> getCharts q d c
                            generateResults = fun q d _ c -> getAllResults q d c
                            generateDetailedResults = generateDetailedResults
                        }

                    let solverProxy : SolverProxy<PoissonSolverData2, PoissonProgressData, SubstanceData> =
                        {
                            getInitialData = _.getInitialData()
                            getProgressData = None
                            getInvariant = fun d _ x ->
                                (double (d.model.invariant x).value) / (double d.model.intModelParams.intInitParams.totalMolecules.value) |> RelativeInvariant
                            getOptionalFolder = fun _ _ -> None
                        }

                    let getUserProxy (solverData : PoissonSolverData2) : SolverRunnerUserProxy<PoissonSolverData2, PoissonProgressData, SubstanceData, PoissonChartData> =
                        let solverRunner = solverData.solverRunner

                        {
                            solverRunner = solverRunner
                            solverProxy = solverProxy
                            resultGenerator = chartGenerator
                        }

                    // Call solverRunnerMain<'D, 'P, 'X, 'C>
                    Logger.logInfo "Calling solverRunnerMain..."
                    solverRunnerMain<PoissonSolverData2, PoissonProgressData, SubstanceData, PoissonChartData> poissonSolver2Id getUserProxy commandLineArgs
                with
                | e ->
                    Logger.logCrit($"Exception: %A{e}.")
                    ProcessExitCode CriticalError

            Logger.logInfo $"Completion code: {retVal.unionText}."
            // Console.ReadLine() |> ignore
            retVal


    [<ElevationBoundary(nameof IoBoundary, "the process entry point: argv in, exit code out, per the .NET contract")>]
    [<EntryPoint>]
    let main (argv : string[]) : int =
        let commandLineArgs = CommandLineArgs argv
        commandLineArgs.runSolver().value
