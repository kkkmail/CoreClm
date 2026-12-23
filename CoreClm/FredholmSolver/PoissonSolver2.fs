namespace FredholmSolver

open System.Diagnostics
open System.IO
open System
open FredholmSolver.Kernel
open FredholmSolver.EeInfIntModel2
open FredholmSolver.EeInfChartData
open Softellect.Analytics
open Softellect.DistributedProcessing.Errors
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.DistributedProcessing.Proxy.ModelGenerator
open Softellect.DistributedProcessing.SolverRunner.Implementation
open Softellect.DistributedProcessing.SolverRunner.Primitives
open Softellect.Sys.Errors
open Softellect.Sys.Logging
open Softellect.Sys.Primitives
open Softellect.Sys.Core
open Softellect.Analytics.Wolfram
open Softellect.Analytics.FFMpeg
open Softellect.DistributedProcessing.ModelGenerator.Program
open Softellect.Math.Primitives
open Softellect.Math.Models
open Softellect.Math.Evolution
open FredholmSolver.Common
open FredholmSolver.Solver

module PoissonSolver2 =

    let poissonSolver2Id = "0275536F-53F8-4CEF-99AE-CFCC31253557" |> Guid.Parse |> SolverId
    let poissonSolver2Name = "Poisson2" |> SolverName


    let createModel2 (mp : EeInfIntModelParams) (name : ModelName) : EeInfIntModel2 =
        let md = mp.named name
        let model = EeInfIntModel2.create md
        model


    let getChartInitData2 (model : EeInfIntModel2) (noOfEpochs : NoOfEpochs) : ChartInitIntData =
        {
            baseData =
                {
                    resultId = RunQueueId.getNewId()
                    modelParams = model.intModelParams.eeInfModelParams
                    domain2D = model.domain2D
                }
            totalMolecules = model.intModelParams.intInitParams.totalMolecules
            noOfEpochs = noOfEpochs
        }


    let getChartSliceData2 (model : EeInfIntModel2) (NoOfEpochs noOfEpochs) (chartMod : EpochInterval option) (e : SubstanceData) (i : EvolutionEpoch) : ChartSliceIntData =
        {
            epochNumber = i
            progress = (decimal i.value) / (decimal noOfEpochs)
            statData  = calculateIntStat2 model e
            substanceData  =
                match chartMod with
                // | Some v -> if i % v = 0 then Some e else None
                | Some v -> None
                | None -> None
        }


    let toWolframData2 (model : EeInfIntModel2) (p : PoissonEvolutionParam) (substanceData : SubstanceData) (chartData : ChartIntData) : WolframCode =
        let a = $"""Get["{p.odePackChartSupportFolder.unionText}"];{Nl}{Nl}"""
        let b = $"""plotAll[1];{Nl}"""
        let dump = model.intModelParams |> toOutputString |> ParameterDump
        let d = (dump.withPlainName model.intModelParams.eeInfModelParams.name).value |> toWolframNotation
        let descr = $"descr ={Nl}\"{d}{Nl}noOfEpochs = {p.noOfEpochs.unionText}\";{Nl}{Nl}"
        let gamma0 = model.intModelParams.eeInfModelParams.gammaFuncValue.gamma0.value
        let k0 = model.intModelParams.eeInfModelParams.kernelParams.kaFuncValue.k0.value
        let totalMolecules = model.intModelParams.intInitParams.totalMolecules.value
        let norm = 100.0 / (double totalMolecules) // Use values in %.

        let eta = model.domain2D.eeDomain.pointValues
        let zeta = model.domain2D.infDomain.pointValues
        let etaData = $"etaData = {(toWolframNotation eta)};{Nl}{Nl}"
        let zetaData = $"zetaData = {(toWolframNotation zeta)};{Nl}{Nl}"
        let k0Data = $"k0 = {(toWolframNotation k0)};{Nl}{Nl}"
        let gamma0Data = $"gamma0 = {(toWolframNotation gamma0)};{Nl}{Nl}"

        let u = (substanceData.protocell.value.convert (fun e -> norm * (double e)))
        let uData = $"uData = {(toWolframNotation u)};{Nl}{Nl}"

        // Need to rescale ka back.
        let n = model.intModelParams.eeInfModelParams.numberOfMolecules.value
        let kMult = pown (double totalMolecules) n

        // let ka = model.kernelData.ka.value.value |> Array.map (fun a -> a |> Array.map (fun b -> b * kMult / k0))
        let ka = 0

        let kaData = $"ka = {(toWolframNotation ka)};{Nl}{Nl}"

        // let gamma = model.gamma.value.value |> Array.map (fun a -> a |> Array.map (fun b -> b / gamma0))
        let gamma = 0
        let gammaData = $"gamma = {(toWolframNotation gamma)};{Nl}{Nl}"

        let w (e : ChartSliceIntData) =
            let g x = toWolframNotation x

            let a =
                [
                    $"{(g e.epochNumber.value)}"
                    $"{g e.statData.eeStatData.mean.value}"
                    $"{g e.statData.eeStatData.stdDev.value}"
                    $"{g e.statData.infStatData.mean.value}"
                    $"{g e.statData.infStatData.stdDev.value}"
                    $"{g (norm * (double e.statData.invariant.value))}"
                    $"{g (norm * (double e.statData.total.value))}"
                    $"{g (norm * (double e.statData.food.value))}"
                    $"{g (norm * (double e.statData.waste.value))}"
                    $"{g e.progress}"
                ]
                |> joinStrings ", "

            $"{{ {a} }}"

        let chartTitles = $"{Nl}chartTitles = {{\"epochNumber\", \"eeMean\", \"eeStdDev\", \"infMean\", \"infStdDev\", \"invariant\", \"total\", \"food\", \"waste\", \"progress\"}};{Nl}"

        let chart =
            chartData.allChartData
            |> List.sortBy (fun e -> e.epochNumber)
            |> List.map w
            |> joinStrings $",{Nl}"

        let chartDataStr = $"chartData = {{ {chart} }};{Nl}{Nl}"

        let uw (e : ChartSliceIntData) =
            match e.substanceData with
            | Some v ->
                let t = toWolframNotation e.epochNumber.value
                let u = (norm * (v.protocell.value.convert double)).value |> toWolframNotation
                $"{{ {t}, {u} }}" |> Some
            | None -> None

        let ut =
            chartData.allChartData
            |> List.sortBy (fun e -> e.epochNumber)
            |> List.map uw
            |> List.choose id
            |> joinStrings $",{Nl}"

        let uDataT = $"uDataT = {{ {ut} }};{Nl}{Nl}"

        $"{a}{descr}{k0Data}{gamma0Data}{etaData}{zetaData}{kaData}{gammaData}{uData}{chartTitles}{chartDataStr}{uDataT}{b}" |> WolframCode


    /// Outputs frame data as Wolfram m file.
    let outputFrameData2 (model : EeInfIntModel2) (p : PoissonInitialData) (substanceData : SubstanceData) (i : EvolutionEpoch) : unit =
        let w = poissonSolver2Name.solverWolframParams ()
        let name = model.intModelParams.eeInfModelParams.name

        match (FileName $@"{p.evolutionParam.dataFolder.value}\{name.filePrefix}{i.value:D8}.m").tryGetFullFileName (Some w.wolframInputFolder) with
        | Ok wolframFileName ->
            Logger.logTrace (fun () -> $"dataFolder: '{p.evolutionParam.dataFolder.unionText}', wolframFileName: '{wolframFileName.unionText}'.")
            match wolframFileName.tryEnsureFolderExists() with
            | Ok() ->
                let totalMolecules = model.intModelParams.intInitParams.totalMolecules.value
                let norm = 100.0 / (double totalMolecules) // Use values in %.
                let eta = model.domain2D.eeDomain.pointValues
                let zeta = model.domain2D.infDomain.pointValues
                let u = (substanceData.protocell.value.convert (fun e -> norm * (double e)))
                let xyz = eta |> Array.mapi (fun i a -> zeta |> Array.mapi (fun j b -> [ a; b; u.map.Value |> Map.tryFind { i0 = GridIndex i; i1 = GridIndex j } |> Option.defaultValue 0.0 ])) |> Array.concat
                let wolframData = $"{(toWolframNotation xyz)}{Nl}{Nl}"
                File.WriteAllText(wolframFileName.value, wolframData)
            | Error e -> Logger.logError $"Error with file name: '{wolframFileName.unionText}', error: '{e}'"
        | Error e -> Logger.logError $"Error: '{e}'"


    /// Outputs frame data as PNG.
    let outputFramePngData (model : EeInfIntModel2) (p : PoissonInitialData) (substanceData : SubstanceData) (i : EvolutionEpoch) : unit =
        let w = poissonSolver2Name.solverWolframParams ()
        let name = model.intModelParams.eeInfModelParams.name

        let n = $@"{p.evolutionParam.dataFolder.value}\{name.filePrefix}{i.value:D8}"
        let iName = (FileName $@"{n}.m").tryGetFullFileName (Some w.wolframInputFolder)
        let oName = (FileName $@"{n}.png").tryGetFullFileName (Some w.wolframOutputFolder)
        Logger.logTrace (fun () -> $"iName: '{iName}', oName: '{oName}'.")

        match iName, oName with
        | Ok i, Ok o ->
            Logger.logTrace (fun () -> $"dataFolder: '{p.evolutionParam.dataFolder.unionText}', i: '{i.unionText}', o: '{o.unionText}'.")
            match i.tryEnsureFolderExists(), o.tryEnsureFolderExists() with
            | Ok(), Ok() ->
                let totalMolecules = model.intModelParams.intInitParams.totalMolecules.value
                let norm = 100.0 / (double totalMolecules) // Use values in %.
                let eta = model.domain2D.eeDomain.pointValues
                let zeta = model.domain2D.infDomain.pointValues
                let u = (substanceData.protocell.value.convert (fun e -> norm * (double e)))

                let xyz =
                    eta
                    |> Array.mapi (fun i a -> zeta |> Array.mapi (fun j b -> { x = Scalar a; y = Scalar b; z = Scalar (u.tryFind { i0 = GridIndex i; i1 = GridIndex j } |> Option.defaultValue 0.0) } : Primitives.DataPoint3D))
                    |> Array.concat
                    |> List.ofArray

                // let wolframData = $"{(toWolframNotation xyz)}{Nl}{Nl}"
                // File.WriteAllText(i.value, wolframData)
                let p = ListPlot3DParams.defaultValue
                let r = getListPlot3D i o p xyz

                match r with
                | Some _ ->
                    Logger.logTrace (fun () -> $"Successfully created output chart: '{o.unionText}'.")
                    ()
                | None -> Logger.logError $"Could not create output file: '{o.unionText}'."
            | _ -> Logger.logError $"Error with folder(s) for file name(s): '{i.unionText}', '{o.unionText}'."
        | _ -> Logger.logError $"Error: with one or both file name(s): '{iName}', '{oName}'."


    let outputAnimation (model : EeInfIntModel2) (p : PoissonInitialData) =
        let w = poissonSolver2Name.solverWolframParams ()
        let name = model.intModelParams.eeInfModelParams.name

        // p.evolutionParam.framesFolder does not contain Wolfram output folder.
        let framesFolder = w.wolframOutputFolder.combine p.evolutionParam.dataFolder
        let outputFolder = w.wolframOutputFolder.combine p.evolutionParam.outputFolder
        let tempFolder = w.wolframOutputFolder.combine p.evolutionParam.outputFolder

        let d =
            {
                filePrefix = name.toAnimationFilePrefix
                framesFolder = framesFolder
                frameExtension = FileExtension ".png"
                outputFolder = outputFolder
                animationExtension = FileExtension ".mp4"
                tempFolder = tempFolder
                clipDuration = p.evolutionParam.duration
                ffmpegExecutable = "C:\\FFMpeg\\bin\\ffmpeg.exe" |> FileName
            }

        Logger.logTrace (fun () -> $"Using animation data: '%A{d}'.")
        let r = d.createAnimation ()
        Logger.logInfo $"Animation created wtih result: '%A{r}'."
        r


    /// That's 'D in the type signature.
    type PoissonSolverData2 =
        {
            initialData : PoissonInitialData
            model : EeInfIntModel2
            norm : PercentPerMolecule // Use values in %.
        }

        member p.getInitialData() = p.model.intInitialValues
        member p.fullName : ModelName = p.initialData.evolutionParam.name

        static member create (i : PoissonInitialData) : PoissonSolverData2 =
            let model = createModel2 i.intModelParams i.fullName

            {
                initialData = i
                model = model
                norm = PercentPerMolecule (100.0 / (double i.intModelParams.intInitParams.totalMolecules.value)) // Use values in %.
            }

        member p.solverRunner : SolverRunner<SubstanceData> =
            let noOfEpochs = p.initialData.evolutionParam.noOfEpochs.value
            let psCount = p.initialData.intModelParams.eeInfModelParams.kernelParams.domainIntervals.value + 1
            let ps = Random p.model.intModelParams.intInitParams.seedValue.value |> PoissonSampler.create _.value

            let ec =
                {
                    poissonSampler = ps
                    toDouble = double
                    fromDouble = int64
                }

            let solve (_, x0) (tryCallBack : TryCallBack<SubstanceData>) =
                let evolve e i =
                    let e1 = p.model.evolve ec e
                    tryCallBack.invoke (i |> decimal |> EvolutionTime) e1
                    e1

                let result = [|for i in 0..noOfEpochs -> i |] |> Array.fold evolve x0
                (noOfEpochs |> decimal |> EvolutionTime), result

            SolverRunner solve


    /// That's 'C in the type signature.
    type PoissonChartData = ChartSliceIntData


    let poissonModelGenerator2 (systemProxy : ModelGeneratorSystemProxy) (i : PoissonInitialData) : DistributedProcessingResult<ModelBinaryData> =
        let userProxy =
            {
                getInitialData = fun () -> i
                generateModelData = PoissonSolverData2.create

                getSolverInputParams = fun _ ->
                    {
                        startTime = EvolutionTime.defaultValue
                        endTime = i.evolutionParam.noOfEpochs.value |> decimal |> EvolutionTime
                    }

                getSolverOutputParams = fun _ ->
                    {
                        noOfOutputPoints = NoOfOutputPoints 2000
                        noOfProgressPoints = NoOfProgressPoints 100
                        noOfResultDetailedPoints = i.evolutionParam.noOfFrames |> Option.map _.toNoOfResultDetailedPoints
                    }
            }

        let result = generateModel<PoissonInitialData, PoissonSolverData2> systemProxy poissonSolver2Id userProxy
        printfn $"result: '%A{result}'."
        result


    let runPoissonEvolution2 (writeLine : ReportLine -> unit) (p : PoissonParam) : RunInvariants =
        let model = createModel2 p.initialData.intModelParams p.fullName
        let noOfEpochs = p.initialData.evolutionParam.noOfEpochs.value
        let progressFreq = EpochInterval (noOfEpochs / 100)
        let initialValue = model.intInitialValues
        let startInv = model.invariant initialValue
        let startStat = calculateIntStat2 model initialValue
        let psCount = p.initialData.intModelParams.eeInfModelParams.kernelParams.domainIntervals.value + 1
        let chartMod = p.initialData.evolutionParam.chartInterval
        let frameMod = p.initialData.evolutionParam.frameInterval
        let chartFrequency = p.initialData.evolutionParam.chartPointInterval

        let chartInitData = getChartInitData2 model p.initialData.evolutionParam.noOfEpochs
        let chartDataUpdater = AsyncChartIntDataUpdater(ChartIntDataUpdater(), chartInitData) :> IAsyncUpdater<ChartSliceIntData, ChartIntData>
        let getChartSliceData = getChartSliceData2 model p.initialData.evolutionParam.noOfEpochs chartMod
        // let outputFrameData = outputFrameData2 model p.initialData
        let outputFrameData = outputFramePngData model p.initialData
        let outputChart = PoissonSolver.outputChart writeLine
        let sw = Stopwatch.StartNew()

        let ps = Random model.intModelParams.intInitParams.seedValue.value |> PoissonSampler.create _.value

        let ec =
            {
                poissonSampler = ps
                toDouble = double
                fromDouble = int64
            }

        let evolve e i =
            let epoch = EvolutionEpoch i
            let e1 = model.evolve ec e
            PoissonSolver.outputProgress sw p.initialData.evolutionParam.noOfEpochs progressFreq epoch
            if i % chartFrequency.value = 0 then getChartSliceData e1 epoch |> chartDataUpdater.addContent

            match frameMod with
            | Some v -> if i % v.value = 0 then outputFrameData e1 epoch
            | None -> ()

            e1

        let result = [|for i in 0..noOfEpochs -> i |] |> Array.fold evolve initialValue
        let endInv = model.invariant result
        let endStat = calculateIntStat2 model result
        let chartData = chartDataUpdater.getContent()
        chartData |> outputChart

        let wolframFileName = $@"{p.initialData.evolutionParam.outputFolder.unionText}\{p.fullName.value}.m"
        let wolframData = toWolframData2 model p.initialData.evolutionParam result chartData
        File.WriteAllText(wolframFileName, wolframData.value)

        let wolframAnimationFileName = $@"{p.initialData.evolutionParam.outputFolder.unionText}\{p.fullName.filePrefix}animation.m"
        let wolframAnimationData = PoissonSolver.toWolframAnimation p.fullName p.initialData.evolutionParam.duration
        File.WriteAllText(wolframAnimationFileName, wolframAnimationData.value)

        let elapsedTime = sw.Elapsed
        let formattedTime = $"%02d{elapsedTime.Days} %02d{elapsedTime.Hours}:%02d{elapsedTime.Minutes}:%02d{elapsedTime.Seconds}"
        ReportLine $"Elapsed Time: {formattedTime}." |> writeLine

        ReportLine $"noOfEpochs = {noOfEpochs}, noOfDomainPoints = {p.initialData.intModelParams.eeInfModelParams.kernelParams.domainIntervals.unionText}" |> writeLine
        ReportLine $"startInv = {startInv.unionText}, endInv = {endInv.unionText}" |> writeLine
        ReportLine $"start: food = {startStat.food.value}, waste = {startStat.waste.value}, u = {startStat.total.value}" |> writeLine
        ReportLine $"start: ee mean = {startStat.eeStatData.mean.value}, ee stdDev = {startStat.eeStatData.stdDev.value}, inf mean = {startStat.infStatData.mean.value}, inf stdDev = {startStat.infStatData.stdDev.value}" |> writeLine
        ReportLine $"end: food = {endStat.food.value}, waste = {endStat.waste.value}, u = {endStat.total.value}" |> writeLine
        ReportLine $"end: ee mean = {endStat.eeStatData.mean.value}, ee stdDev = {endStat.eeStatData.stdDev.value}, inf mean = {endStat.infStatData.mean.value}, inf stdDev = {endStat.infStatData.stdDev.value}" |> writeLine

        // TODO kk:20231216 - Temporarily return this. Decide what to do with the return value. It is not really needed except for tests.
        { startInvariant = startInv; endInvariant = endInv }


    /// Where Wolfram reads a chart from and where it puts the picture.
    type WolframFileNames =
        {
            inputFile : Result<FileName, FileError>
            outputFile : Result<FileName, FileError>
        }


    /// The Wolfram input (.m) and output (.png) file names of one chart of a run. Was
    /// Softellect.DistributedProcessing.SolverRunner.Implementation.tryGetWolframFileNames until STL dropped it (its
    /// spec 0225); CLM was its only consumer.
    let tryGetWolframFileNames (solverName : SolverName) (fullName : ModelName) (fileSuffix : FileSuffix) : WolframFileNames =
        let w = solverName.solverWolframParams ()

        let i = (FileName $"{fullName.filePrefix}{fileSuffix.value}.m").tryGetFullFileName (Some w.wolframInputFolder)
        let o = (FileName $"{fullName.filePrefix}{fileSuffix.value}.png").tryGetFullFileName (Some w.wolframOutputFolder)

        { inputFile = i; outputFile = o }


    /// A Wolfram line plot of the series getData makes from a run's chart slices (oldest first). Was
    /// Softellect.DistributedProcessing.SolverRunner.Implementation.getWolframChart until STL dropped it (its spec 0225).
    let getWolframChart
        (solverName : SolverName)
        (d : 'D)
        (fullName : ModelName)
        (c : list<ResultSliceData<'C>>)
        (fileSuffix : FileSuffix)
        (getData : 'D -> list<ResultSliceData<'C>> -> list<Scalar> -> list<Primitives.DataSeries2D> option) =
        let names = tryGetWolframFileNames solverName fullName fileSuffix

        match names.inputFile, names.outputFile with
        | Ok i, Ok o ->
            let c1 = c |> List.rev
            let t = c1 |> List.map (fun e -> Scalar (double e.t))
            getData d c1 t |> Option.map (getListLinePlot i o ListLineParams.defaultValue)
        | _ ->
            Logger.logError $"getWolframChart - Cannot get data for: %A{fullName.value}."
            None
