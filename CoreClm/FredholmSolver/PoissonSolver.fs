namespace FredholmSolver

open System.Diagnostics
open System.IO
open System
open FredholmSolver.Primitives
open FredholmSolver.Kernel
open FredholmSolver.EeInfIntModel
open FredholmSolver.EeInfChartData
open Softellect.DistributedProcessing.Errors
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.DistributedProcessing.Proxy.ModelGenerator
open Softellect.DistributedProcessing.SolverRunner.Primitives
open Softellect.Sys.Primitives
open Softellect.Sys.Core
open Softellect.Analytics.Wolfram
open Softellect.Analytics.FFMpeg
open Softellect.DistributedProcessing.ModelGenerator.Program
open Softellect.Math.Primitives
open Softellect.Math.Evolution
open FredholmSolver.Solver
open FredholmSolver.Common

module PoissonSolver =

    let poissonSolverId = "058EFD02-ECBE-446E-BEBC-8901A6B382D0" |> Guid.Parse |> SolverId
    let poissonSolverName = "Poisson" |> SolverName


    let createModel (mp : EeInfIntModelParams) (name : ModelName) : EeInfIntModel =
        let md = mp.named name
        let model = EeInfIntModel.create md
        model


    let getChartInitData (model : EeInfIntModel) (noOfEpochs : NoOfEpochs) : ChartInitIntData =
        {
            baseData =
                {
                    resultId = RunQueueId.getNewId()
                    modelParams = model.intModelParams.eeInfModelParams
                    domain2D = model.kernelData.domain2D
                }
            totalMolecules = model.intModelParams.intInitParams.totalMolecules
            noOfEpochs = noOfEpochs
        }


    let getChartSliceData (model : EeInfIntModel) (NoOfEpochs noOfEpochs) (chartMod : EpochInterval option) (e : SubstanceIntData) (i : EvolutionEpoch) : ChartSliceIntData =
        {
            epochNumber = i
            progress = (decimal i.value) / (decimal noOfEpochs)
            statData  = calculateIntStat model e
            substanceData  =
                match chartMod with
                | Some v -> if i.value % v.value = 0 then Some e else None
                | None -> None
        }

    let outputProgress (sw : Stopwatch) (NoOfEpochs noOfEpochs) (progressFreq : EpochInterval) (EvolutionEpoch i) : unit =
        if i % progressFreq.value = 0 || i <= 10 then
            let t = double sw.ElapsedMilliseconds
            let dt = t / (double (i + 1))
            let estCompl = DateTime.Now.AddMilliseconds(dt * (double (noOfEpochs - i - 1))).ToString("yyyy-MM-dd HH:mm:ss")
            printfn $"Completed {i} of {noOfEpochs} steps in {(t / 60_000.0):N2} minutes. Estimated completion: {estCompl}."


    let toWolframData (model : EeInfIntModel) (p : PoissonEvolutionParam) (substanceData : SubstanceIntData) (chartData : ChartIntData) : WolframCode =
        let a = $"""Get["{p.odePackChartSupportFolder.unionText}"];{Nl}{Nl}"""
        let b = $"""plotAll[1];{Nl}"""
        let dump = model.intModelParams |> toOutputString |> ParameterDump
        let d = (dump.withPlainName model.intModelParams.eeInfModelParams.name).value |> toWolframNotation
        let descr = $"descr ={Nl}\"{d}{Nl}noOfEpochs = {p.noOfEpochs.unionText}\";{Nl}{Nl}"
        let gamma0 = model.intModelParams.eeInfModelParams.gammaFuncValue.gamma0.value
        let k0 = model.intModelParams.eeInfModelParams.kernelParams.kaFuncValue.k0.value
        let totalMolecules = model.intModelParams.intInitParams.totalMolecules.value
        let norm = 100.0 / (double totalMolecules) // Use values in %.

        let eta = model.kernelData.domain2D.eeDomain.pointValues
        let zeta = model.kernelData.domain2D.infDomain.pointValues
        let etaData = $"etaData = {(toWolframNotation eta)};{Nl}{Nl}"
        let zetaData = $"zetaData = {(toWolframNotation zeta)};{Nl}{Nl}"
        let k0Data = $"k0 = {(toWolframNotation k0)};{Nl}{Nl}"
        let gamma0Data = $"gamma0 = {(toWolframNotation gamma0)};{Nl}{Nl}"

        let u = (norm * (substanceData.protocell.value.convert double)).value
        let uData = $"uData = {(toWolframNotation u)};{Nl}{Nl}"

        // Need to rescale ka back.
        let n = model.intModelParams.eeInfModelParams.numberOfMolecules.value
        let kMult = pown (double totalMolecules) n
        let ka = model.kernelData.ka.value.value |> Array.map (fun a -> a |> Array.map (fun b -> b * kMult / k0))

        let kaData = $"ka = {(toWolframNotation ka)};{Nl}{Nl}"

        let gamma = model.gamma.value.value |> Array.map (fun a -> a |> Array.map (fun b -> b / gamma0))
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


    let outputFrameData (model : EeInfIntModel) (p : PoissonParam) (substanceData : SubstanceIntData) (i : EvolutionEpoch) : unit =
        let name = model.intModelParams.eeInfModelParams.name
        let wolframFileName = $@"{p.initialData.evolutionParam.dataFolder.unionText}\{name.filePrefix}{i.value:D8}.m"
        let totalMolecules = model.intModelParams.intInitParams.totalMolecules.value
        let norm = 100.0 / (double totalMolecules) // Use values in %.
        let eta = model.kernelData.domain2D.eeDomain.pointValues
        let zeta = model.kernelData.domain2D.infDomain.pointValues
        let u = (norm * (substanceData.protocell.value.convert double)).value
        let xyz = eta |> Array.mapi (fun i a-> zeta |> Array.mapi (fun j b -> [ a; b; u[i][j] ])) |> Array.concat
        let wolframData = $"{(toWolframNotation xyz)}{Nl}{Nl}"
        File.WriteAllText(wolframFileName, wolframData)


    let toWolframAnimation (name : ModelName) (duration : ClipDuration) : WolframCode =
        let a = $"""Get["C:\\GitHub\\CoreClm\\Math\\odePackChartSupport.m"];{Nl}"""
        let b = $"""createAnimation["{name.filePrefix}", Large, {duration.value}];{Nl}"""
        $"{a}{b}" |> WolframCode


    let outputChart (writeLine : ReportLine -> unit) (chartData : ChartIntData) : unit =
        ReportLine "epochNumber,food,waste,total,invariant,eeMean,eeStdDev,infMean,infStdDev" |> writeLine

        chartData.allChartData
        |> List.rev
        |> List.map (fun e -> ReportLine $"{e.epochNumber.value},{e.statData.food.value},{e.statData.waste.value},{e.statData.total.value},{e.statData.invariant.value},{e.statData.eeStatData.mean.value},{e.statData.eeStatData.stdDev.value},{e.statData.infStatData.mean.value},{e.statData.infStatData.stdDev.value}" |> writeLine)
        |> ignore


    /// That's 'D in the type signature.
    type PoissonSolverData =
        {
            initialData : PoissonInitialData
            model : EeInfIntModel
            norm : PercentPerMolecule // Use values in %.
        }

        member p.getInitialData() = p.model.intInitialValues
        member p.fullName : ModelName = p.initialData.evolutionParam.name

        static member create (i : PoissonInitialData) : PoissonSolverData =
            let model = createModel i.intModelParams i.fullName

            {
                initialData = i
                model = model
                norm = PercentPerMolecule (100.0 / (double i.intModelParams.intInitParams.totalMolecules.value)) // Use values in %.
            }

        member p.solverRunner : SolverRunner<SubstanceIntData> =
            let noOfEpochs = p.initialData.evolutionParam.noOfEpochs.value
            let psCount = p.initialData.intModelParams.eeInfModelParams.kernelParams.domainIntervals.value + 1 |> SamplerCount
            let ps = Random p.initialData.intModelParams.intInitParams.seedValue.value |> PoissonSampler.createMultiSampler psCount

            let solve (_, x0) (tryCallBack : TryCallBack<SubstanceIntData>) =
                let evolve e i =
                    let e1 = p.model.evolve ps e
                    tryCallBack.invoke (i |> decimal |> EvolutionTime) e1
                    e1

                let result = [|for i in 0..noOfEpochs -> i |] |> Array.fold evolve x0
                (noOfEpochs |> decimal |> EvolutionTime), result

            SolverRunner solve


    /// That's 'C in the type signature.
    type PoissonChartData = ChartSliceIntData


    let poissonModelGenerator (systemProxy : ModelGeneratorSystemProxy) (i : PoissonInitialData) : DistributedProcessingResult<ModelBinaryData> =
        let userProxy =
            {
                getInitialData = fun () -> i
                generateModelData = PoissonSolverData.create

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

        let result = generateModel<PoissonInitialData, PoissonSolverData> systemProxy poissonSolverId userProxy
        printfn $"result: '%A{result}'."
        result


    let runPoissonEvolution (writeLine : ReportLine -> unit) (p : PoissonParam) : RunInvariants =
        let model = createModel p.initialData.intModelParams p.fullName
        let noOfEpochs = p.initialData.evolutionParam.noOfEpochs.value
        let progressFreq = EpochInterval (noOfEpochs / 100)
        let initialValue = model.intInitialValues
        let startInv = model.invariant initialValue
        let startStat = calculateIntStat model initialValue
        let psCount = p.initialData.intModelParams.eeInfModelParams.kernelParams.domainIntervals.value + 1 |> SamplerCount
        let ps = Random p.initialData.intModelParams.intInitParams.seedValue.value |> PoissonSampler.createMultiSampler psCount
        let chartMod = p.initialData.evolutionParam.chartInterval
        let frameMod = p.initialData.evolutionParam.frameInterval
        let chartFrequency = p.initialData.evolutionParam.chartPointInterval

        let chartInitData = getChartInitData model p.initialData.evolutionParam.noOfEpochs
        let chartDataUpdater = AsyncChartIntDataUpdater(ChartIntDataUpdater(), chartInitData) :> IAsyncUpdater<ChartSliceIntData, ChartIntData>
        let getChartSliceData = getChartSliceData model p.initialData.evolutionParam.noOfEpochs chartMod
        let outputFrameData = outputFrameData model p
        let outputChart = outputChart writeLine
        let sw = Stopwatch.StartNew()

        let evolve e i =
            let epoch = EvolutionEpoch i
            let e1 = model.evolve ps e
            outputProgress sw p.initialData.evolutionParam.noOfEpochs progressFreq epoch
            if i % chartFrequency.value = 0 then getChartSliceData e1 epoch |> chartDataUpdater.addContent

            match frameMod with
            | Some v -> if i % v.value = 0 then outputFrameData e1 epoch
            | None -> ()

            e1

        let result = [|for i in 0..noOfEpochs -> i |] |> Array.fold evolve initialValue
        let endInv = model.invariant result
        let endStat = calculateIntStat model result
        let chartData = chartDataUpdater.getContent()
        chartData |> outputChart

        let wolframFileName = $@"{p.initialData.evolutionParam.outputFolder.unionText}\{p.fullName.value}.m"
        let wolframData = toWolframData model p.initialData.evolutionParam result chartData
        File.WriteAllText(wolframFileName, wolframData.value)

        let wolframAnimationFileName = $@"{p.initialData.evolutionParam.outputFolder.unionText}\{p.fullName.filePrefix}animation.m"
        let wolframAnimationData = toWolframAnimation p.fullName p.initialData.evolutionParam.duration
        File.WriteAllText(wolframAnimationFileName, wolframAnimationData.value)

        let elapsedTime = sw.Elapsed
        let formattedTime = $"%02d{elapsedTime.Days} %02d{elapsedTime.Hours}:%02d{elapsedTime.Minutes}:%02d{elapsedTime.Seconds}"
        ReportLine $"Elapsed Time: {formattedTime}." |> writeLine

        ReportLine $"noOfEpochs = {noOfEpochs}, noOfDomainPoints = {p.initialData.intModelParams.eeInfModelParams.kernelParams.domainIntervals.unionText}" |> writeLine
        ReportLine $"startInv = {startInv.value}, endInv = {endInv.value}" |> writeLine
        ReportLine $"start: food = {startStat.food.value}, waste = {startStat.waste.value}, u = {startStat.total.value}" |> writeLine
        ReportLine $"start: ee mean = {startStat.eeStatData.mean.value}, ee stdDev = {startStat.eeStatData.stdDev.value}, inf mean = {startStat.infStatData.mean.value}, inf stdDev = {startStat.infStatData.stdDev.value}" |> writeLine
        ReportLine $"end: food = {endStat.food.value}, waste = {endStat.waste.value}, u = {endStat.total.value}" |> writeLine
        ReportLine $"end: ee mean = {endStat.eeStatData.mean.value}, ee stdDev = {endStat.eeStatData.stdDev.value}, inf mean = {endStat.infStatData.mean.value}, inf stdDev = {endStat.infStatData.stdDev.value}" |> writeLine

        // TODO kk:20231216 - Temporarily return this. Decide what to do with the return value. It is not really needed except for tests.
        { startInvariant = startInv; endInvariant = endInv }
