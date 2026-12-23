namespace FredholmSolver

open FredholmSolver.Primitives
open Softellect.Analytics.FFMpeg
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.Sys.Primitives
open Softellect.Math.Evolution
open FredholmSolver.Kernel
open FredholmSolver.Common

module Solver =

    /// How many charts to capture during a run.
    type ChartCount =
        | ChartCount of int

        member this.value = let (ChartCount v) = this in v


    /// The largest number of points a time-dependent chart may have.
    type ChartPointLimit =
        | ChartPointLimit of int

        member this.value = let (ChartPointLimit v) = this in v


    /// How many frames the animation of a run has.
    type FrameCount =
        | FrameCount of int

        member this.value = let (FrameCount v) = this in v

        /// Each frame is made from one detailed result.
        member this.toNoOfResultDetailedPoints : NoOfResultDetailedPoints = NoOfResultDetailedPoints this.value


    /// Something is done at every epoch that this number divides.
    type EpochInterval =
        | EpochInterval of int

        member this.value = let (EpochInterval v) = this in v


    /// Turns a number of molecules into percents of all the molecules of the run.
    type PercentPerMolecule =
        | PercentPerMolecule of double

        member this.value = let (PercentPerMolecule v) = this in v


    /// A line of the report that a run writes.
    type ReportLine =
        | ReportLine of string

        member this.value = let (ReportLine v) = this in v


    /// The invariant before and after a run: they should be the same.
    type RunInvariants =
        {
            startInvariant : MoleculeCount
            endInvariant : MoleculeCount
        }


    // The union text, `FolderName "Data"`: file names, reports and logs carry it today. A usable path needs `.value`.
    type FolderName
        with

        member f.unionText : string = $"FolderName \"{f.value}\""


    type FileName
        with

        member f.unionText : string = $"FileName \"{f.value}\""


    type NoOfEpochs
        with

        member n.unionText : string = $"NoOfEpochs {n.value}"


    type MoleculeCount
        with

        member m.unionText : string = $"MoleculeCount {m.value}L"


    type RunQueueId
        with

        member q.unionText : string = $"RunQueueId {q.value}"


    type EvolutionTime
        with

        /// Evolution time is effectively measured in ints.
        member t.toEvolutionEpoch : EvolutionEpoch = EvolutionEpoch (int t.value)


    type ModelName
        with

        /// The frames of an animation are named as all other files of the run.
        member n.toAnimationFilePrefix : AnimationFilePrefix = AnimationFilePrefix n.filePrefix


    /// A collection of parameters needed for Poisson-based evolution.
    type PoissonEvolutionParam =
        {
            /// Number of evolution epochs.
            noOfEpochs : NoOfEpochs

            /// Number of charts to capture during the evolution of the system.
            noOfCharts : ChartCount option

            /// Maximum number of points in time-dependent charts.
            maxChartPoints : ChartPointLimit

            /// Number of frames in the output animation.
            noOfFrames : FrameCount option

            /// Clip duration in seconds.
            duration : ClipDuration

            /// Human-readable model name for convenience.
            name : ModelName

            /// Folder where to put intermediate "data" files.
            dataFolder : FolderName

            /// Folder where to put the final "output" files.
            outputFolder : FolderName

            /// Location of support folder, which contains the necessary ".m" file(s).
            odePackChartSupportFolder : FolderName
        }

        /// The epochs at which a chart is captured.
        member p.chartInterval : EpochInterval option = p.noOfCharts |> Option.map (fun v -> p.noOfEpochs.value / v.value |> EpochInterval)

        /// The epochs at which a frame is written.
        member p.frameInterval : EpochInterval option = p.noOfFrames |> Option.map (fun v -> max (p.noOfEpochs.value / v.value) 1 |> EpochInterval)

        /// The epochs that become points of the time-dependent charts.
        member p.chartPointInterval : EpochInterval =
            if p.noOfEpochs.value <= p.maxChartPoints.value then EpochInterval 1 else p.noOfEpochs.value / p.maxChartPoints.value |> EpochInterval

        static member defaultValue (n : NoOfEpochs) (name : ModelName) =
            {
                noOfEpochs = n
                noOfCharts = Some (ChartCount 20)
                maxChartPoints = ChartPointLimit 100_000
                noOfFrames = Some (FrameCount 200)
                duration = ClipDuration 50.0
                name = name
                dataFolder = FolderName "Data"
                outputFolder = FolderName "Output"
                odePackChartSupportFolder = FolderName @"C:\\GitHub\\CoreClm\\Math\\odePackChartSupport.m" // Need \\ for Wolfram.
            }


    /// That's 'I in the type signature.
    type PoissonInitialData =
        {
            intModelParams : EeInfIntModelParams
            evolutionParam : PoissonEvolutionParam
        }

        member p.fullName : ModelName = p.evolutionParam.name
        static member defaultValue (mp : EeInfIntModelParams) (n : NoOfEpochs) (name : ModelName) =
            {
                intModelParams = mp
                evolutionParam = PoissonEvolutionParam.defaultValue n name
            }

        member p.modelString =
            let a = p.intModelParams.modelString
            let b = ModelNamePart.tryCreate (0L, int64 p.evolutionParam.noOfEpochs.value) |> Option.map _.value |> Option.defaultValue EmptyString
            $"{a}_{b}"


    type PoissonParam =
        {
            runQueueId : RunQueueId
            initialData : PoissonInitialData
        }

        static member defaultValue (mp : EeInfIntModelParams) (n : NoOfEpochs) (name : ModelName) =
            {
                runQueueId = RunQueueId.getNewId()
                initialData = PoissonInitialData.defaultValue mp n name
            }

        member p.modelString = p.initialData.modelString
        member p.fullName : ModelName = p.initialData.fullName


    /// That's 'P in the type signature. The Poisson solvers report no progress data of their own.
    type PoissonProgressData =
        | NoPoissonProgressData

        static member defaultValue = NoPoissonProgressData
