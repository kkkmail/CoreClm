namespace ClmSys

open System
open ClmSys.ModelPrimitives
open ClmSys.ContGenPrimitives
open ClmSys.SolverRunnerPrimitives
open Softellect.DistributedProcessing.Primitives.Common
//open Primitives.SolverPrimitives

module SolverData =

    type EarlyExitCheckFrequency =
        | EarlyExitCheckFrequency of TimeSpan

        member this.value = let (EarlyExitCheckFrequency v) = this in v

        static member defaultValue = TimeSpan.FromHours(1.0) |> EarlyExitCheckFrequency


    /// How long a run may take by the clock before an early exit stops it.
    type MaxRunTime =
        | MaxRunTime of TimeSpan

        member this.value = let (MaxRunTime v) = this in v

        static member defaultValue : MaxRunTime = TimeSpan.FromDays 20.0 |> MaxRunTime


    /// Collection of "standard" early exit parameters.
    type EarlyExitParam =
        {
            earlyExitCheckFreq : EarlyExitCheckFrequency
            quickProgress : decimal
            quickMinEe : EnantiomericExcess
            standardProgress : decimal
            standardMinEe : EnantiomericExcess
            slowProgress : decimal
            slowMinEe : EnantiomericExcess
            maxRunTime : MaxRunTime
        }

        static member defaultValue =
            {
                earlyExitCheckFreq = EarlyExitCheckFrequency.defaultValue
                quickProgress = 0.01M
                quickMinEe = EnantiomericExcess 0.30
                standardProgress = 0.05M
                standardMinEe = EnantiomericExcess 0.20
                slowProgress = 0.10M
                slowMinEe = EnantiomericExcess 0.15
                maxRunTime = MaxRunTime.defaultValue
            }


    type RunnerControlData =
        {
            minUsefulEe : MinUsefulEe
            noOfProgressPoints : NoOfProgressPoints
            earlyExitParamOpt : EarlyExitParam option
            absoluteTolerance : AbsoluteTolerance
        }
