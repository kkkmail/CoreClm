namespace Clm

open System

//open Primitives.GeneralPrimitives
//open Primitives.SolverPrimitives
open Softellect.Sys
open Softellect.Sys.Core
open Softellect.Sys.Primitives
open Softellect.Sys.AppSettings
open Softellect.Wcf.Common
open Softellect.Wcf.Service
open Softellect.Messaging.Primitives
open Softellect.Messaging.ServiceInfo
open Softellect.Messaging.Service
open Softellect.Messaging.Client
open Softellect.Messaging.Errors

//open ClmSys.MessagingData
open ClmSys.SolverRunnerPrimitives
open Primitives.VersionInfo
//open ClmSys.WorkerNodeData
//open ContGenServiceInfo.ServiceInfo
open Clm.CalculationData
open Clm.ModelParams
open ClmSys.ContGenPrimitives
open ClmSys.ModelPrimitives
//open ClmSys.WorkerNodePrimitives
//open ClmSys.PartitionerPrimitives
open ClmSys.ClmErrors
//open ClmSys.GeneralPrimitives
open Clm.ChartData
//open Primitives.GeneralData
open ClmSys.SolverData

module EarlyExit =

    type EarlyExitData = ChartData


    /// Which rules fired and on what values.
    type EarlyExitMessage =
        | EarlyExitMessage of string

        member this.value = let (EarlyExitMessage v) = this in v
        member this.append (m : EarlyExitMessage) : EarlyExitMessage = this.value + ", " + m.value |> EarlyExitMessage


    type EarlyExitResult =
        | EarlyExitRequired of EarlyExitMessage
        | EarlyExitNotRequired


    type EarlyExitRule =
        | ProgressExceeds of decimal
        | MaxWeightedAverageAbsEeExceeds of EnantiomericExcess
        | MaxLastEeExceeds of EnantiomericExcess
        | MaxAverageEeExceeds of EnantiomericExcess
        | RunTimeExceeds of MaxRunTime

        member r.check (d : EarlyExitData) : EarlyExitResult =
            let toResult (fired, message) =
                match fired with
                | true -> message |> EarlyExitMessage |> EarlyExitRequired
                | false -> EarlyExitNotRequired

            match r with
            | ProgressExceeds p -> d.progress > p, $"progress: %A{d.progress} > %A{p}"
            | MaxWeightedAverageAbsEeExceeds e ->
                d.eeData.maxWeightedAverageAbsEe > e, $"maxWeightedAverageAbsEe: %A{d.eeData.maxWeightedAverageAbsEe.value} > %A{e.value}"
            | MaxLastEeExceeds e -> d.eeData.maxLastEe > e, $"maxLastEe: %A{d.eeData.maxLastEe.value} > %A{e.value}"
            | MaxAverageEeExceeds e -> d.eeData.maxAverageEe > e, $"maxAverageEe: %A{d.eeData.maxAverageEe.value} > %A{e.value}"
            | RunTimeExceeds e -> (DateTime.Now - d.startedOn.value) > e.value, $"runTime exceeds: {e.value}"
            |> toResult


    /// Any rule can be satisfied.
    type AnyRule =
        | AnyRule of list<EarlyExitRule>

        member e.value = let (AnyRule v) = e in v


    /// Outer list - all collections must be satisfied, inner list (from AnyRule) - at least one rule must be satisfied.
    type EarlyExitRuleCollection =
        | AllOfAny of list<AnyRule>


    type EarlyExitStrategy =
        | AnyRuleCollection of list<EarlyExitRuleCollection> // Any of the collections can be satisfied.

        member e.exitEarly (d : EarlyExitData) : EarlyExitResult =
            match e with
            | AnyRuleCollection c ->
                let combineOr r1 r2 =
                    match r1, r2 with
                    | EarlyExitRequired m1, EarlyExitRequired m2 -> m1.append m2 |> EarlyExitRequired
                    | EarlyExitRequired m, EarlyExitNotRequired | EarlyExitNotRequired, EarlyExitRequired m -> EarlyExitRequired m
                    | EarlyExitNotRequired, EarlyExitNotRequired -> EarlyExitNotRequired

                let combineAnd r1 r2 =
                    match r1, r2 with
                    | EarlyExitRequired m1, EarlyExitRequired m2 -> m1.append m2 |> EarlyExitRequired
                    | _ -> EarlyExitNotRequired

                let foldInner (a : AnyRule) = a.value |> List.fold (fun acc b -> combineOr (b.check d) acc) EarlyExitNotRequired

                let chooser (AllOfAny v) =
                    match v |> List.map foldInner with
                    | [] -> None // If outer list is empty, then early exit strategy cannot work.
                    | h :: t ->
                        match t |> List.fold combineAnd h with
                        | EarlyExitRequired m -> EarlyExitRequired m |> Some
                        | EarlyExitNotRequired -> None

                // If there are no collections, then early exit strategy cannot work.
                c |> List.tryPick chooser |> Option.defaultValue EarlyExitNotRequired

        static member getEeValue (p : decimal) (e : EnantiomericExcess) : EarlyExitRuleCollection =
            [
                [
                    ProgressExceeds p
                ]
                |> AnyRule

                [
                    MaxWeightedAverageAbsEeExceeds e
                    MaxLastEeExceeds e
                    MaxAverageEeExceeds e
                ]
                |> AnyRule
            ]
            |> AllOfAny

        static member quickValue p =
                EarlyExitStrategy.getEeValue p.quickProgress p.quickMinEe

        static member standardValue p =
                EarlyExitStrategy.getEeValue p.standardProgress p.standardMinEe

        static member slowValue p =
                EarlyExitStrategy.getEeValue p.slowProgress p.slowMinEe

        static member longRunningValue p =
            [
                [ RunTimeExceeds p.maxRunTime ] |> AnyRule
            ]
            |> AllOfAny

        static member getValue p =
            [
                EarlyExitStrategy.quickValue
                EarlyExitStrategy.standardValue
                EarlyExitStrategy.slowValue
                EarlyExitStrategy.longRunningValue
            ]
            |> List.map (fun e -> e p)
            |> AnyRuleCollection


    type EarlyExitInfo =
        {
            frequency : EarlyExitCheckFrequency
            earlyExitStrategy : EarlyExitStrategy
        }

        static member getValue p =
            {
                frequency = p.earlyExitCheckFreq
                earlyExitStrategy = EarlyExitStrategy.getValue p
            }
