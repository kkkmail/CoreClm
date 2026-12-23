namespace ClmSys

open System

//open Primitives.GeneralPrimitives
open Softellect.Messaging.Primitives
open Softellect.Sys.Primitives

//open GeneralPrimitives
//open WorkerNodePrimitives

module ContGenPrimitives =

    [<Literal>]
    let DefaultMinEe = 0.000_1


    type ContGenServiceName =
        | ContGenServiceName of ServiceName

        member this.value = let (ContGenServiceName v) = this in v
        static member httpServiceName = "ContGenHttpService" |> ServiceName |> ContGenServiceName
        static member netTcpServiceName = "ContGenNetTcpService" |> ServiceName |> ContGenServiceName


    type MinUsefulEe =
        | MinUsefulEe of double

        member this.value = let (MinUsefulEe v) = this in v
        static member defaultValue = MinUsefulEe DefaultMinEe


    type ModelDataId =
        | ModelDataId of Guid

        member this.value = let (ModelDataId v) = this in v
        static member getNewId() = Guid.NewGuid() |> ModelDataId


    type ClmDefaultValueId =
        | ClmDefaultValueId of int64

        member df.value = let (ClmDefaultValueId v) = df in v

        /// The id as an F# literal of nine digits, 000999999L. Names and generated code show an id this way.
        member df.describe : string = df.value.ToString().PadLeft(9, '0') + "L"
        override df.ToString() = df.describe

        /// The id as a union case prints, without the leading zeros of describe.
        member df.caseText : string = $"ClmDefaultValueId {df.value}L"


    type ClmTaskPriority =
        | ClmTaskPriority of int

        member df.value = let (ClmTaskPriority v) = df in v
        static member defaultValue = ClmTaskPriority 1_000


    type ClmTaskStatus =
        | ActiveClmTask
        | InactiveClmTask

        member s.value =
            match s with
            | ActiveClmTask -> 0
            | InactiveClmTask -> 1

        static member tryCreate i =
            match i with
            | 0 -> Some ActiveClmTask
            | 1 -> Some InactiveClmTask
            | _ -> None


    type ClmTaskId =
        | ClmTaskId of Guid

        member this.value = let (ClmTaskId v) = this in v
        static member getNewId() = Guid.NewGuid() |> ClmTaskId


    /// How many times a task generates a model, in all or still to go.
    type RepetitionCount =
        | RepetitionCount of int

        member this.value = let (RepetitionCount v) = this in v
        static member defaultValue : RepetitionCount = RepetitionCount 1


    type ClmTaskCreatedOn =
        | ClmTaskCreatedOn of DateTime

        member this.value = let (ClmTaskCreatedOn v) = this in v


    //type ChartInfo =
    //    {
    //        runQueueId : RunQueueId
    //        defaultValueId : ClmDefaultValueId
    //        charts : list<HtmlChart>
    //    }


    //type ChartGenerationResult =
    //    | GeneratedCharts of ChartInfo
    //    | NotGeneratedCharts


    type ContGenAdmId =
        | ContGenAdmId of MessagingClientId

        member this.value = let (ContGenAdmId v) = this in v
        member this.messagingClientId = let (ContGenAdmId v) = this in v
        static member newId() = Guid.NewGuid() |> MessagingClientId |> ContGenAdmId


    ///// Number of minutes for worker node errors to expire before the node can be again included in work distribution.
    //type LastAllowedNodeErr =
    //    | LastAllowedNodeErr of int<minute>

    //    member this.value = let (LastAllowedNodeErr v) = this in v
    //    static member defaultValue = LastAllowedNodeErr 60<minute>
