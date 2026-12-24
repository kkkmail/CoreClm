namespace ContGenServiceInfo

open System.ServiceModel

open Softellect.Sys
open Softellect.Sys.Primitives
open Softellect.Wcf.Errors
open Softellect.Wcf.ClientExchange
open Softellect.Wcf.ServiceExchange
open Softellect.DistributedProcessing.Primitives.Common

open ClmSys.ClmErrors
open ClmSys.ContGenErrors
open ClmSys.ContGenData
open ContGenServiceInfo.ServiceInfo

/// The WCF wire of the ContGen administration (STL specs/0256/.manual/015): the contract, the calls a client makes on it,
/// and the service side that answers them. The contract's raw bytes stay in here. The binding, the URL and the host are
/// Softellect.Wcf's, which dials and serves an endpoint with no TLS on loopback alone.
[<WireCarrier>]
module ContGenWcfCarrier =

    /// https://gist.github.com/dgfitch/661656
    [<ServiceContract(ConfigurationName = ContGenWcfServiceName)>]
    type IContGenWcfService =

        [<OperationContract(Name = "tryCancelRunQueue")>]
        abstract tryCancelRunQueue : q:byte[] -> byte[]

        [<OperationContract(Name = "tryRequestResults")>]
        abstract tryRequestResults : q:byte[] -> byte[]

        [<OperationContract(Name = "tryReset")>]
        abstract tryReset : q:byte[] -> byte[]


    type ContGenServiceAccessInfo with

        member private access.tryGetContGenWcfService () : Result<IContGenWcfService * (unit -> unit), WcfError> =
            tryGetWcfService<IContGenWcfService> access.value.communicationType (access.value.getUrl())


    type WcfError with

        member private this.toCancelRunQueueError : ClmError = this |> TryCancelRunQueueWcfErr |> ContGenServiceErr
        member private this.toRequestResultsError : ClmError = this |> TryRequestResultsWcfErr |> ContGenServiceErr
        member private this.toResetError : ClmError = this |> TryResetWcfErr |> ContGenServiceErr


    let callTryCancelRunQueue (access : ContGenServiceAccessInfo) (q : RunQueueId) (c : CancellationType) : UnitResult =
        tryCommunicate access.tryGetContGenWcfService (fun service d -> service.tryCancelRunQueue d.value |> SerializedData) _.toCancelRunQueueError (q, c)


    let callTryRequestResults (access : ContGenServiceAccessInfo) (q : RunQueueId) (n : ResultNotificationType) : UnitResult =
        tryCommunicate access.tryGetContGenWcfService (fun service d -> service.tryRequestResults d.value |> SerializedData) _.toRequestResultsError (q, n)


    let callTryReset (access : ContGenServiceAccessInfo) (q : RunQueueId) : UnitResult =
        tryCommunicate access.tryGetContGenWcfService (fun service d -> service.tryReset d.value |> SerializedData) _.toResetError q


    type ContGenWcfService(service : IContGenService) =

        interface IContGenWcfService with
            member _.tryCancelRunQueue b = (SerializedData b |> tryReply (fun (q, c) -> service.tryCancelRunQueue q c) _.toCancelRunQueueError).value
            member _.tryRequestResults b = (SerializedData b |> tryReply (fun (q, n) -> service.tryRequestResults q n) _.toRequestResultsError).value
            member _.tryReset b = (SerializedData b |> tryReply service.tryReset _.toResetError).value
