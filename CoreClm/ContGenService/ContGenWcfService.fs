namespace ContGenService

open System

open Softellect.Sys
open Softellect.Wcf.Service
open ClmSys.Logging
open ClmSys.ClmErrors
open ClmSys.ContGenErrors
open ContGen.ModelRunner
open ContGenServiceInfo.ServiceInfo
open ContGenServiceInfo.ContGenWcfCarrier
open ContGenService.SvcCommandLine

module ContGenWcfService =

    type ContGenWcfServiceData = WcfServiceData<ContGenServiceData>

    let contGenServiceData = Lazy<Result<ContGenServiceData, ClmError>>(fun () -> tryGetContGenServiceData (Logger.defaultValue) [])


    let private tryCreateModelRunner() =
        match contGenServiceData.Value with
        | Ok data ->
            match ModelRunner.create None data.modelRunnerData with
            | Ok v -> Ok v
            | Error e -> TryCreateModelRunnerErr e |> ContGenServiceErr |> Error
        | Error e -> Error e


    let private modelRunner = new Lazy<ClmResult<ModelRunner>>(tryCreateModelRunner)


    let tryStartModelRunner() =
        match modelRunner.Value with
        | Ok service -> service.start() |> Ok
        | Error e -> Error e


    /// What the service does for its administration; ContGenWcfCarrier.ContGenWcfService puts it on the wire.
    type ContGenServiceImpl() =
        let tryCancelRunQueue q c = modelRunner.Value |> Rop.bind (fun e -> e.tryCancelRunQueue q c)
        let tryRequestResults q c = modelRunner.Value |> Rop.bind (fun e -> e.tryRequestResults q c)
        let tryReset q = modelRunner.Value |> Rop.bind (fun e -> e.tryReset q)

        interface IContGenService with
            member _.tryCancelRunQueue q c = tryCancelRunQueue q c
            member _.tryRequestResults q c = tryRequestResults q c
            member _.tryReset q = tryReset q


    type ContGenWcfServiceImpl = WcfService<ContGenWcfService, IContGenWcfService, ContGenServiceData>
