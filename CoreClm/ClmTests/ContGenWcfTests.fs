namespace ClmTests

open System
open System.Net
open System.Net.Sockets
open System.Threading
open System.Threading.Tasks
open FluentAssertions
open Microsoft.Extensions.DependencyInjection
open Microsoft.Extensions.Hosting
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.Sys.AppSettings
open Softellect.Sys.Hosting.ServiceHost
open Softellect.Sys.Primitives
open Softellect.Wcf.Common
open Softellect.Wcf.Errors
open Softellect.Wcf.Program
open Softellect.Wcf.Service
open Xunit

open ClmSys.ClmErrors
open ClmSys.ContGenData
open ClmSys.ContGenErrors
open ContGenServiceInfo.ServiceInfo
open ContGenServiceInfo.ContGenWcfCarrier

/// What the ContGen service was asked, as it arrived.
type ContGenRequest =
    | CancelRequest of RunQueueId * CancellationType
    | ResultsRequest of RunQueueId * ResultNotificationType
    | ResetRequest of RunQueueId


type RecordingContGenService(answer : ContGenRequest -> UnitResult) =

    interface IContGenService with
        member _.tryCancelRunQueue q c = CancelRequest (q, c) |> answer
        member _.tryRequestResults q n = ResultsRequest (q, n) |> answer
        member _.tryReset q = ResetRequest q |> answer

    interface IHostedService with
        member _.StartAsync _ = Task.CompletedTask
        member _.StopAsync _ = Task.CompletedTask


/// The two ends of the ContGen administration wire against each other, on loopback. Needs no database.
type ContGenWcfTests() =

    let getFreePort () : ServicePort =
        let listener = new TcpListener(IPAddress.Loopback, 0)
        listener.Start()
        let port = (listener.LocalEndpoint :?> IPEndPoint).Port
        listener.Stop()
        ServicePort port

    let getAccessInfo () : ServiceAccessInfo =
        HttpServiceAccessInfo.create (ServiceAddress localHost) (getFreePort ()) (ServiceName ContGenWcfServiceName) |> HttpServiceInfo

    /// Runs `check` while the service listens at `access`.
    let withService (access : ServiceAccessInfo) (answer : ContGenRequest -> UnitResult) (check : ContGenServiceAccessInfo -> unit) : unit =
        use started = new ManualResetEventSlim(false)
        let mutable lifetime : IHostApplicationLifetime option = None

        let onBuilt (_ : ServiceAccessInfo) (host : IHost) : unit =
            let applicationLifetime = host.Services.GetRequiredService<IHostApplicationLifetime>()
            lifetime <- Some applicationLifetime
            applicationLifetime.ApplicationStarted.Register(fun () -> started.Set()) |> ignore

        let programData =
            {
                serviceAccessInfo = access
                getService = fun () -> RecordingContGenService answer
                getWcfService = fun service -> ContGenWcfService service
                saveSettings = fun () -> ()
                configureServices = None
                configureServiceLogging = fun _ -> ()
                configureLogging = fun _ -> ()
                postBuildHandler = Some onBuilt
                serverCertificate = WcfLoopbackOnly
            }

        let running =
            Task.Run(fun () ->
                wcfMain<RecordingContGenService, IContGenWcfService, ContGenWcfService> (ProgramName "ContGenWcfTests") programData (CommandLineArgs [||]))

        started.Wait(TimeSpan.FromSeconds 60.0).Should().BeTrue("the service must start") |> ignore

        try
            ContGenServiceAccessInfo access |> check
        finally
            lifetime |> Option.iter _.StopApplication()
            running.Wait(TimeSpan.FromSeconds 60.0) |> ignore

    let requestsArriveAndAnswersReturn (access : ServiceAccessInfo) : unit =
        let runQueueId = RunQueueId.getNewId()
        let refusal : UnitResult = "refused" |> WcfCriticalErr |> TryResetWcfErr |> ContGenServiceErr |> Error
        let received = ResizeArray<ContGenRequest>()

        let answer (request : ContGenRequest) : UnitResult =
            received.Add request
            match request with
            | ResetRequest _ -> refusal
            | _ -> Ok()

        withService access answer (fun service ->
            let cancelled = callTryCancelRunQueue service runQueueId (CancelWithResults (Some "enough"))
            let requested = callTryRequestResults service runQueueId ForceResultGeneration
            let reset = callTryReset service runQueueId

            $"%A{cancelled}".Should().Be($"%A{(Ok() : UnitResult)}") |> ignore
            $"%A{requested}".Should().Be($"%A{(Ok() : UnitResult)}") |> ignore
            $"%A{reset}".Should().Be($"%A{refusal}") |> ignore)

        let sent = [ CancelRequest (runQueueId, CancelWithResults (Some "enough")); ResultsRequest (runQueueId, ForceResultGeneration); ResetRequest runQueueId ]
        Assert.Equal<ContGenRequest list>(sent, List.ofSeq received)

    [<Fact>]
    member _.``ContGen requests arrive and answers return over http on loopback`` () : unit = getAccessInfo () |> requestsArriveAndAnswersReturn

    [<Fact>]
    member _.``ContGen client never dials another machine`` () : unit =
        let address = ServiceAddress.tryCreate "192.0.2.1" |> Option.defaultWith (fun () -> failwith "not an address")
        let remote = HttpServiceAccessInfo.create address (ServicePort 5000) (ServiceName ContGenWcfServiceName)
        let answer = callTryReset (HttpServiceInfo remote |> ContGenServiceAccessInfo) (RunQueueId.getNewId())

        match answer with
        | Error (ContGenServiceErr (TryResetWcfErr (WcfCriticalErr reason))) -> reason.Should().Contain("loopback only") |> ignore
        | other -> failwith $"the call was not refused: %A{other}"
