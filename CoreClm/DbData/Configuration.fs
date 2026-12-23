namespace DbData

open System
open System.Data.SQLite
open FSharp.Data.Sql

open Softellect.Sys.Retry
open Softellect.Sys.AppSettings

open Primitives.VersionInfo
//open ClmSys.GeneralPrimitives
open System.Data
open System.Data.SqlClient
open ClmSys.GeneralErrors
open ClmSys.ClmErrors
//open Primitives.GeneralData
open Softellect.Sys.Primitives

module Configuration =

    [<Literal>]
    let ContGenDbName = ContGenBaseName


    [<Literal>]
    let AppConfigFile : string = __SOURCE_DIRECTORY__ + @"\app.config"


    [<Literal>]
    let ContGenConnectionStringValue = "Server=localhost;Database=" + ContGenDbName + ";Integrated Security=SSPI"


    let contGenConnectionStringKey = ConfigKey "ContGenService"
    //let messagingConnectionStringKey = ConfigKey "MessagingService"
    //let workerNodeConnectionStringKey = ConfigKey "WorkerNodeService"


    /// STL's ConnectionString door refuses an empty entry, so a blank setting falls back to the default here too.
    let private getConnectionString (fileName : FileName) connKey (defaultValue : string) =
        match AppSettingsProvider.tryCreate fileName with
        | Ok provider ->
            match provider.tryGetConnectionString connKey with
            | Ok (Some s) -> s
            | _ -> ConnectionString defaultValue
        | _ -> ConnectionString defaultValue


    let private getContGenConnectionStringImpl() = getConnectionString appSettingsFile contGenConnectionStringKey ContGenConnectionStringValue


    let private contGenConnectionString = Lazy<ConnectionString>(getContGenConnectionStringImpl)
    let getContGenConnectionString() = contGenConnectionString.Value


    [<Literal>]
    let ClmCommandTimeout = 7200


    [<Literal>]
    let ContGenSqlProviderName : string = "name=ContGenService"


    //[<Literal>]
    //let MessagingDbName = MsgSvcBaseName


    //[<Literal>]
    //let MessagingConnectionStringValue = "Server=localhost;Database=" + MessagingDbName + ";Integrated Security=SSPI"


    //let private getMessagingConnectionStringImpl() = getConnectionString appSettingsFile messagingConnectionStringKey MessagingConnectionStringValue
    //let private messagingConnectionString = Lazy<ConnectionString>(getMessagingConnectionStringImpl)
    //let getMessagingConnectionString() = messagingConnectionString.Value


    //[<Literal>]
    //let MessagingSqlProviderName : string = "name=MessagingService"


    //[<Literal>]
    //let WorkerNodeDbName = WorkerNodeSvcBaseName


    //[<Literal>]
    //let WorkerNodeConnectionStringValue = "Server=localhost;Database=" + WorkerNodeDbName + ";Integrated Security=SSPI"


    //let private getWorkerNodeConnectionStringImpl() = getConnectionString AppSettingsFile workerNodeConnectionStringKey WorkerNodeConnectionStringValue
    //let private workerNodeConnectionString = Lazy<ConnectionString>(getWorkerNodeConnectionStringImpl)
    //let getWorkerNodeSvcConnectionString() = workerNodeConnectionString.Value


    //[<Literal>]
    //let WorkerNodeSqlProviderName : string = "name=WorkerNodeService"


    //let buildConnectionString (key : string) : string =
    //    [
    //        Some $"Server=localhost;Database=%s{key};Integrated Security=SSPI"
    //    ]
    //    |> List.pick (fun x -> x)


    //let openConnIfClosed (conn : SqlConnection) =
    //    match conn.State with
    //    | ConnectionState.Closed -> do conn.Open()
    //    | _ -> ()


    //let getOpenConn (c : unit -> ConnectionString) =
    //    let conn = new SqlConnection(c().value)
    //    openConnIfClosed conn
    //    conn


    //let getOpenSqliteConn (SqliteConnectionString connectionString) =
    //    let conn = new SQLiteConnection(connectionString)
    //    conn.Open()
    //    conn


    //let toError g f = f |> g |> DbErr |> Error
    //let addError g f e = ((f |> g |> DbErr) + e) |> Error
    //let mapException e = e |> DbExn |> DbErr
    //let mapExceptionToError e = e |> DbExn |> DbErr |> Error


    ///// Maps missing value (None) to DbErr.
    //let mapDbError f i v =
    //    v
    //    |> Option.map Ok
    //    |> Option.defaultValue (i |> f |> DbErr |> Error)


    //let tryDbFun g =
    //    let w() =
    //        try
    //            g()
    //        with
    //        | e -> mapExceptionToError e

    //    tryRopFun mapException w


    /// The first column of the first row a stored procedure returned, when it is an int32: the number of updated rows.
    /// Was Softellect.Sys.DataAccess.mapIntScalar until STL dropped SQLProvider (its spec 0256).
    let mapIntScalar (r : Common.SqlEntity[]) : int option =
        r
        |> Array.tryHead
        |> Option.bind (fun e -> e.ColumnValues |> Seq.tryHead)
        |> Option.bind (fun (_, v) -> match v with | :? Int32 as i -> Some i | _ -> None)


    ///// Binds an unsuccessful database update operation to a given continuation function.
    //let bindError f q r =
    //    match r = 1 with
    //    | true -> Ok ()
    //    | false -> toError f q


    ///// Binds an unsuccessful database update operation to a given continuation function.
    //let bindOptionError f q r =
    //    match r = (Some 1) with
    //    | true -> Ok ()
    //    | false -> toError f q


    /// Binds an unsuccessful single row update to an error continuation function.
    /// Was Softellect.Sys.DataAccess.bindIntScalar until STL dropped SQLProvider (its spec 0256).
    let bindIntScalar (f : 'Q -> 'E) (q : 'Q) (r : Common.SqlEntity[]) : Result<unit, 'E> =
        r |> mapIntScalar |> Softellect.Sys.DataAccess.bindOptionError f q
