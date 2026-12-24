namespace ContGen

open ContGenServiceInfo.ServiceInfo
open ContGenServiceInfo.ContGenWcfCarrier
open ClmSys.ContGenData

module ContGenServiceResponse =

    /// The ContGen service as its administration calls it.
    type ContGenResponseHandler (access : ContGenServiceAccessInfo) =

        interface IContGenService with
            member _.tryCancelRunQueue q c = callTryCancelRunQueue access q c
            member _.tryRequestResults q n = callTryRequestResults access q n
            member _.tryReset q = callTryReset access q
