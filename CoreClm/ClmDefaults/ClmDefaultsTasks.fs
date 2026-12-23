namespace ClmDefaults

open AllDefaults
open DefaultValuesExt
open DbData.Configuration
open DbData.DatabaseTypesDbo
open DbData.DatabaseTypesClm
open Clm.ModelParams

module ClmDefaultsTasks =

    let saveAllDefaults() =
        printfn "saveAllDefaults: Saving all defaults."

        let saveDefault (_, (d : ClmDefaultValue)) =
            printfn $"    {d.clmDefaultValueId.caseText}"

            match upsertClmDefaultValue getContGenConnectionString d with
            | Ok() -> ()
            | Error e -> printfn $"saveAllDefaults: Error - {e}"

        defaultValues
        |> Map.toList
        |> List.map saveDefault
        |> ignore

        printfn "Completed."
