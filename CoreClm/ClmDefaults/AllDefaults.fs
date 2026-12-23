namespace ClmDefaults
open Clm.ModelParams

module AllDefaults =

    let defaultValues =

        AllDefaults_000.defaultValues_000
        @
        AllDefaults_001.defaultValues_001
        @
        AllDefaults_002.defaultValues_002
        @
        AllDefaults_003.defaultValues_003
        @
        AllDefaults_004.defaultValues_004

        |> List.map (fun e -> e.clmDefaultValueId, e)
        |> Map.ofList


    let tryGetDefaultValues i = defaultValues.TryFind i
