namespace ClmDefaults
open Clm.ModelParams
open ClmSys.ModelPrimitives

module AllDefaults_000 =

    let defaultValues_000 : list<ClmDefaultValue> =
        updateDescription (ModelDescription "Catalytic destruction for n = 20.") [ Defaults_000_000.defaultValue_000_000 ]
        @
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrSim = 0.20, vary catDestrScarcity).")
            Defaults_000_007.defaultValues_000_007
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both sim param = 0.20, vary both scarcity param).")
            Defaults_000_009.defaultValues_000_009
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthSim = 0.20, vary catSynthScarcity).")
            Defaults_000_010.defaultValues_000_010
        @
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrScarcity = 20, vary catDestrSim).")
            Defaults_000_011.defaultValues_000_011
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthScarcity = 20, vary catSynthSim).")
            Defaults_000_012.defaultValues_000_012
        @
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrScarcity = 20, catDestrSim = 0.20, vary wasteRecyclingRate).")
            Defaults_000_013.defaultValues_000_013
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthScarcity = 20, catSynthSim = 0.20, vary wasteRecyclingRate).")
            Defaults_000_014.defaultValues_000_014
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both sim param = 0.20, vary both scarcity param), wasteRecyclingRate upped to 10.0.")
            Defaults_000_015.defaultValues_000_015
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param).")
            Defaults_000_016.defaultValues_000_016


        @
        updateDescription (ModelDescription "Tests.") [ Defaults_999_999.defaultValue_999_999 ]

