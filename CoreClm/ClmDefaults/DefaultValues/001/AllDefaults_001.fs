namespace ClmDefaults
open Clm.ModelParams
open ClmSys.ModelPrimitives

module AllDefaults_001 =

    let defaultValues_001 : list<ClmDefaultValue> =
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrSim = 0.20, vary catDestrScarcity) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_007.defaultValues_001_000_007
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both sim param = 0.20, vary both scarcity param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_009.defaultValues_001_000_009
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthSim = 0.20, vary catSynthScarcity) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_010.defaultValues_001_000_010
        @
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrScarcity = 20, vary catDestrSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_011.defaultValues_001_000_011
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthScarcity = 20, vary catSynthSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_012.defaultValues_001_000_012
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_016.defaultValues_001_000_016
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 20, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_017.defaultValues_001_000_017
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_018.defaultValues_001_000_018
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 200, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_019.defaultValues_001_000_019

        @
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrScarcity = 50, vary catDestrSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_021.defaultValues_001_000_021
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthScarcity = 50, vary catSynthSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_022.defaultValues_001_000_022
        @
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrScarcity = 100, vary catDestrSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_023.defaultValues_001_000_023
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthScarcity = 100, vary catSynthSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_024.defaultValues_001_000_024
        @
        updateDescription (ModelDescription "Catalytic destruction / forward only for n = 20 (catDestrScarcity = 200, vary catDestrSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_025.defaultValues_001_000_025
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only for n = 20 (catSynthScarcity = 200, vary catSynthSim) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased.")
            Defaults_001_000_026.defaultValues_001_000_026

        @
        Defaults_001_001_018.defaultValues_001_001_018
        @
        Defaults_001_001_022.defaultValues_001_001_022
