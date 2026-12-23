namespace ClmDefaults
open Clm.ModelParams
open ClmSys.ModelPrimitives

module AllDefaults_003 =
    let defaultValues_003 : list<ClmDefaultValue> =
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 10.0.")
            Defaults_003_000_016.defaultValues_003_000_016
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 10.0.")
            Defaults_003_000_018.defaultValues_003_000_018
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 2.0.")
            Defaults_003_000_116.defaultValues_003_000_116
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 2.0.")
            Defaults_003_000_118.defaultValues_003_000_118
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 5.0.")
            Defaults_003_000_216.defaultValues_003_000_216
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 5.0.")
            Defaults_003_000_218.defaultValues_003_000_218
