namespace ClmDefaults
open Clm.ModelParams
open ClmSys.ModelPrimitives

module AllDefaults_002 =
    let defaultValues_002 : list<ClmDefaultValue> =
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 1.0.")
            Defaults_002_000_016.defaultValues_002_000_016
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 1.0.")
            Defaults_002_000_018.defaultValues_002_000_018
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 0.2.")
            Defaults_002_000_116.defaultValues_002_000_116
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 0.2.")
            Defaults_002_000_118.defaultValues_002_000_118
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 0.5.")
            Defaults_002_000_216.defaultValues_002_000_216
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 0.5.")
            Defaults_002_000_218.defaultValues_002_000_218
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 50, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 0.001 - 0.05.")
            Defaults_002_000_316.defaultValues_002_000_316
        @
        updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 0.001 - 0.05.")
            Defaults_002_000_318.defaultValues_002_000_318
