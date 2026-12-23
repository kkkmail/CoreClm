namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open Clm.ReactionRatesBase

module Defaults_001_000_010 =

    let private ns =
        [
            (0L,  10)
            (1L,   5)
            (2L,  20)
            (3L,  50)
            (4L,   2)
            (5L, 100)
            (6L, 200)
            (7L,   0)
        ]
        |> List.map (fun (n, s) -> DefaultValueOffset n, DistributionThreshold ((double s) / 1_000_000.0))


    let private getDefaultValue (n : DefaultValueOffset, s : DistributionThreshold) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 1_000_010_000L + n
        let description = None
        let catRateGenType = ByEnantiomerPairs FixedVal
        let successNumberType = ThresholdBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
            //===========================================================
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), None)
            let catSynthRndParam = (synthParam, Some s, RateMultiplier 100_000.0)
            let catSynthParam = ReactionRateProviderParams.defaultCatSynthSimParam catSynthRndParam (Some (DistributionThreshold 0.20)) catRateGenType
            //===========================================================
            let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (Some (RateScale 0.001), None)
            //===========================================================
            let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (RateScale 1.0, RateScale 1.0)
            //===========================================================
            let rates =
                [
                    wasteRecyclingParam

                    synthParam |> SynthesisRateParam
                    catSynthParam

                    destrParam |> DestructionRateParam

                    ligParam |> LigationRateParam
                ]
            //===========================================================

            {
                rateParams = rates
                successNumberType = successNumberType
            }

        {
            clmDefaultValueId = clmDefaultValueId
            defaultRateParams = defaultRateParams
            description = description
        }


    let defaultValues_001_000_010 : list<ClmDefaultValue> = ns |> List.map getDefaultValue
