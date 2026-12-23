namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open Clm.ReactionRatesBase

module Defaults_001_000_017 =

    let private nsd =
        [
            ( 0L, 0.00)
            ( 1L, 0.10)
            ( 2L, 0.20) // Same as 9008
            ( 3L, 0.30)
            ( 4L, 0.40)
            ( 5L, 0.50)
            ( 6L, 0.60)
            ( 7L, 0.70)
            ( 8L, 0.80)
            ( 9L, 0.90)
            (10L, 1.00)
        ]
        |> List.map (fun (n, s) -> DefaultValueOffset n, DistributionThreshold s)


    let private getDefaultValue (n : DefaultValueOffset, s : DistributionThreshold) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 1_000_017_000L + n
        let description = None
        let catRateGenType = ByEnantiomerPairs FixedVal
        let successNumberType = ThresholdBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
            //===========================================================
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), None)
            let catSynthRndParam = (synthParam, Some (DistributionThreshold 0.000_020), RateMultiplier 100_000.0)
            let catSynthParam = ReactionRateProviderParams.defaultCatSynthSimParam catSynthRndParam (Some s) catRateGenType
            //===========================================================
            let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (Some (RateScale 0.001), None)
            let catDestrRndParam = (destrParam, Some (DistributionThreshold 0.000_020), RateMultiplier 100_000.0)
            let catDestrParam = ReactionRateProviderParams.defaultCatDestrSimParam catDestrRndParam (Some s) catRateGenType
            //===========================================================
            let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (RateScale 1.0, RateScale 1.0)
            //===========================================================
            let rates =
                [
                    wasteRecyclingParam

                    synthParam |> SynthesisRateParam
                    catSynthParam

                    destrParam |> DestructionRateParam
                    catDestrParam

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


    let defaultValues_001_000_017 : list<ClmDefaultValue> = nsd |> List.map getDefaultValue
