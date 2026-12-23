namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open Clm.ReactionRatesBase

module Defaults_001_000_007 =

    let private nd =
        [
            (0L,  10)
            (1L,  20)
            (2L,   5)
            (3L,  40)
            (4L,   2)
            (5L, 100)
            (6L,  50)
            (7L, 200)
        ]
        |> List.map (fun (n, d) -> DefaultValueOffset n, DistributionThreshold ((double d) / 1_000_000.0))


    let private getDefaultValue (n : DefaultValueOffset, d : DistributionThreshold) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 1_000_007_000L + n
        let description = None
        let catRateGenType = ByEnantiomerPairs FixedVal
        let successNumberType = ThresholdBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
            //===========================================================
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), None)
            //===========================================================
            let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (Some (RateScale 0.001), None)
            let catDestrRndParam = (destrParam, Some d, RateMultiplier 100_000.0)
            let catDestrParam = ReactionRateProviderParams.defaultCatDestrSimParam catDestrRndParam (Some (DistributionThreshold 0.20)) catRateGenType
            //===========================================================
            let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (RateScale 1.0, RateScale 1.0)
            //===========================================================
            let rates =
                [
                    wasteRecyclingParam

                    synthParam |> SynthesisRateParam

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


    let defaultValues_001_000_007 : list<ClmDefaultValue> = nd |> List.map getDefaultValue
