namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open Clm.ReactionRatesBase

module Defaults_000_014 =

    let private nw =
        [
            ( 0L,   0.10)
            ( 1L,   1.00)
            ( 2L,  10.00)
            ( 3L, 100.00)
            ( 4L,   0.20)
            ( 5L,   0.50)
            ( 6L,   2.00)
            ( 7L,   5.00)
            ( 8L,  20.00)
            ( 9L,  50.00)
            (10L,   0.01)
            (11L,   0.02)
            (12L,   0.05)
        ]
        |> List.map (fun (n, w) -> DefaultValueOffset n, ReactionRate w)


    let private getDefaultValue (n : DefaultValueOffset, w : ReactionRate) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 14_000L + n
        let description = None
        let catRateGenType = ByEnantiomerPairs DistrBased
        let successNumberType = RandomValueBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam w
            //===========================================================
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), None)
            let catSynthRndParam = (synthParam, Some (DistributionThreshold 0.000_020), RateMultiplier 100_000.0)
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


    let defaultValues_000_014 : list<ClmDefaultValue> = nw |> List.map getDefaultValue
