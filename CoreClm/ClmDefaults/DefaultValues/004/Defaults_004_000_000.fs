namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open ClmSys.ModelPrimitives
open Clm.ReactionRatesBase

module Defaults_004_000_000 =

    let private nsd =
        [
            0.00
            0.10
            //0.20
            //0.30
            //0.40
            //0.50
            //0.60
            //0.70
            //0.80
            //0.90
            //1.00
        ]
        |> List.map DistributionThreshold
        |> withRowNumber


    let private mcl =
        [
            (0.000_000_100, 2_000.0)
            (0.000_000_200, 2_000.0)
            (0.000_000_500, 2_000.0)
            (0.000_001_000, 2_000.0)
            (0.000_002_000, 2_000.0)
            (0.000_005_000, 2_000.0)
            (0.000_010_000, 2_000.0)
            (0.000_020_000, 2_000.0)
            (0.000_050_000, 2_000.0)
        ]
        |> List.map (fun (a, b) -> Some (DistributionThreshold a), RateMultiplier b)
        |> withRowNumber


    let private getDefaultValue ((n : DefaultValueOffset, s : DistributionThreshold), (m : DefaultValueOffset, (a : DistributionThreshold option, b : RateMultiplier))) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 4_000_000_000L + DefaultValueStride 20L * m + n
        let description = None
        let catRateGenType = ByEnantiomerPairs FixedVal
        let successNumberType = ThresholdBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
            //===========================================================
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), None)
            let catSynthRndParam = (synthParam, Some (DistributionThreshold 0.000_100), RateMultiplier 100_000.0)
            let catSynthParam = ReactionRateProviderParams.defaultCatSynthSimParam catSynthRndParam (Some s) catRateGenType
            //===========================================================
            let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (Some (RateScale 0.001), None)
            let catDestrRndParam = (destrParam, Some (DistributionThreshold 0.000_100), RateMultiplier 100_000.0)
            let catDestrParam = ReactionRateProviderParams.defaultCatDestrSimParam catDestrRndParam (Some s) catRateGenType
            //===========================================================
            let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (RateScale 1.0, RateScale 1.0)
            let catLigParam = ReactionRateProviderParams.defaultCatLigRndParam (ligParam, a, b) catRateGenType
            //===========================================================
            let rates =
                [
                    wasteRecyclingParam

                    synthParam |> SynthesisRateParam
                    catSynthParam

                    destrParam |> DestructionRateParam
                    catDestrParam

                    ligParam |> LigationRateParam
                    catLigParam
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

    let defaultValues_004_000_000 : list<ClmDefaultValue> =
        (List.allPairs nsd mcl)
        |> List.map getDefaultValue
        |> updateDescription (ModelDescription "Catalytic synthesis / forward only + catalytic destruction / forward only for n = 20 (both scarcity param = 100, vary both sim param) with catRateGenType = ByEnantiomerPairs FixedVal, successNumberType = ThresholdBased, w = 0.1, vary cat ligation.")
