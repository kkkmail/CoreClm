namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open ClmSys.ModelPrimitives
open Clm.ReactionRatesBase

module Defaults_999_999 =

    let private clmDefaultValueId = 999_999L |> ClmDefaultValueId
    let private description = Some (ModelDescription "For n = 3 - 5")
    let private catRateGenType = ByEnantiomerPairs DistrBased
    let private successNumberType = RandomValueBased

    let private defaultRateParams =
        //===========================================================
        let foodParam = ReactionRateProviderParams.defaultFoodCreationParam (ReactionRate 0.01)
        let wasteParam = ReactionRateProviderParams.defaultWasteRemovalParam (ReactionRate 10.0)
        let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
        //===========================================================
        let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (RateScale 0.001, RateScale 0.001)
        let catSynthRndParam = (synthParam, Some (DistributionThreshold 0.02), RateMultiplier 10_000.0)
        //let catSynthParam = ReactionRateProviderParams.defaultCatSynthRndParam catSynthRndParam catRateGenType
        let catSynthParam = ReactionRateProviderParams.defaultCatSynthSimParam catSynthRndParam (Some (DistributionThreshold 0.3)) catRateGenType
        //===========================================================
        let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (RateScale 0.001, RateScale 0.001)
        let catDestrRndParam = (destrParam, Some (DistributionThreshold 0.02), RateMultiplier 100_000.0)
        //let catDestrParam = ReactionRateProviderParams.defaultCatDestrRndParam catDestrRndParam catRateGenType
        let catDestrParam = ReactionRateProviderParams.defaultCatDestrSimParam catDestrRndParam (Some (DistributionThreshold 0.20)) catRateGenType
        //===========================================================
        let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (RateScale 1.0, RateScale 1.0)
        let catLigParam = ReactionRateProviderParams.defaultCatLigRndParam (ligParam, Some (DistributionThreshold 0.005), RateMultiplier 2_000.0) catRateGenType
        //===========================================================
        // For n = ?
        let sedDirRndParam = (Some (DistributionThreshold 0.002), RateMultiplier 1000.0)

        // For n = 10
        //let sedDirRndParam = (Some 0.000_1, 100.0)

        // For n = 20
        //let sedDirRndParam = (Some 0.000_01, 100.0)
        //let sedDirParam = ReactionRateProviderParams.defaultSedDirRndParam sedDirRndParam
        let sedDirParam = ReactionRateProviderParams.defaultSedDirSimParam sedDirRndParam (Some (DistributionThreshold 0.20))
        //===========================================================
        let sedAllParam = ReactionRateProviderParams.defaultSedAllRndParam (RateScale 0.1)
        //===========================================================
        let racemParam = ReactionRateProviderParams.defaultRacemRndParamImpl (RateScale 0.001)
        let catRacemRndParam = (racemParam, Some (DistributionThreshold 0.02), RateMultiplier 1_000.0)
        //let catRacemParam = ReactionRateProviderParams.defaultCatRacemRndParam catRacemRndParam catRateGenType
        let catRacemParam = ReactionRateProviderParams.defaultCatRacemSimParam catRacemRndParam (Some (DistributionThreshold 0.2)) catRateGenType
        //===========================================================
        let rates =
            [
                foodParam
                wasteParam
                wasteRecyclingParam

                synthParam |> SynthesisRateParam
                catSynthParam

                destrParam |> DestructionRateParam
                catDestrParam

                ligParam |> LigationRateParam
                catLigParam

                sedDirParam

                //sedAllParam

                racemParam |> RacemizationRateParam
                catRacemParam
            ]
        //===========================================================

        {
            rateParams = rates
            successNumberType = successNumberType
        }


    let defaultValue_999_999 : ClmDefaultValue =
        {
            clmDefaultValueId = clmDefaultValueId
            defaultRateParams = defaultRateParams
            description = description
        }
