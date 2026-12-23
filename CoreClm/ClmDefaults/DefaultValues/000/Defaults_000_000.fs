namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open Clm.ReactionRatesBase

module Defaults_000_000 =

    let private clmDefaultValueId = 000_000L |> ClmDefaultValueId
    let private description = None
    let private catRateGenType = ByEnantiomerPairs DistrBased
    let private successNumberType = RandomValueBased

    let private defaultRateParams =
        //===========================================================
        let foodParam = ReactionRateProviderParams.defaultFoodCreationParam (ReactionRate 0.01)
        let wasteParam = ReactionRateProviderParams.defaultWasteRemovalParam (ReactionRate 10.0)
        let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
        //===========================================================
        let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (RateScale 0.001, RateScale 0.001)
        let catSynthRndParam = (synthParam, Some (DistributionThreshold 0.002), RateMultiplier 10_000.0)
        //let catSynthParam = ReactionRateProviderParams.defaultCatSynthRndParam catSynthRndParam catRateGenType
        let catSynthParam = ReactionRateProviderParams.defaultCatSynthSimParam catSynthRndParam (Some (DistributionThreshold 0.3)) catRateGenType
        //===========================================================
        let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (RateScale 0.001, RateScale 0.001)
        let catDestrRndParam = (destrParam, Some (DistributionThreshold 0.000_010), RateMultiplier 100_000.0)
        //let catDestrParam = ReactionRateProviderParams.defaultCatDestrRndParam catDestrRndParam catRateGenType
        let catDestrParam = ReactionRateProviderParams.defaultCatDestrSimParam catDestrRndParam (Some (DistributionThreshold 0.20)) catRateGenType
        //===========================================================
        let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (RateScale 1.0, RateScale 1.0)
        let catLigParam = ReactionRateProviderParams.defaultCatLigRndParam (ligParam, Some (DistributionThreshold 0.000_05), RateMultiplier 2_000.0) catRateGenType
        //===========================================================
        let sedDirParam = ReactionRateProviderParams.defaultSedDirRndParam (Some (DistributionThreshold 0.00001), RateMultiplier 10_000.0)
        let sedAllParam = ReactionRateProviderParams.defaultSedAllRndParam (RateScale 0.1)
        //===========================================================
        let racemParam = ReactionRateProviderParams.defaultRacemRndParamImpl (RateScale 0.001)
        let catRacemRndParam = (racemParam, Some (DistributionThreshold 0.000_5), RateMultiplier 1_000.0)
        //let catRacemParam = ReactionRateProviderParams.defaultCatRacemRndParam catRacemRndParam catRateGenType
        let catRacemParam = ReactionRateProviderParams.defaultCatRacemSimParam catRacemRndParam (Some (DistributionThreshold 0.2)) catRateGenType
        //===========================================================
        let rates =
            [
                //foodParam
                //wasteParam
                wasteRecyclingParam

                synthParam |> SynthesisRateParam
                //catSynthParam

                destrParam |> DestructionRateParam
                catDestrParam

                ligParam |> LigationRateParam
                //catLigParam

                //sedDirParam
                //sedAllParam

                //racemParam |> RacemizationRateParam
                //catRacemParam
            ]
        //===========================================================

        {
            rateParams = rates
            successNumberType = successNumberType
        }


    let defaultValue_000_000 : ClmDefaultValue =
        {
            clmDefaultValueId = clmDefaultValueId
            defaultRateParams = defaultRateParams
            description = description
        }
