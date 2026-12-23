namespace ClmImpure.ReactionRateModels

open Clm.Distributions
open Clm.Substances
open Clm.ReactionTypes
open Clm.ReactionRatesBase
open Clm.ReactionRateParams
open ClmImpure.ReactionRateFunctions
open ClmImpure.ReactionRateModels.ReactionRateModelBase

module FoodCreationModel =

    type FoodCreationModel (p : FoodCreationParam) =
        inherit RateModel<FoodCreationParam, FoodCreationReaction>(p)
        let unitValue = DistributionValue 1.0
        let calculateRates _ = getRates (Some (p.rate().toRateScale), Some unitValue) (None, None)
        member model.getRates r = getRatesImpl model.dictionaryData getEnantiomer calculateRates r
