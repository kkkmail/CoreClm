namespace ClmImpure.ReactionRateModels

open Clm.Distributions
open Clm.Substances
open Clm.ReactionTypes
open Clm.ReactionRatesBase
open Clm.ReactionRateParams
open ClmImpure.ReactionRateFunctions
open ClmImpure.ReactionRateModels.ReactionRateModelBase

module WasteRecyclingModel =

    type WasteRecyclingModel (p : WasteRecyclingParam) =
        inherit RateModel<WasteRecyclingParam, WasteRecyclingReaction>(p)
        let unitValue = DistributionValue 1.0
        let calculateRates _ = getRates (Some (p.rate().toRateScale), Some unitValue) (None, None)
        member model.getRates r = getRatesImpl model.dictionaryData getEnantiomer calculateRates r
