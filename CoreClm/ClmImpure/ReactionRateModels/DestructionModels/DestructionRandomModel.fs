namespace ClmImpure.ReactionRateModels

open Clm.Substances
open Clm.ReactionTypes
open Clm.ReactionRatesBase
open Clm.ReactionRateParams
open ClmImpure.ReactionRateFunctions
open ClmImpure.ReactionRateModels.ReactionRateModelBase

module DestructionRandomModel =

    type DestructionRandomModel (p : DestructionRandomParam) =
        inherit RateModel<DestructionRandomParam, DestructionReaction>(p)

        let calculateRates rnd _ =
            let d = p.destructionDistribution
            getRates (p.forwardScaleOpt(), d.nextDouble rnd |> Some) (p.backwardScaleOpt(), d.nextDouble rnd |> Some)

        member model.getRates rnd r = getRatesImpl model.dictionaryData getEnantiomer (calculateRates rnd) r
