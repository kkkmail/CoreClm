namespace ClmImpure.ReactionRateModels

open Clm.Substances
open Clm.ReactionTypes
open Clm.ReactionRatesBase
open Clm.ReactionRateParams
open ClmImpure.ReactionRateFunctions
open ClmImpure.ReactionRateModels.ReactionRateModelBase

module SedimentationAllRandomModel =

    type SedimentationAllRandomModel (p : SedimentationAllRandomParam) =
        inherit RateModel<SedimentationAllRandomParam, SedimentationAllReaction>(p)
        let calculateRates rnd _ = getForwardRates (p.forwardScaleOpt(), p.sedimentationAllDistribution.nextDouble rnd |> Some)
        member model.getRates rnd r = getRatesImpl model.dictionaryData getEnantiomer (calculateRates rnd) r

