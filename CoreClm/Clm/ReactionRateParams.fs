namespace Clm

open Softellect.Sys
open Clm.Distributions
open Clm.ReactionTypes
open Clm.ReactionRatesBase
open ClmSys.DistributionData

module ReactionRateParams =

    [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>]
    type FoodCreationParam =
        {
            foodCreationRate : double
        }

        member p.rate() : ReactionRate = ReactionRate p.foodCreationRate
        static member create (rate : ReactionRate) : FoodCreationParam = { foodCreationRate = rate.value }


    [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>]
    type WasteRemovalParam =
        {
            wasteRemovalRate : double
        }

        member p.rate() : ReactionRate = ReactionRate p.wasteRemovalRate
        static member create (rate : ReactionRate) : WasteRemovalParam = { wasteRemovalRate = rate.value }


    [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>]
    type WasteRecyclingParam =
        {
            wasteRecyclingRate : double
        }

        member p.rate() : ReactionRate = ReactionRate p.wasteRecyclingRate
        static member create (rate : ReactionRate) : WasteRecyclingParam = { wasteRecyclingRate = rate.value }


    type SynthesisRandomParam =
        {
            synthesisDistribution : Distribution
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] forwardScale : double option
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] backwardScale : double option
        }

        member p.forwardScaleOpt() : RateScale option = p.forwardScale |> Option.map RateScale
        member p.backwardScaleOpt() : RateScale option = p.backwardScale |> Option.map RateScale

        static member create (distribution : Distribution) (forward : RateScale option) (backward : RateScale option) : SynthesisRandomParam =
            {
                synthesisDistribution = distribution
                forwardScale = forward |> Option.map _.value
                backwardScale = backward |> Option.map _.value
            }


    type SynthesisParam =
        | SynthRndParam of SynthesisRandomParam


    type SugarSynthesisRandomParam =
        {
            sugarSynthesisDistribution : Distribution
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] forwardScale : double option
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] backwardScale : double option
        }

        member p.forwardScaleOpt() : RateScale option = p.forwardScale |> Option.map RateScale
        member p.backwardScaleOpt() : RateScale option = p.backwardScale |> Option.map RateScale

        static member create (distribution : Distribution) (forward : RateScale option) (backward : RateScale option) : SugarSynthesisRandomParam =
            {
                sugarSynthesisDistribution = distribution
                forwardScale = forward |> Option.map _.value
                backwardScale = backward |> Option.map _.value
            }


    type SugarSynthesisParam =
        | SugarSynthRndParam of SugarSynthesisRandomParam


    type CatalyticSynthesisRandomParam =
        {
            synthesisParam : SynthesisParam
            catSynthRndEeParams : CatRatesEeParam
        }


    type CatalyticSynthesisSimilarParam =
        {
            catSynthParam : CatalyticSynthesisRandomParam
            catSynthSimParam : CatRatesSimilarityParam
        }


    type CatalyticSynthesisParam =
        | CatSynthRndParam of CatalyticSynthesisRandomParam
        | CatSynthSimParam of CatalyticSynthesisSimilarParam


    type EnCatalyticSynthesisRandomParam =
        {
            synthesisParam : SynthesisParam
            enCatSynthRndEeParams : EnCatRatesEeParam
        }


    type EnCatalyticSynthesisSimilarParam =
        {
            enCatSynthParam : EnCatalyticSynthesisRandomParam
            enCatSynthSimParam : EnCatRatesSimilarityParam
        }


    type EnCatalyticSynthesisParam =
        | EnCatSynthRndParam of EnCatalyticSynthesisRandomParam
        | EnCatSynthSimParam of EnCatalyticSynthesisSimilarParam


    type AcCatalyticSynthesisRandomParam =
        {
            synthesisParam : SynthesisParam
            acCatSynthRndEeParams : AcCatRatesEeParam
        }


    type AcCatalyticSynthesisSimilarParam =
        {
            acCatSynthParam : AcCatalyticSynthesisRandomParam
            acCatSynthSimParam : AcCatRatesSimilarityParam
        }


    type AcCatalyticSynthesisParam =
        | AcCatSynthRndParam of AcCatalyticSynthesisRandomParam
        | AcCatSynthSimParam of AcCatalyticSynthesisSimilarParam


    type DestructionRandomParam =
        {
            destructionDistribution : Distribution
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] forwardScale : double option
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] backwardScale : double option
        }

        member p.forwardScaleOpt() : RateScale option = p.forwardScale |> Option.map RateScale
        member p.backwardScaleOpt() : RateScale option = p.backwardScale |> Option.map RateScale

        static member create (distribution : Distribution) (forward : RateScale option) (backward : RateScale option) : DestructionRandomParam =
            {
                destructionDistribution = distribution
                forwardScale = forward |> Option.map _.value
                backwardScale = backward |> Option.map _.value
            }


    type DestructionParam =
        | DestrRndParam of DestructionRandomParam


    type CatalyticDestructionRandomParam =
        {
            catDestrRndEeParams : CatRatesEeParam
            destructionParam : DestructionParam
        }


    type CatalyticDestructionSimilarParam =
        {
            catDestrSimParam : CatRatesSimilarityParam
            catDestrParam : CatalyticDestructionRandomParam
        }


    type CatalyticDestructionParam =
        | CatDestrRndParam of CatalyticDestructionRandomParam
        | CatDestrSimParam of CatalyticDestructionSimilarParam


    type EnCatalyticDestructionRandomParam =
        {
            destructionParam : DestructionParam
            enCatDestrRndEeParams : EnCatRatesEeParam
        }


    type EnCatalyticDestructionSimilarParam =
        {
            enCatDestrParam : EnCatalyticDestructionRandomParam
            enCatDestrSimParam : EnCatRatesSimilarityParam
        }


    type EnCatalyticDestructionParam =
        | EnCatDestrRndParam of EnCatalyticDestructionRandomParam
        | EnCatDestrSimParam of EnCatalyticDestructionSimilarParam


    type AcCatalyticDestructionRandomParam =
        {
            destructionParam : DestructionParam
            acCatDestrRndEeParams : AcCatRatesEeParam
        }


    type AcCatalyticDestructionSimilarParam =
        {
            acCatDestrParam : AcCatalyticDestructionRandomParam
            acCatDestrSimParam : AcCatRatesSimilarityParam
        }


    type AcCatalyticDestructionParam =
        | AcCatDestrRndParam of AcCatalyticDestructionRandomParam
        | AcCatDestrSimParam of AcCatalyticDestructionSimilarParam


    type SedDirRatesEeParam =
        {
            sedDirRateMultiplierDistr : RateMultiplierDistribution
            eeDistribution : EeDistribution option
        }

        static member defaultValue =
            {
                sedDirRateMultiplierDistr = NoneRateMult
                eeDistribution = None
            }


    type SedimentationDirectRandomParam =
        {
            sedDirRatesEeParam : SedDirRatesEeParam
            sedDirDistribution : Distribution
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] forwardScale : double option
        }

        member p.forwardScaleOpt() : RateScale option = p.forwardScale |> Option.map RateScale

        static member create (eeParam : SedDirRatesEeParam) (distribution : Distribution) (forward : RateScale option) : SedimentationDirectRandomParam =
            {
                sedDirRatesEeParam = eeParam
                sedDirDistribution = distribution
                forwardScale = forward |> Option.map _.value
            }


    type SedDirRatesInfo =
        {
            sedFormingSubst : SedDirReagent
            sedDirAgent : SedDirAgent
            getBaseRates : SedimentationDirectReaction -> RateData
            eeParams : SedDirRatesEeParam
            rateGenerationType : RateGenerationType
            rnd : RandomValueGetter
        }


    type SedDirSimilarityParam =
        {
            sedDirSimBaseDistribution : Distribution
            getRateMultiplierDistr : RateMultiplierDistributionGetter
            getEeDistr : EeDistributionGetter
        }


    type SedimentationDirectSimilarParam =
        {
            sedDirParam : SedimentationDirectRandomParam
            sedDirSimParam : SedDirSimilarityParam
        }


    type SedimentationDirectParam =
        | SedDirRndParam of SedimentationDirectRandomParam
        | SedDirSimParam of SedimentationDirectSimilarParam


    type SedimentationAllRandomParam =
        {
            sedimentationAllDistribution : Distribution
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] forwardScale : double option
        }

        member p.forwardScaleOpt() : RateScale option = p.forwardScale |> Option.map RateScale

        static member create (distribution : Distribution) (forward : RateScale option) : SedimentationAllRandomParam =
            {
                sedimentationAllDistribution = distribution
                forwardScale = forward |> Option.map _.value
            }


    type SedimentationAllParam =
        | SedAllRndParam of SedimentationAllRandomParam


    type LigationRandomParam =
        {
            ligationDistribution : Distribution
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] forwardScale : double option
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] backwardScale : double option
        }

        member p.forwardScaleOpt() : RateScale option = p.forwardScale |> Option.map RateScale
        member p.backwardScaleOpt() : RateScale option = p.backwardScale |> Option.map RateScale

        static member create (distribution : Distribution) (forward : RateScale option) (backward : RateScale option) : LigationRandomParam =
            {
                ligationDistribution = distribution
                forwardScale = forward |> Option.map _.value
                backwardScale = backward |> Option.map _.value
            }


    type LigationParam =
        | LigRndParam of LigationRandomParam


    type CatalyticLigationRandomParam =
        {
            ligationParam : LigationParam
            catLigRndEeParams : CatRatesEeParam
        }


    type CatalyticLigationSimilarParam =
        {
            catLigSimParam : CatRatesSimilarityParam
            catLigParam : CatalyticLigationRandomParam
        }


    type CatalyticLigationParam =
        | CatLigRndParam of CatalyticLigationRandomParam
        | CatLigSimParam of CatalyticLigationSimilarParam


    type EnCatalyticLigationRandomParam =
        {
            ligationParam : LigationParam
            enCatLigRndEeParams : EnCatRatesEeParam
        }


    type EnCatalyticLigationSimilarParam =
        {
            enCatLigSimParam : EnCatRatesSimilarityParam
            enCatLigParam : EnCatalyticLigationRandomParam
        }


    type EnCatalyticLigationParam =
        | EnCatLigRndParam of EnCatalyticLigationRandomParam
        | EnCatLigSimParam of EnCatalyticLigationSimilarParam


    type AcFwdCatalyticLigationRandomParam =
        {
            ligationParam : LigationParam
            acFwdCatLigRndEeParams : AcCatRatesEeParam
        }


    type AcFwdCatalyticLigationSimilarParam =
        {
            acFwdCatLigSimParam : AcCatRatesSimilarityParam
            acFwdCatLigParam : AcFwdCatalyticLigationRandomParam
        }


    type AcFwdCatalyticLigationParam =
        | AcFwdCatLigRndParam of AcFwdCatalyticLigationRandomParam
        | AcFwdCatLigSimParam of AcFwdCatalyticLigationSimilarParam


    type AcBkwCatalyticLigationRandomParam =
        {
            ligationParam : LigationParam
            acBkwCatLigRndEeParams : AcCatRatesEeParam
        }


    type AcBkwCatalyticLigationSimilarParam =
        {
            acBkwCatLigSimParam : AcCatRatesSimilarityParam
            acBkwCatLigParam : AcBkwCatalyticLigationRandomParam
        }


    type AcBkwCatalyticLigationParam =
        | AcBkwCatLigRndParam of AcBkwCatalyticLigationRandomParam
        | AcBkwCatLigSimParam of AcBkwCatalyticLigationSimilarParam


    type RacemizationRandomParam =
        {
            racemizationDistribution : Distribution
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] forwardScale : double option
        }

        member p.forwardScaleOpt() : RateScale option = p.forwardScale |> Option.map RateScale

        static member create (distribution : Distribution) (forward : RateScale option) : RacemizationRandomParam =
            {
                racemizationDistribution = distribution
                forwardScale = forward |> Option.map _.value
            }


    type RacemizationParam =
        | RacemRndParam of RacemizationRandomParam


    type CatalyticRacemizationRandomParam =
        {
            racemizationParam : RacemizationParam
            catRacemRndEeParams : CatRatesEeParam
        }


    type CatalyticRacemizationSimilarParam =
        {
            catRacemParam : CatalyticRacemizationRandomParam
            catRacemSimParam : CatRatesSimilarityParam
        }


    type CatalyticRacemizationParam =
        | CatRacemRndParam of CatalyticRacemizationRandomParam
        | CatRacemSimParam of CatalyticRacemizationSimilarParam


    type EnCatalyticRacemizationRandomParam =
        {
            racemizationParam : RacemizationParam
            enCatRacemRndEeParams : EnCatRatesEeParam
        }


    type EnCatalyticRacemizationSimilarParam =
        {
            enCatRacemParam : EnCatalyticRacemizationRandomParam
            enCatRacemSimParam : EnCatRatesSimilarityParam
        }


    type EnCatalyticRacemizationParam =
        | EnCatRacemRndParam of EnCatalyticRacemizationRandomParam
        | EnCatRacemSimParam of EnCatalyticRacemizationSimilarParam


    type AcCatalyticRacemizationRandomParam =
        {
            racemizationParam : RacemizationParam
            acCatRacemRndEeParams : AcCatRatesEeParam
        }


    type AcCatalyticRacemizationSimilarParam =
        {
            acCatRacemParam : AcCatalyticRacemizationRandomParam
            acCatRacemSimParam : AcCatRatesSimilarityParam
        }


    type AcCatalyticRacemizationParam =
        | AcCatRacemRndParam of AcCatalyticRacemizationRandomParam
        | AcCatRacemSimParam of AcCatalyticRacemizationSimilarParam


    type ActivationRandomParam =
        {
            activationDistribution : Distribution
            eeDistribution : EeDistribution option
        }


    type ActivationRandomInfo =
        {
            activationParam : ActivationRandomParam
//            rateGenerationType : RateGenerationType
            rnd : RandomValueGetter
        }

    type ActivationParam =
        | ActivationRndParam of ActivationRandomParam
