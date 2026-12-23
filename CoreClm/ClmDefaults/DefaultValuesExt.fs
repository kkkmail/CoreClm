namespace ClmDefaults

//open Primitives.GeneralData
open Clm.Distributions
open Clm.ReactionRates
open Clm.ReactionRatesBase
open Clm.ReactionRateParams
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
//open Primitives.GeneralData
open Softellect.Sys.Primitives

module DefaultValuesExt =

    /// Position of a default value in the list it comes from.
    type DefaultValueOffset =
        | DefaultValueOffset of int64

        member this.value = let (DefaultValueOffset v) = this in v

        /// The id of the value at this position: the first id of the list plus the position.
        static member (+) (firstId : ClmDefaultValueId, offset : DefaultValueOffset) : ClmDefaultValueId =
            ClmDefaultValueId (firstId.value + offset.value)


    /// How many ids lie between two neighbours of the outer list, when a set of default values comes from two lists.
    type DefaultValueStride =
        | DefaultValueStride of int64

        member this.value = let (DefaultValueStride v) = this in v
        static member (*) (stride : DefaultValueStride, offset : DefaultValueOffset) : DefaultValueOffset = DefaultValueOffset (stride.value * offset.value)


    /// How many times a threshold is larger than the one it is compared with.
    type ThresholdFactor =
        | ThresholdFactor of double

        member this.value = let (ThresholdFactor v) = this in v

        static member (*) (threshold : DistributionThreshold, factor : ThresholdFactor) : DistributionThreshold =
            DistributionThreshold (threshold.value * factor.value)


    /// A threshold as a table of default values has it. A decimal keeps the digits that are printed.
    type TabulatedThreshold =
        | TabulatedThreshold of decimal

        member this.value = let (TabulatedThreshold v) = this in v
        member this.toDistributionThreshold : DistributionThreshold = DistributionThreshold (double this.value)
        static member zero = TabulatedThreshold 0.0M


    /// A rate multiplier as a table of default values has it. A decimal keeps the digits that are printed.
    type TabulatedMultiplier =
        | TabulatedMultiplier of decimal

        member this.value = let (TabulatedMultiplier v) = this in v
        member this.toRateMultiplier : RateMultiplier = RateMultiplier (double this.value)


    /// The scarcity thresholds of a set that varies catalytic synthesis and catalytic destruction together.
    type CatalystScarcities =
        {
            synthesisScarcity : DistributionThreshold
            destructionScarcity : DistributionThreshold
        }


    type DistributionThreshold
        with

        static member zero : DistributionThreshold = DistributionThreshold 0.0


    type RateScale
        with

        static member zero : RateScale = RateScale 0.0


    type RateMultiplier
        with

        /// The default direct sedimentation has one number as the mean multiplier and as the forward rate.
        member this.toRateScale : RateScale = RateScale this.value


    /// Converts a list of 'A into a list of tuples (i, 'A) where i is a zero based element number
    /// in the original list.
    let withRowNumber (a : list<'Item>) : list<DefaultValueOffset * 'Item> = a |> List.mapi (fun i e -> (DefaultValueOffset (int64 i), e))


    /// !!! If the list contains any duplicates, then this function will fail !!!
    /// This to simplify catching the default cases when all elements must be unique.
    /// Converts a list of unique 'A into a list of tuples (i, 'A)
    /// where i is a zero based element number in the original list.
    let withRowNumberUniqueOrFail (a : list<'Item>) : list<DefaultValueOffset * 'Item> =
        let b =
            a
            |> List.groupBy id
            |> List.filter (fun (_, v) -> v.Length > 1)
            |> List.map snd
            |> List.concat
            |> List.distinct
            |> List.map (fun e -> $"%A{e}")
            |> String.concat "\n\n"

        match b with
        | EmptyString -> withRowNumber a
        | _ ->
            let s = "\n\n=========================================\n\n"
            let m = $"{s}ERROR - Sequence has non-unique elements:\n{b}{s}"
            printfn $"%s{m}"
            failwith m


    let private unitShift = DistributionShift 1.0


    let defaultRateDistribution (threshold : DistributionThreshold option) (mult : RateMultiplier) : Distribution =
        Distribution.createTriangular (DistributionParams.create threshold (Some mult.toDistributionScale) None)


    let defaultRateMultiplierDistr (threshold : DistributionThreshold option) (mult : RateMultiplier) : RateMultiplierDistribution =
        defaultRateDistribution threshold mult |> RateMultDistr

    let defaultEeDistribution = EeDistribution.createBiDelta (Some (DistributionScale 0.95))
    let defaultAcFwdEeDistribution = EeDistribution.createBiDelta (Some (DistributionScale 0.95))


    ///  We take that a default backward reaction with activated catalyst is less susceptible
    /// to asymmetry between L and R.
    let defaultAcBkwEeDistribution = EeDistribution.createTriDelta (ZeroProbability 0.5) (Some (DistributionScale 0.95))

    let defaultEeDistributionGetter = DeltaEeDistributionGetter
    let deltaRateMultDistrGetter = DeltaRateMultDistrGetter


    type ReactionRateProviderParams
        with

        static member defaultFoodCreationParam (forward : ReactionRate) =
            FoodCreationParam.create forward
            |> FoodCreationRateParam

        static member defaultWasteRemovalParam (forward : ReactionRate) =
            WasteRemovalParam.create forward
            |> WasteRemovalRateParam

        static member defaultWasteRecyclingParam (forward : ReactionRate) =
            WasteRecyclingParam.create forward
            |> WasteRecyclingRateParam

        // =======================================================================================

        static member defaultSynthRndParamImpl (forward : RateScale, backward : RateScale) =
            SynthesisRandomParam.create (Distribution.createDelta (DistributionParams.create None None (Some unitShift))) (Some forward) (Some backward)
            |> SynthRndParam

        static member defaultSynthRndParamImpl (forward : RateScale option, backward : RateScale option) =
            SynthesisRandomParam.create (Distribution.createDelta (DistributionParams.create None None (Some unitShift))) forward backward
            |> SynthRndParam

        static member defaultSynthRndParam (forward : RateScale, backward : RateScale) =
            ReactionRateProviderParams.defaultSynthRndParamImpl (forward, backward)
            |> SynthesisRateParam

        static member defaultSynthRndParam (forward : RateScale option, backward : RateScale option) =
            ReactionRateProviderParams.defaultSynthRndParamImpl (forward, backward)
            |> SynthesisRateParam

        // =======================================================================================

        static member defaultSugarSynthRndParamImpl (forward : RateScale option, backward : RateScale option, threshold : DistributionThreshold option) =
            SugarSynthesisRandomParam.create (Distribution.createDelta (DistributionParams.create threshold None (Some unitShift))) forward backward
            |> SugarSynthRndParam

        // =======================================================================================

        static member defaultDestrRndParamImpl (forward : RateScale, backward : RateScale) =
            DestructionRandomParam.create (Distribution.createDelta (DistributionParams.create None None (Some unitShift))) (Some forward) (Some backward)
            |> DestrRndParam

        static member defaultDestrRndParamImpl (forward : RateScale option, backward : RateScale option) =
            DestructionRandomParam.create (Distribution.createDelta (DistributionParams.create None None (Some unitShift))) forward backward
            |> DestrRndParam

        static member defaultDestrRndParam (forward : RateScale, backward : RateScale) =
            ReactionRateProviderParams.defaultDestrRndParamImpl (forward, backward)
            |> DestructionRateParam

        static member defaultDestrRndParam (forward : RateScale option, backward : RateScale option) =
            ReactionRateProviderParams.defaultDestrRndParamImpl (forward, backward)
            |> DestructionRateParam

        // =======================================================================================

        static member defaultCatSynthRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                synthesisParam = m

                catSynthRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        eeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultCatSynthRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultCatSynthRndParamImpl (m, threshold, mult) catRateGenType
            |> CatSynthRndParam
            |> CatalyticSynthesisRateParam

        static member defaultCatSynthSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                catSynthParam = ReactionRateProviderParams.defaultCatSynthRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                catSynthSimParam =
                    {
                        catRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getEeDistr = defaultEeDistributionGetter
                        getRateMultiplierDistr = deltaRateMultDistrGetter
                    }
            }

        static member defaultCatSynthSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultCatSynthSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> CatSynthSimParam
            |> CatalyticSynthesisRateParam

        // =======================================================================================

        static member defaultEnCatSynthRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                synthesisParam = m

                enCatSynthRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        enEeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultEnCatSynthRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultEnCatSynthRndParamImpl (m, threshold, mult) catRateGenType
            |> EnCatSynthRndParam
            |> EnCatalyticSynthesisRateParam

        static member defaultEnCatSynthSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                enCatSynthParam = ReactionRateProviderParams.defaultEnCatSynthRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                enCatSynthSimParam =
                    {
                        enCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultEnCatSynthSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultEnCatSynthSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> EnCatSynthSimParam
            |> EnCatalyticSynthesisRateParam

        // =======================================================================================

        static member defaultAcCatSynthRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                synthesisParam = m

                acCatSynthRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        acFwdEeDistribution = defaultAcFwdEeDistribution |> Some
                    }
                    |> AcForwardRateOnlyParam
            }

        static member defaultAcCatSynthRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultAcCatSynthRndParamImpl (m, threshold, mult) catRateGenType
            |> AcCatSynthRndParam
            |> AcCatalyticSynthesisRateParam

        static member defaultAcCatSynthSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                acCatSynthParam = ReactionRateProviderParams.defaultAcCatSynthRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                acCatSynthSimParam =
                    {
                        acCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultAcCatSynthSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultAcCatSynthSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> AcCatSynthSimParam
            |> AcCatalyticSynthesisRateParam

        // =======================================================================================

        static member defaultCatDestrRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                destructionParam = m

                catDestrRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        eeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultCatDestrRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultCatDestrRndParamImpl (m, threshold, mult) catRateGenType
            |> CatDestrRndParam
            |> CatalyticDestructionRateParam

        static member defaultCatDestrSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                catDestrParam = ReactionRateProviderParams.defaultCatDestrRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                catDestrSimParam =
                    {
                        catRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getEeDistr = defaultEeDistributionGetter
                        getRateMultiplierDistr = deltaRateMultDistrGetter
                    }
            }

        static member defaultCatDestrSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultCatDestrSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> CatDestrSimParam
            |> CatalyticDestructionRateParam


        // =======================================================================================

        static member defaultEnCatDestrRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                destructionParam = m

                enCatDestrRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        enEeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultEnCatDestrRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultEnCatDestrRndParamImpl (m, threshold, mult) catRateGenType
            |> EnCatDestrRndParam
            |> EnCatalyticDestructionRateParam

        static member defaultEnCatDestrSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                enCatDestrParam = ReactionRateProviderParams.defaultEnCatDestrRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                enCatDestrSimParam =
                    {
                        enCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultEnCatDestrSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultEnCatDestrSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> EnCatDestrSimParam
            |> EnCatalyticDestructionRateParam


        // =======================================================================================

        static member defaultAcCatDestrRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                destructionParam = m

                acCatDestrRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        acFwdEeDistribution = defaultAcFwdEeDistribution |> Some
                    }
                    |> AcForwardRateOnlyParam
            }

        static member defaultAcCatDestrRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultAcCatDestrRndParamImpl (m, threshold, mult) catRateGenType
            |> AcCatDestrRndParam
            |> AcCatalyticDestructionRateParam

        static member defaultAcCatDestrSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                acCatDestrParam = ReactionRateProviderParams.defaultAcCatDestrRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                acCatDestrSimParam =
                    {
                        acCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultAcCatDestrSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultAcCatDestrSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> AcCatDestrSimParam
            |> AcCatalyticDestructionRateParam


        // =======================================================================================

        static member defaultLigRndParamImpl (forward : RateScale, backward : RateScale) =
            LigationRandomParam.create (Distribution.createDelta (DistributionParams.create None None (Some unitShift))) (Some forward) (Some backward)
            |> LigRndParam

        static member defaultLigRndParamImpl (forward : RateScale option, backward : RateScale option) =
            LigationRandomParam.create (Distribution.createDelta (DistributionParams.create None None (Some unitShift))) forward backward
            |> LigRndParam

        static member defaultLigRndParam (forward : RateScale, backward : RateScale) =
            ReactionRateProviderParams.defaultLigRndParamImpl (forward, backward)
            |> LigationRateParam

        static member defaultLigRndParam (forward : RateScale option, backward : RateScale option) =
            ReactionRateProviderParams.defaultLigRndParamImpl (forward, backward)
            |> LigationRateParam

        // =======================================================================================

        static member defaultCatLigRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                ligationParam = m

                catLigRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        eeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultCatLigRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultCatLigRndParamImpl (m, threshold, mult) catRateGenType
            |> CatLigRndParam
            |> CatalyticLigationRateParam

        static member defaultCatLigSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) (catRateGenType : CatalyticRateGenerationType) =
            {
                catLigParam = ReactionRateProviderParams.defaultCatLigRndParamImpl (m, threshold, mult) catRateGenType

                catLigSimParam =
                    {
                        catRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getEeDistr = defaultEeDistributionGetter
                        getRateMultiplierDistr = deltaRateMultDistrGetter
                    }
            }

        static member defaultCatLigSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultCatLigSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> CatLigSimParam
            |> CatalyticLigationRateParam

        // =======================================================================================

        static member defaultEnCatLigRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                ligationParam = m

                enCatLigRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        enEeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultEnCatLigRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultEnCatLigRndParamImpl (m, threshold, mult) catRateGenType
            |> EnCatLigRndParam
            |> EnCatalyticLigationRateParam


        static member defaultEnCatLigSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) (catRateGenType : CatalyticRateGenerationType) =
            {
                enCatLigParam = ReactionRateProviderParams.defaultEnCatLigRndParamImpl (m, threshold, mult) catRateGenType

                enCatLigSimParam =
                    {
                        enCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultEnCatLigSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultEnCatLigSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> EnCatLigSimParam
            |> EnCatalyticLigationRateParam

        // =======================================================================================

        static member defaultAcFwdCatLigRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                ligationParam = m

                acFwdCatLigRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        acFwdEeDistribution = defaultAcFwdEeDistribution |> Some
                    }
                    |> AcForwardRateOnlyParam
            }

        static member defaultAcFwdCatLigRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultAcFwdCatLigRndParamImpl (m, threshold, mult) catRateGenType
            |> AcFwdCatLigRndParam
            |> AcFwdCatalyticLigationRateParam


        static member defaultAcFwdCatLigSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) (catRateGenType : CatalyticRateGenerationType) =
            {
                acFwdCatLigParam = ReactionRateProviderParams.defaultAcFwdCatLigRndParamImpl (m, threshold, mult) catRateGenType

                acFwdCatLigSimParam =
                    {
                        acCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultAcFwdCatLigSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultAcFwdCatLigSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> AcFwdCatLigSimParam
            |> AcFwdCatalyticLigationRateParam

        // =======================================================================================

        static member defaultAcBkwCatLigRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                ligationParam = m

                acBkwCatLigRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        acFwdEeDistribution = defaultAcBkwEeDistribution |> Some
                    }
                    |> AcForwardRateOnlyParam
            }

        static member defaultAcBkwCatLigRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultAcBkwCatLigRndParamImpl (m, threshold, mult) catRateGenType
            |> AcBkwCatLigRndParam
            |> AcBkwCatalyticLigationRateParam


        static member defaultAcBkwCatLigSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) (catRateGenType : CatalyticRateGenerationType) =
            {
                acBkwCatLigParam = ReactionRateProviderParams.defaultAcBkwCatLigRndParamImpl (m, threshold, mult) catRateGenType

                acBkwCatLigSimParam =
                    {
                        acCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultAcBkwCatLigSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultAcBkwCatLigSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> AcBkwCatLigSimParam
            |> AcBkwCatalyticLigationRateParam

        // =======================================================================================

        static member defaultSedDirRndParamImpl (threshold : DistributionThreshold option, mult : RateMultiplier) =
            let eeParam : SedDirRatesEeParam =
                {
                    sedDirRateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                    eeDistribution = defaultEeDistribution |> Some
                }

            SedimentationDirectRandomParam.create eeParam (Distribution.createTriangular (DistributionParams.create threshold None None)) (Some mult.toRateScale)

        static member defaultSedDirRndParam (threshold : DistributionThreshold option, mult : RateMultiplier) =
            ReactionRateProviderParams.defaultSedDirRndParamImpl (threshold, mult)
            |> SedDirRndParam
            |> SedimentationDirectRateParam

        static member defaultSedDirSimParamImpl (threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) =
            {
                sedDirParam = ReactionRateProviderParams.defaultSedDirRndParamImpl (threshold, mult)
                sedDirSimParam =
                    {
                        sedDirSimBaseDistribution = Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultSedDirSimParam (threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) =
            ReactionRateProviderParams.defaultSedDirSimParamImpl (threshold, mult) simThreshold
            |> SedDirSimParam
            |> SedimentationDirectRateParam

        // =======================================================================================

        static member defaultSedAllRndParamImpl (mult : RateScale) =
            SedimentationAllRandomParam.create (Distribution.createTriangular (DistributionParams.create None None None)) (Some mult)

        static member defaultSedAllRndParam (mult : RateScale) =
            ReactionRateProviderParams.defaultSedAllRndParamImpl mult
            |> SedAllRndParam
            |> SedimentationAllRateParam

        // =======================================================================================

        static member defaultRacemRndParamImpl (forward : RateScale) =
            RacemizationRandomParam.create (Distribution.createDelta (DistributionParams.create None None (Some unitShift))) (Some forward)
            |> RacemRndParam

        static member defaultRacemRndParam (forward : RateScale) =
            ReactionRateProviderParams.defaultRacemRndParamImpl forward
            |> RacemizationRateParam

        static member defaultCatRacemRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                racemizationParam = m
                catRacemRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        eeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultCatRacemRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultCatRacemRndParamImpl (m, threshold, mult) catRateGenType
            |> CatRacemRndParam
            |> CatalyticRacemizationRateParam

        static member defaultCatRacemSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) (catRateGenType : CatalyticRateGenerationType) =
            {
                catRacemParam = ReactionRateProviderParams.defaultCatRacemRndParamImpl (m, threshold, mult) catRateGenType

                catRacemSimParam =
                    {
                        catRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getEeDistr = defaultEeDistributionGetter
                        getRateMultiplierDistr = deltaRateMultDistrGetter
                    }
            }
            |> CatRacemSimParam
            |> CatalyticRacemizationRateParam

        // =======================================================================================

        static member defaultEnCatRacemRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                racemizationParam = m

                enCatRacemRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        enEeDistribution = defaultEeDistribution |> Some
                    }
            }

        static member defaultEnCatRacemRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultEnCatRacemRndParamImpl (m, threshold, mult) catRateGenType
            |> EnCatRacemRndParam
            |> EnCatalyticRacemizationRateParam

        static member defaultEnCatRacemSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                enCatRacemParam = ReactionRateProviderParams.defaultEnCatRacemRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                enCatRacemSimParam =
                    {
                        enCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultEnCatRacemSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultEnCatRacemSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> EnCatRacemSimParam
            |> EnCatalyticRacemizationRateParam


        // =======================================================================================

        static member defaultAcCatRacemRndParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            {
                racemizationParam = m

                acCatRacemRndEeParams =
                    {
                        rateMultiplierDistr = defaultRateMultiplierDistr threshold mult
                        acFwdEeDistribution = defaultAcFwdEeDistribution |> Some
                    }
                    |> AcForwardRateOnlyParam
            }

        static member defaultAcCatRacemRndParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) catRateGenType =
            ReactionRateProviderParams.defaultAcCatRacemRndParamImpl (m, threshold, mult) catRateGenType
            |> AcCatRacemRndParam
            |> AcCatalyticRacemizationRateParam

        static member defaultAcCatRacemSimParamImpl (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            {
                acCatRacemParam = ReactionRateProviderParams.defaultAcCatRacemRndParamImpl (m, threshold, mult) (catRateGenType : CatalyticRateGenerationType)

                acCatRacemSimParam =
                    {
                        acCatRatesSimGeneration =
                            Distribution.createUniform (DistributionParams.create simThreshold None (Some unitShift))
                            |>
                            match catRateGenType.catRatesSimGenType with
                            | DistrBased -> DistributionBased
                            | FixedVal -> FixedValue

                        getRateMultiplierDistr = deltaRateMultDistrGetter
                        getForwardEeDistr = defaultEeDistributionGetter
                        getBackwardEeDistr = defaultEeDistributionGetter
                    }
            }

        static member defaultAcCatRacemSimParam (m, threshold : DistributionThreshold option, mult : RateMultiplier) (simThreshold : DistributionThreshold option) catRateGenType =
            ReactionRateProviderParams.defaultAcCatRacemSimParamImpl (m, threshold, mult) simThreshold catRateGenType
            |> AcCatRacemSimParam
            |> AcCatalyticRacemizationRateParam

        // =======================================================================================

        static member defaultActivationRndParamImpl (threshold : DistributionThreshold option, mult : RateMultiplier) =
            {
                activationDistribution = defaultRateDistribution threshold mult
                eeDistribution = defaultEeDistribution |> Some
            }

        static member defaultActivationParamImpl (threshold : DistributionThreshold option, mult : RateMultiplier) =
            ReactionRateProviderParams.defaultActivationRndParamImpl (threshold, mult)
            |> ActivationRndParam
            |> ActivationRateParam

        // =======================================================================================
