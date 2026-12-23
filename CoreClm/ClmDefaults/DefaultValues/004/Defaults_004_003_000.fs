namespace ClmDefaults

open Clm.ReactionRateParams
open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open ClmSys.ModelPrimitives
open Clm.ReactionRatesBase

module Defaults_004_003_000 =
    let private sdSim = DistributionThreshold 0.1

    /// Max 19 rows.
    let private nSim =
        [
            0.0000M
            0.0010M
            0.0020M
            0.0030M
            0.0050M
            0.0070M
            0.0100M
            0.0130M
            0.0160M
            0.0200M
        ]
        |> List.map TabulatedThreshold
        |> withRowNumber


    /// Max 49 rows.
    let private mScMult =
        [
            (0.0M,                 0.0M)
            (0.000_000_001M, 100_000.0M)
            (0.000_000_002M, 100_000.0M)
            (0.000_000_005M, 100_000.0M)
            (0.000_000_010M, 100_000.0M)
            (0.000_000_020M, 100_000.0M)
            (0.000_000_050M, 100_000.0M)
            (0.000_000_100M, 100_000.0M)
        ]
        |> List.map (fun (scarcity, multiplier) -> TabulatedThreshold scarcity, TabulatedMultiplier multiplier)
        |> withRowNumber


    let private getDefaultValue ((n : DefaultValueOffset, similarity : TabulatedThreshold), (m : DefaultValueOffset, (scarcity : TabulatedThreshold, multiplier : TabulatedMultiplier))) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 4_003_000_000L + DefaultValueStride 20L * m + n
        printfn $"clmDefaultValueId = {clmDefaultValueId.caseText}, similarity = %A{similarity.value}, scarcity = %A{scarcity.value}, multiplier = %A{multiplier.value}"

        let description = None
        let catRateGenType = ByEnantiomerPairs FixedVal
        let successNumberType = ThresholdBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
            //===========================================================
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), Some (RateScale 0.000_001))
            let enCatSynthRndParam = (synthParam, Some (DistributionThreshold 0.000_100), RateMultiplier 100_000.0)

            let enCatSynthParam =
                ReactionRateProviderParams.defaultEnCatSynthSimParam enCatSynthRndParam (Some sdSim) catRateGenType
            //===========================================================
            let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (Some (RateScale 0.001), None)

            let catDestrRndParam = (destrParam, Some (DistributionThreshold 0.000_100), RateMultiplier 100_000.0)

            let catDestrParam =
                ReactionRateProviderParams.defaultCatDestrSimParam catDestrRndParam (Some sdSim) catRateGenType
            //===========================================================
            let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (RateScale 0.001, RateScale 0.005)

            let enCatLigParam =
                ReactionRateProviderParams.defaultEnCatLigSimParam (ligParam, Some scarcity.toDistributionThreshold, multiplier.toRateMultiplier) (Some similarity.toDistributionThreshold) catRateGenType
            //===========================================================
            let sugParam = ReactionRateProviderParams.defaultSugarSynthRndParamImpl (Some (RateScale 1_000.0), Some (RateScale 0.001), Some (DistributionThreshold 0.005))
            //===========================================================
            let rates =
                [
                    wasteRecyclingParam

                    synthParam |> SynthesisRateParam
                    enCatSynthParam

                    destrParam |> DestructionRateParam
                    catDestrParam

                    ligParam |> LigationRateParam
                    if (scarcity > TabulatedThreshold.zero) then enCatLigParam

                    sugParam |> SugarSynthesisRateParam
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

    let defaultValues_004_003_000 : list<ClmDefaultValue> =
        printfn "\n"

        (List.allPairs nSim mScMult)
        |> List.filter (fun ((_, similarity), (_, (scarcity, _))) -> (scarcity = TabulatedThreshold.zero && similarity = TabulatedThreshold.zero) || scarcity > TabulatedThreshold.zero)
        |> List.map getDefaultValue
        |> updateDescription (ModelDescription "Cat lig with similarity + all sugars playground.")
