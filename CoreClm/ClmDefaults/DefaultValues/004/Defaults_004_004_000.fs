namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open ClmSys.ModelPrimitives
open Clm.ReactionRatesBase

module Defaults_004_004_000 =
    type DefaultDataParam =
        {
            enCatSynthSimilarity : DistributionThreshold
            enCatSynthScarcity : DistributionThreshold
            enCatSynthMultiplier : RateMultiplier

            enCatDestrSimilarity : DistributionThreshold
            enCatDestrScarcity : DistributionThreshold
            enCatDestrMultiplier : RateMultiplier

            ligForward : RateScale
            ligBackward : RateScale

            enCatLigSimilarity : DistributionThreshold
            enCatLigScarcity : DistributionThreshold
            enCatLigMultiplier : RateMultiplier

            sugarForward : RateScale
            sugarBackward : RateScale
            sugarScarcity : DistributionThreshold
        }

        /// The fields as an F# record of plain numbers prints them.
        member private p.fieldTexts : list<string> =
            [
                $"enCatSynthSimilarity = %A{p.enCatSynthSimilarity.value}"
                $"enCatSynthScarcity = %A{p.enCatSynthScarcity.value}"
                $"enCatSynthMultiplier = %A{p.enCatSynthMultiplier.value}"
                $"enCatDestrSimilarity = %A{p.enCatDestrSimilarity.value}"
                $"enCatDestrScarcity = %A{p.enCatDestrScarcity.value}"
                $"enCatDestrMultiplier = %A{p.enCatDestrMultiplier.value}"
                $"ligForward = %A{p.ligForward.value}"
                $"ligBackward = %A{p.ligBackward.value}"
                $"enCatLigSimilarity = %A{p.enCatLigSimilarity.value}"
                $"enCatLigScarcity = %A{p.enCatLigScarcity.value}"
                $"enCatLigMultiplier = %A{p.enCatLigMultiplier.value}"
                $"sugarForward = %A{p.sugarForward.value}"
                $"sugarBackward = %A{p.sugarBackward.value}"
                $"sugarScarcity = %A{p.sugarScarcity.value}"
            ]

        member p.describe : string =
            let fields = p.fieldTexts |> String.concat "\n  "
            $"{{ {fields} }}"

        static member defaultValue =
            {
                enCatSynthScarcity = DistributionThreshold 0.000_100
                enCatSynthMultiplier = RateMultiplier 100_000.0
                enCatSynthSimilarity = DistributionThreshold 0.1

                enCatDestrScarcity = DistributionThreshold 0.000_100
                enCatDestrMultiplier = RateMultiplier 100_000.0
                enCatDestrSimilarity = DistributionThreshold 0.1

                ligForward = RateScale 0.001
                ligBackward = RateScale 0.010

                enCatLigScarcity = DistributionThreshold 0.000_000_001
                enCatLigMultiplier = RateMultiplier 100_000.0
                enCatLigSimilarity = DistributionThreshold 0.001_0

                sugarForward = RateScale 100.0
                sugarBackward = RateScale 0.001
                sugarScarcity = DistributionThreshold 0.001
            }


    let private data =
            [
                DefaultDataParam.defaultValue
                { DefaultDataParam.defaultValue with sugarForward = RateScale 10.0 }
                { DefaultDataParam.defaultValue with enCatLigScarcity = DistributionThreshold 0.000_000_002 }
                { DefaultDataParam.defaultValue with sugarForward = RateScale 10.0; enCatLigScarcity = DistributionThreshold 0.000_000_002 }

                { DefaultDataParam.defaultValue with sugarScarcity = DistributionThreshold 0.002 }
                { DefaultDataParam.defaultValue with sugarScarcity = DistributionThreshold 0.000_5 }
                { DefaultDataParam.defaultValue with sugarScarcity = DistributionThreshold 0.002; sugarForward = RateScale 500.0 }
                { DefaultDataParam.defaultValue with sugarScarcity = DistributionThreshold 0.000_5; sugarForward = RateScale 500.0 }
                { DefaultDataParam.defaultValue with sugarScarcity = DistributionThreshold 0.002; enCatLigSimilarity = DistributionThreshold 0.002_0 }
                { DefaultDataParam.defaultValue with sugarScarcity = DistributionThreshold 0.000_5; enCatLigSimilarity = DistributionThreshold 0.002_0 }
            ]
            |> withRowNumber


    let private getDefaultValue (n : DefaultValueOffset, e : DefaultDataParam) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 4_004_000_000L + n
        printfn $"clmDefaultValueId = {clmDefaultValueId.caseText}, e = {e.describe}"

        let description = None
        let catRateGenType = ByEnantiomerPairs FixedVal
        let successNumberType = ThresholdBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
            //===========================================================
//            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some 0.001, Some 0.000_000_001)
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), None)

            let enCatSynthRndParam = (synthParam, Some e.enCatSynthScarcity, e.enCatSynthMultiplier)

            let enCatSynthParam =
                ReactionRateProviderParams.defaultEnCatSynthSimParam enCatSynthRndParam (Some e.enCatSynthSimilarity) catRateGenType
            //===========================================================
            let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (Some (RateScale 0.001), None)

            let enCatDestrRndParam = (destrParam, Some e.enCatDestrScarcity, e.enCatDestrMultiplier)

            let enCatDestrParam =
                ReactionRateProviderParams.defaultEnCatDestrSimParam enCatDestrRndParam (Some e.enCatDestrSimilarity) catRateGenType
            //===========================================================
            let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (e.ligForward, e.ligBackward)

            let enCatLigParam =
                ReactionRateProviderParams.defaultEnCatLigSimParam (ligParam, Some e.enCatLigScarcity, e.enCatLigMultiplier) (Some e.enCatLigSimilarity) catRateGenType
            //===========================================================
            let sugParam = ReactionRateProviderParams.defaultSugarSynthRndParamImpl (Some e.sugarForward, Some e.sugarBackward, Some e.sugarScarcity)
            //===========================================================
            let rates =
                [
                    wasteRecyclingParam

                    synthParam |> SynthesisRateParam
                    enCatSynthParam

                    destrParam |> DestructionRateParam
                    enCatDestrParam

                    ligParam |> LigationRateParam
                    if (e.enCatLigScarcity > DistributionThreshold.zero) then enCatLigParam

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

    let defaultValues_004_004_000 : list<ClmDefaultValue> =
        printfn "\n"

        data
        |> List.map getDefaultValue
        |> updateDescription (ModelDescription "Cat lig with similarity + all sugars playground.")
