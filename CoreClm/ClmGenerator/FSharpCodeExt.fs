namespace Clm.Generator

open Softellect.Sys.Primitives
open Clm.Substances
open Clm.Distributions
open Clm.ReactionRatesBase
open Clm.ReactionRates
open Clm.ReactionRateParams
open Clm.ModelParams
open Clm.ReactionTypes
open ClmSys.DistributionData
//open Primitives.GeneralData
open ClmSys.ContGenPrimitives
open ClmSys.ModelData
open ClmSys.ModelPrimitives


module FSharpCodeExt =

    /// One level of indentation in the generated code.
    [<Literal>]
    let CodeShift = "    "

    [<Literal>]
    let CodeShiftTwice = CodeShift + CodeShift


    /// A piece of generated F# source, of one line or many.
    type FSharpCode =
        | FSharpCode of string

        member this.value = let (FSharpCode v) = this in v


    let toArray (arr: 'T [,]) = arr |> Seq.cast<'T> |> Seq.toArray

    type System.Int32
        with
        member this.toFSharpCode = this.ToString()


    type System.Int64
        with
        member this.toFSharpCode = this.ToString() + "L"


    type System.Guid
        with
        member this.toFSharpCode = "\"" + this.ToString() + "\""


    type System.String
        with
        member this.toFSharpCode = "\"" + this + "\""


    type System.Decimal
        with
        member this.toFSharpCode = this.ToString() + "m"


    let fold f state (arr: 'a [,]) =
        Seq.cast<'a> arr
        |> Seq.fold f state


    type System.Double
        with

        /// A whole number gets a ".0", or the generated code would hold an int.
        member this.toFSharpCode =
            let s = this.ToString()

            match s.Contains(".") with
            | true -> s
            | false ->
                match s.ToUpper().Contains("E+") || s.ToUpper().Contains("E-") with
                | true -> s
                | false -> s + ".0"


    type Option<'T>
        with

        /// For a value whose code is an expression.
        member this.toFSharpCode (toCode : 'T -> string) =
            match this with
            | Some v -> (toCode v) + " |> Some"
            | None -> "None"

        /// For a value whose code is a single literal.
        member this.toLiteralFSharpCode (toCode : 'T -> string) =
            match this with
            | Some v -> "Some " + (toCode v)
            | None -> "None"


    type Substance
        with
            member this.toFSharpCode shift = shift + (this.ToString())


    type DistributionParams

        with

        member this.toFSharpCode =
            "{ " +
            "    threshold = " + (this.threshold.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + "; " +
            "    scale = " + (this.scale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + "; " +
            "    shift = " + (this.shift.toLiteralFSharpCode (fun e -> e.toFSharpCode)) +
            "}"


    type DistributionParamsWithType
        with

        member this.toFSharpCode =
            "{ " +
            "    distributionType = " + this.distributionType.ToString() + "; " +
            "    distributionParams = " + this.distributionParams.toFSharpCode +
            "}"


    type Distribution
        with

        member this.toFSharpCode = this.value.toFSharpCode + " |> " + "Distribution"


    type EeDistribution
        with

        member distr.toFSharpCode =
            let (EeDistribution d) = distr
            d.toFSharpCode + " |> " + "EeDistribution"



    type EeDistributionGetter
        with
        member distr.toFSharpCode =
            match distr with
            | NoneEeGetter -> "NoneEeGetter"
            | DeltaEeDistributionGetter -> "DeltaEeDistributionGetter"
            | CenteredEeDistributionGetter -> "CenteredEeDistributionGetter"


    type RateMultiplierDistribution
        with

        member distr.toFSharpCode =
            match distr with
            | RateMultDistr d -> d.toFSharpCode + " |> " + "RateMultDistr"
            | NoneRateMult -> "NoneRateMult"


    type RateMultiplierDistributionGetter
        with
        member distr.toFSharpCode =
            match distr with
            | NoneRateMultDistrGetter -> "NoneRateMultDistrGetter"
            | DeltaRateMultDistrGetter -> "DeltaRateMultDistrGetter"
            | TriangularRateMultDistrGetter -> "TriangularRateMultDistrGetter"
            | SymmetricTriangularRateMultDistrGetter -> "SymmetricTriangularRateMultDistrGetter"


    type CatRatesEeParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    rateMultiplierDistr = " + (p.rateMultiplierDistr.toFSharpCode) + Nl +
            shift + "    eeDistribution = " + (p.eeDistribution.toFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type EnCatRatesEeParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    rateMultiplierDistr = " + (p.rateMultiplierDistr.toFSharpCode) + Nl +
            shift + "    enEeDistribution = " + (p.enEeDistribution.toFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type AcCatRatesNoneEeParam
        with
        member p.toFSharpCode (shift : string) =
            shift + $"{nameof(AcCatRatesNoneEeParam)}" + Nl


    type AcCatRatesFwdEeParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    rateMultiplierDistr = " + (p.rateMultiplierDistr.toFSharpCode) + Nl +
            shift + "    acFwdEeDistribution = " + (p.acFwdEeDistribution.toFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


//    type AcCatRatesBkwEeParam
//        with
//        member p.toFSharpCode (shift : string) =
//            shift + "{" + Nl +
//            shift + "    rateMultiplierDistr = " + (p.rateMultiplierDistr.toFSharpCode) + Nl +
//            shift + "    acBkwEeDistribution = " + (p.acBkwEeDistribution.toFSharpCode (fun e -> e.toFSharpCode)) + Nl +
//            shift + "}" + Nl


    type AcCatRatesEeParam
        with
        member p.toFSharpCode (shift : string) =
            match p with
            | AcNoneParam p -> (p.toFSharpCode shift) + (shift + $"|> {nameof(AcNoneParam)}" + Nl)
            | AcForwardRateOnlyParam p -> (p.toFSharpCode shift) + (shift + $"|> {nameof(AcForwardRateOnlyParam)}" + Nl)
//            | AcBackwardRateOnlyParam p -> (p.toFSharpCode shift) + (shift + $"|> {nameof(AcBackwardRateOnlyParam)}" + Nl)


    type FoodCreationParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    foodCreationRate = " + p.foodCreationRate.toFSharpCode + Nl +
            shift + "}" + Nl


    type WasteRemovalParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    wasteRemovalRate = " + p.wasteRemovalRate.toFSharpCode + Nl +
            shift + "}" + Nl


    type WasteRecyclingParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    wasteRecyclingRate = " + p.wasteRecyclingRate.toFSharpCode + Nl +
            shift + "}" + Nl


    type SynthesisRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    synthesisDistribution = " + p.synthesisDistribution.toFSharpCode + Nl +
            shift + "    forwardScale = " + (p.forwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "    backwardScale = " + (p.backwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type SynthesisParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | SynthRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "SynthRndParam" + Nl)


    type SugarSynthesisRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    sugarSynthesisDistribution = " + p.sugarSynthesisDistribution.toFSharpCode + Nl +
            shift + "    forwardScale = " + (p.forwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "    backwardScale = " + (p.backwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type SugarSynthesisParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | SugarSynthRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "SugarSynthRndParam" + Nl)


    type CatRatesSimGeneration
        with

        member p.toFSharpCode =
            match p with
            | DistributionBased d -> d.toFSharpCode + " |> DistributionBased"
            | FixedValue d -> d.toFSharpCode + " |> FixedValue"


    type CatRatesSimilarityParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    catRatesSimGeneration = " + p.catRatesSimGeneration.toFSharpCode + Nl +
            shift + "    getRateMultiplierDistr = " + p.getRateMultiplierDistr.toFSharpCode + Nl +
            shift + "    getEeDistr = " + p.getEeDistr.toFSharpCode + Nl +
            shift + "}" + Nl


    type CatalyticSynthesisRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    synthesisParam = " + Nl + (p.synthesisParam.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "    catSynthRndEeParams = " + Nl + (p.catSynthRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type CatalyticSynthesisSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            Nl +
            shift + "{" + Nl +
            shift + "    catSynthParam = " + Nl + (p.catSynthParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    catSynthSimParam = " + Nl + (p.catSynthSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type CatalyticSynthesisParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | CatSynthRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatSynthRndParam" + Nl)
            | CatSynthSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatSynthSimParam" + Nl)


    type EnCatRatesSimilarityParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    enCatRatesSimGeneration = " + p.enCatRatesSimGeneration.toFSharpCode + Nl +
            shift + "    getRateMultiplierDistr = " + p.getRateMultiplierDistr.toFSharpCode + Nl +
            shift + "    getForwardEeDistr = " + p.getForwardEeDistr.toFSharpCode + Nl +
            shift + "    getBackwardEeDistr = " + p.getBackwardEeDistr.toFSharpCode + Nl +
            shift + "}" + Nl


    type AcCatRatesSimilarityParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    acCatRatesSimGeneration = " + p.acCatRatesSimGeneration.toFSharpCode + Nl +
            shift + "    getRateMultiplierDistr = " + p.getRateMultiplierDistr.toFSharpCode + Nl +
            shift + "    getForwardEeDistr = " + p.getForwardEeDistr.toFSharpCode + Nl +
            shift + "    getBackwardEeDistr = " + p.getBackwardEeDistr.toFSharpCode + Nl +
            shift + "}" + Nl


    type EnCatalyticSynthesisRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    synthesisParam = " + Nl + (p.synthesisParam.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "    enCatSynthRndEeParams = " + Nl + (p.enCatSynthRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type EnCatalyticSynthesisSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            Nl +
            shift + "{" + Nl +
            shift + "    enCatSynthParam = " + Nl + (p.enCatSynthParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    enCatSynthSimParam = " + Nl + (p.enCatSynthSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type AcCatalyticSynthesisRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    synthesisParam = " + Nl + (p.synthesisParam.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "    acCatSynthRndEeParams = " + Nl + (p.acCatSynthRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type AcCatalyticSynthesisSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            Nl +
            shift + "{" + Nl +
            shift + "    acCatSynthParam = " + Nl + (p.acCatSynthParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acCatSynthSimParam = " + Nl + (p.acCatSynthSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type EnCatalyticSynthesisParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | EnCatSynthRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(EnCatSynthRndParam) + Nl)
            | EnCatSynthSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(EnCatSynthSimParam) + Nl)


    type AcCatalyticSynthesisParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | AcCatSynthRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(AcCatSynthRndParam) + Nl)
            | AcCatSynthSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(AcCatSynthSimParam) + Nl)


    type DestructionRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    destructionDistribution = " + p.destructionDistribution.toFSharpCode + Nl +
            shift + "    forwardScale = " + (p.forwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "    backwardScale = " + (p.backwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type DestructionParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | DestrRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "DestrRndParam" + Nl)


    type CatalyticDestructionRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    destructionParam = " + Nl + (p.destructionParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    catDestrRndEeParams = " + Nl + (p.catDestrRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type CatalyticDestructionSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    catDestrParam = " + Nl + (p.catDestrParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    catDestrSimParam = " + Nl + (p.catDestrSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type CatalyticDestructionParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | CatDestrRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatDestrRndParam" + Nl)
            | CatDestrSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatDestrSimParam" + Nl)


    type EnCatalyticDestructionRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    destructionParam = " + Nl + (p.destructionParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    enCatDestrRndEeParams = " + Nl + (p.enCatDestrRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type EnCatalyticDestructionSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    enCatDestrParam = " + Nl + (p.enCatDestrParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    enCatDestrSimParam = " + Nl + (p.enCatDestrSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type AcCatalyticDestructionRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    destructionParam = " + Nl + (p.destructionParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acCatDestrRndEeParams = " + Nl + (p.acCatDestrRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type AcCatalyticDestructionSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    acCatDestrParam = " + Nl + (p.acCatDestrParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acCatDestrSimParam = " + Nl + (p.acCatDestrSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type EnCatalyticDestructionParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | EnCatDestrRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(EnCatDestrRndParam) + Nl)
            | EnCatDestrSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(EnCatDestrSimParam) + Nl)


    type AcCatalyticDestructionParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | AcCatDestrRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(AcCatDestrRndParam) + Nl)
            | AcCatDestrSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + nameof(AcCatDestrSimParam) + Nl)


    type SedDirRatesEeParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    sedDirRateMultiplierDistr = " + p.sedDirRateMultiplierDistr.toFSharpCode + Nl +
            shift + "    eeDistribution = " + (p.eeDistribution.toFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl



    type SedimentationDirectRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    sedDirDistribution = " + p.sedDirDistribution.toFSharpCode + Nl +
            shift + "    forwardScale = " + (p.forwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "    sedDirRatesEeParam =" + Nl + (p.sedDirRatesEeParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type SedDirSimilarityParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    sedDirSimBaseDistribution = " + p.sedDirSimBaseDistribution.toFSharpCode + Nl +
            shift + "    getRateMultiplierDistr = " + p.getRateMultiplierDistr.toFSharpCode + Nl +
            shift + "    getEeDistr = " + p.getEeDistr.toFSharpCode + Nl +
            shift + "}" + Nl


    type SedimentationDirectSimilarParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    sedDirParam =" + Nl + (p.sedDirParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    sedDirSimParam =" + Nl + (p.sedDirSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type SedimentationDirectParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | SedDirRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "SedDirRndParam" + Nl)
            | SedDirSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "SedDirSimParam" + Nl)


    type SedimentationAllRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    sedimentationAllDistribution = " + p.sedimentationAllDistribution.toFSharpCode + Nl +
            shift + "    forwardScale = " + (p.forwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type SedimentationAllParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | SedAllRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "SedAllRndParam" + Nl)


    type LigationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    ligationDistribution = " + p.ligationDistribution.toFSharpCode + Nl +
            shift + "    forwardScale = " + (p.forwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "    backwardScale = " + (p.backwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type LigationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | LigRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "LigRndParam" + Nl)


    type CatalyticLigationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    ligationParam = " + Nl + (p.ligationParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    catLigRndEeParams = " + Nl + (p.catLigRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type CatalyticLigationSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    catLigParam = " + Nl + (p.catLigParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    catLigSimParam = " + Nl + (p.catLigSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type CatalyticLigationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | CatLigRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatLigRndParam" + Nl)
            | CatLigSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatLigSimParam" + Nl)


    type EnCatalyticLigationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    ligationParam = " + Nl + (p.ligationParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    enCatLigRndEeParams = " + Nl + (p.enCatLigRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type EnCatalyticLigationSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    enCatLigParam = " + Nl + (p.enCatLigParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    enCatLigSimParam = " + Nl + (p.enCatLigSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type EnCatalyticLigationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | EnCatLigRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "EnCatLigRndParam" + Nl)
            | EnCatLigSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "EnCatLigSimParam" + Nl)


    type AcFwdCatalyticLigationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    ligationParam = " + Nl + (p.ligationParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acFwdCatLigRndEeParams = " + Nl + (p.acFwdCatLigRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type AcFwdCatalyticLigationSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    acFwdCatLigParam = " + Nl + (p.acFwdCatLigParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acFwdCatLigSimParam = " + Nl + (p.acFwdCatLigSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type AcFwdCatalyticLigationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | AcFwdCatLigRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "AcFwdCatLigRndParam" + Nl)
            | AcFwdCatLigSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "AcFwdCatLigSimParam" + Nl)


    type AcBkwCatalyticLigationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    ligationParam = " + Nl + (p.ligationParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acBkwCatLigRndEeParams = " + Nl + (p.acBkwCatLigRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type AcBkwCatalyticLigationSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    acBkwCatLigParam = " + Nl + (p.acBkwCatLigParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acBkwCatLigSimParam = " + Nl + (p.acBkwCatLigSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type AcBkwCatalyticLigationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | AcBkwCatLigRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "AcBkwCatLigRndParam" + Nl)
            | AcBkwCatLigSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "AcBkwCatLigSimParam" + Nl)


    type RacemizationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    racemizationDistribution = " + p.racemizationDistribution.toFSharpCode + Nl +
            shift + "    forwardScale = " + (p.forwardScale.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type RacemizationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | RacemRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "RacemRndParam" + Nl)


    type CatalyticRacemizationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    racemizationParam = " + Nl + (p.racemizationParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    catRacemRndEeParams = " + Nl + (p.catRacemRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type CatalyticRacemizationSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    catRacemParam = " + Nl + (p.catRacemParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    catRacemSimParam = " + Nl + (p.catRacemSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type CatalyticRacemizationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | CatRacemRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatRacemRndParam" + Nl)
            | CatRacemSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "CatRacemSimParam" + Nl)


    type EnCatalyticRacemizationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    racemizationParam = " + Nl + (p.racemizationParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    enCatRacemRndEeParams = " + Nl + (p.enCatRacemRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type EnCatalyticRacemizationSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    enCatRacemParam = " + Nl + (p.enCatRacemParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    enCatRacemSimParam = " + Nl + (p.enCatRacemSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type EnCatalyticRacemizationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | EnCatRacemRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "EnCatRacemRndParam" + Nl)
            | EnCatRacemSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "EnCatRacemSimParam" + Nl)


    type AcCatalyticRacemizationRandomParam
        with

        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    racemizationParam = " + Nl + (p.racemizationParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acCatRacemRndEeParams = " + Nl + (p.acCatRacemRndEeParams.toFSharpCode (shift + CodeShiftTwice)) +
            shift + "}" + Nl


    type AcCatalyticRacemizationSimilarParam
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    acCatRacemParam = " + Nl + (p.acCatRacemParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    acCatRacemSimParam = " + Nl + (p.acCatRacemSimParam.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type AcCatalyticRacemizationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | AcCatRacemRndParam q -> (q.toFSharpCode shift) + (shift + "|> " + "AcCatRacemRndParam" + Nl)
            | AcCatRacemSimParam q -> (q.toFSharpCode shift) + (shift + "|> " + "AcCatRacemSimParam" + Nl)


    type ActivationParam
        with

        member p.toFSharpCode (shift : string) =
            match p with
            | ActivationRndParam q ->
                shift + "{" + Nl +
                shift + "    activationDistribution = " + q.activationDistribution.toFSharpCode + Nl +
                shift + "    eeDistribution = " + (q.eeDistribution.toFSharpCode (fun e -> e.toFSharpCode)) + Nl +
                shift + "}" + Nl +
                shift + "|> ActivationRndParam" + Nl


    type ReactionRateModelParam
        with

        member rm.toFSharpCode (shift : string) =
            match rm with
            | FoodCreationRateParam m -> (m.toFSharpCode shift) + shift + "|> FoodCreationRateParam" + Nl
            | WasteRemovalRateParam m -> (m.toFSharpCode shift) + shift + "|> WasteRemovalRateParam" + Nl
            | WasteRecyclingRateParam m -> (m.toFSharpCode shift) + shift + "|> WasteRecyclingRateParam" + Nl
            | SynthesisRateParam m -> (m.toFSharpCode shift) + shift + "|> SynthesisRateParam" + Nl
            | SugarSynthesisRateParam m -> (m.toFSharpCode shift) + shift + "|> SugarSynthesisRateParam" + Nl
            | DestructionRateParam m -> (m.toFSharpCode shift) + shift + "|> DestructionRateParam" + Nl
            | CatalyticDestructionRateParam m -> (m.toFSharpCode shift) + shift + "|> CatalyticDestructionRateParam" + Nl
            | EnCatalyticDestructionRateParam m -> (m.toFSharpCode shift) + shift + "|> EnCatalyticDestructionRateParam" + Nl
            | AcCatalyticDestructionRateParam m -> (m.toFSharpCode shift) + shift + "|> AcCatalyticDestructionRateParam" + Nl
            | CatalyticSynthesisRateParam m -> (m.toFSharpCode shift) + shift + "|> CatalyticSynthesisRateParam" + Nl
            | EnCatalyticSynthesisRateParam m -> (m.toFSharpCode shift) + shift + "|> EnCatalyticSynthesisRateParam" + Nl
            | AcCatalyticSynthesisRateParam m -> (m.toFSharpCode shift) + shift + "|> AcCatalyticSynthesisRateParam" + Nl
            | LigationRateParam m -> (m.toFSharpCode shift) + shift + "|> LigationRateParam" + Nl
            | CatalyticLigationRateParam m -> (m.toFSharpCode shift) + shift + "|> CatalyticLigationRateParam" + Nl
            | EnCatalyticLigationRateParam m -> (m.toFSharpCode shift) + shift + "|> EnCatalyticLigationRateParam" + Nl
            | AcFwdCatalyticLigationRateParam m -> (m.toFSharpCode shift) + shift + "|> AcFwdCatalyticLigationRateParam" + Nl
            | AcBkwCatalyticLigationRateParam m -> (m.toFSharpCode shift) + shift + "|> AcBkwCatalyticLigationRateParam" + Nl
            | SedimentationDirectRateParam m -> (m.toFSharpCode shift) + shift + "|> SedimentationDirectRateParam" + Nl
            | SedimentationAllRateParam m -> (m.toFSharpCode shift) + shift + "|> SedimentationAllRateParam" + Nl
            | RacemizationRateParam m -> (m.toFSharpCode shift) + shift + "|> RacemizationRateParam" + Nl
            | CatalyticRacemizationRateParam m -> (m.toFSharpCode shift) + shift + "|> CatalyticRacemizationRateParam" + Nl
            | EnCatalyticRacemizationRateParam m -> (m.toFSharpCode shift) + shift + "|> EnCatalyticRacemizationRateParam" + Nl
            | AcCatalyticRacemizationRateParam m -> (m.toFSharpCode shift) + shift + "|> AcCatalyticRacemizationRateParam" + Nl
            | ActivationRateParam m -> (m.toFSharpCode shift) + shift + "|> ActivationRateParam" + Nl


    type ReactionRateModelParamWithUsage
        with

        member rrmp.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    modelParam = " + Nl + (rrmp.modelParam.toFSharpCode (shift + CodeShiftTwice) ) +
            shift + "    usage = " + rrmp.usage.ToString() + Nl +
            shift + "}" + Nl


    type ReactionRateProviderParams
        with
        member rrp.toParamFSharpCode (shift : string) =
            rrp.allParams() |> List.map (fun e -> e.toFSharpCode shift) |> String.concat Nl


    type ModelDataId
        with
        member p.toFSharpCode = "(" + p.value.toFSharpCode + " |> Guid |> ModelDataId)"


    type NumberOfAminoAcids
        with
        member p.toFSharpCode = "NumberOfAminoAcids" + "." + p.ToString()
        member p.getAminoAcidsCode = "AminoAcid.getAminoAcids " + p.toFSharpCode


    type MaxPeptideLength
        with
        member p.toFSharpCode = "MaxPeptideLength" + "." + p.ToString()


    type ClmDefaultValueId
        with
        member p.toFSharpCode = "ClmDefaultValueId " + p.describe


    type ModelInfo
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    versionNumber = " + p.versionNumber.toFSharpCode + Nl +
            shift + "    modelDataId = " + p.modelDataId.toFSharpCode + Nl +
            shift + "    numberOfSubstances = " + p.numberOfSubstances.toFSharpCode + Nl +
            shift + "    numberOfAminoAcids = " + p.numberOfAminoAcids.toFSharpCode + Nl +
            shift + "    maxPeptideLength = " + p.maxPeptideLength.toFSharpCode + Nl +
            shift + "    seedValue = " + p.seedValue.toFSharpCode + Nl +
            shift + "    clmDefaultValueId = " + p.clmDefaultValueId.toFSharpCode + Nl +
            shift + "    description = " + (p.description.toLiteralFSharpCode (fun e -> e.toFSharpCode)) + Nl +
            shift + "}" + Nl


    type CollisionResolutionType
        with
        member p.toFSharpCode = $"{p}"


    type PairCollisionResolution
        with
        member p.toFSharpCode (shift : string) =
            match p with
            | PairCollision -> nameof(PairCollision)
            | EachInPair v ->
                Nl +
                shift + "{" + Nl +
                shift + "    collisionA = " + v.collisionA.toFSharpCode + Nl +
                shift + "    collisionB = " + v.collisionB.toFSharpCode + Nl +
                shift + "}" + Nl +
                shift + "|> " + nameof(EachInPair) + Nl


    type TripleCollisionResolution
        with
        member p.toFSharpCode (shift : string) =
            match p with
            | TripleCollision -> nameof(TripleCollision)
            | EachInTriple v ->
                Nl +
                shift + "{" + Nl +
                shift + "    collisionA = " + v.collisionA.toFSharpCode + Nl +
                shift + "    collisionB = " + v.collisionB.toFSharpCode + Nl +
                shift + "    collisionC = " + v.collisionC.toFSharpCode + Nl +
                shift + "}" + Nl +
                shift + "|> " + nameof(EachInTriple) + Nl


    type CollisionData
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    sugSynthColl = " + p.sugSynthColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    catSynthColl = " + p.catSynthColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    enCatSynthColl = " + p.enCatSynthColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    acCatSynthColl = " + p.acCatSynthColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    catDestrColl = " + p.catDestrColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    enCatDestrColl = " + p.enCatDestrColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    acCatDestrColl = " + p.acCatDestrColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    catLigColl = " + p.catLigColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    enCatLigColl = " + p.enCatLigColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    acFwdCatLigColl = " + p.acFwdCatLigColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    acBkwCatLigColl = " + p.acBkwCatLigColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    catRacemColl = " + p.catRacemColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    enCatRacemColl = " + p.enCatRacemColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    acCatRacemColl = " + p.acCatRacemColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    sedDirColl = " + p.sedDirColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "    acColl = " + p.acColl.toFSharpCode(shift + CodeShiftTwice) + Nl +
            shift + "}" + Nl


    type DictionaryUpdateType
        with
        member p.toFSharpCode = $"{p}"


    type ModelDataParams
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    modelInfo =" + Nl + (p.modelInfo.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    allParams =" + Nl +
            shift + "        [|"+ Nl +
            (p.allParams |> Array.map (fun e -> e.toFSharpCode (shift + CodeShiftTwice + CodeShift)) |> String.concat Nl) + Nl +
            shift + "        |]" + Nl +
            shift + "    collisionData =" + Nl + (p.collisionData.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    dictionaryUpdateType = " + (p.dictionaryUpdateType.toFSharpCode) + Nl +
            shift + "}" + Nl


    type AllSubstData
        with
        member p.toFSharpCode (shift : string) =
            let newShift = shift + CodeShiftTwice

            let toReactionsCode (a : list<ReactionName * int64>) =
                a
                |> List.map (fun (n, c) -> newShift + CodeShift + "(" + n.ToString() + ", " + c.toFSharpCode + ")")
                |> String.concat Nl

            shift + "{" + Nl +
            shift + "    allSubst = " + "allSubst" + Nl +
            shift + "    allInd = " + "allInd" + Nl +
            shift + "    allRawReactions =" + Nl +
            newShift + "[" + Nl +
            (toReactionsCode p.allRawReactions) + Nl +
            newShift + "]" + Nl +
            shift + "    allReactions =" + Nl +
            newShift + "[" + Nl +
            (toReactionsCode p.allReactions) + Nl +
            newShift + "]" + Nl +
            shift + "}" + Nl


    type ModelDataRegularParams
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    modelDataParams = " + Nl + (p.modelDataParams.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    allSubstData = " + Nl + (p.allSubstData.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl


    type ModelDataFuncParams<'Total>
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    getTotals = " + "getTotals" + Nl +
            shift + "    getTotalSubst = " + "getTotalSubst" + Nl +
            shift + "    getDerivative = " + "update" + Nl +
            shift + "}" + Nl

    type ModelDataParamsWithExtraData<'Total>
        with
        member p.toFSharpCode (shift : string) =
            shift + "{" + Nl +
            shift + "    regularParams = " + Nl + (p.regularParams.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "    funcParams = " + Nl + (p.funcParams.toFSharpCode (shift + CodeShiftTwice)) + Nl +
            shift + "}" + Nl
