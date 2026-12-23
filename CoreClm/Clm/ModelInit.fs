namespace Clm

open FSharp.Collections

open ClmSys.ModelPrimitives
open Clm.Distributions
open Clm.Substances
open Clm.ModelParams


module ModelInit =

    /// The share of the initial concentration that a drawn initial value is scaled by.
    type InitialValueMultiplier =
        | InitialValueMultiplier of double

        member this.value = let (InitialValueMultiplier v) = this in v


    /// What a drawn initial enantiomeric excess is scaled by.
    type EeMultiplier =
        | EeMultiplier of double

        member this.value = let (EeMultiplier v) = this in v


    type ModelInitValuesParams =
        {
            regularParams : ModelDataRegularParams
            distr : Distribution
            eeDistr : EeDistribution
            multiplier : InitialValueMultiplier option
            multEe : EeMultiplier option
            useAbundant : AbundantUsage
        }

        static member defaultMult : InitialValueMultiplier = InitialValueMultiplier 0.001
        static member defaultMultEe : EeMultiplier = EeMultiplier 0.001

        static member getDefaultValue (p : ModelDataParamsWithExtraData<'Total>) (a : AbundantUsage) : ModelInitValuesParams =
            {
                regularParams = p.regularParams
                distr = Distribution.createUniform DistributionParams.defaultValue
                eeDistr = EeDistribution.createSymmetricTriangular()
                multiplier = None
                multEe = None
                useAbundant = a
            }


    let defaultInit (rnd : RandomValueGetter) (p : ModelInitValuesParams) (initialConcentration : InitialConcentration) : SubstanceAmounts =
        let y0 = initialConcentration.toDouble
        let (NumberOfSubstances numberOfSubstances) = p.regularParams.modelDataParams.modelInfo.substanceCount()

        let (InitialValueMultiplier mult) =
            match p.multiplier with
            | Some m -> m
            | None -> ModelInitValuesParams.defaultMult

        let allIndRev =
            p.regularParams.allSubstData.allInd
            |> Map.toList
            |> List.map (fun (s, i) -> (i, s))
            |> Map.ofList

        let (EeMultiplier multEe) =
            match p.multEe with
            | Some m -> m
            | None -> ModelInitValuesParams.defaultMultEe

        let allSubst = p.regularParams.allSubstData.allSubst

        let nextValue _ =
            y0 * mult * (p.distr.nextDouble rnd).value / (double (numberOfSubstances - 1))

        let nextEe = multEe * (p.eeDistr.nextDouble rnd).value

        let initVals =
            allSubst
            |> List.filter (fun s -> not s.isSimple)
            |> List.map (fun s -> (orderPairs (s.aminoAcids, s.enantiomer.aminoAcids)).firstChain |> Substance.fromList)
            |> List.distinct
            |> List.map (fun s -> (s, (nextValue s, nextEe)))

        let initValsMap = initVals |> Map.ofList
        let total = initVals |> List.map (fun (s, (v, _)) -> v * (double s.atoms)) |> List.sum

        let getValue i =
            let s = allIndRev.[SubstanceIndex i]
            match s with
            | Simple i ->
                match i with
                | Abundant ->
                    match p.useAbundant with
                    | UseAbundant -> 1.0
                    | IgnoreAbundant -> 0.0
                | Food -> y0 - 2.0 * total
                | Waste -> 0.0
            | _ ->
                match initValsMap.TryFind s, initValsMap.TryFind s.enantiomer with
                | Some _, Some _ -> 0.0
                | Some (v, e), None -> v * (1.0 + e)
                | None, Some (v, e) -> v * (1.0 - e)
                | None, None -> 0.0

        [| for i in 0..(numberOfSubstances - 1) -> getValue i |] |> SubstanceAmounts
