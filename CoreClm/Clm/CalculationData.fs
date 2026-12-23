namespace Clm

open Softellect.DistributedProcessing.Primitives.Common
open Softellect.Math.Models
open Softellect.Sys

//open Primitives.SolverPrimitives

#nowarn "9"

open Microsoft.FSharp.NativeInterop
open Softellect.OdePackInterop
open Clm.Substances
open Clm.Distributions
open Clm.ReactionRatesBase
open Clm.Reactions
open Clm.ModelParams
open Clm.ReactionTypes
open ClmSys.ContGenPrimitives
open ClmSys.ModelPrimitives

module CalculationData =

    type SedDirReagentInfo =
        {
            minSedDirChainLength : MaxPeptideLength
            maxSedDirChainLength : MaxPeptideLength
        }

        /// Default is that we want resolving agents affect all chains starting from some amino acid.
        /// That models the situation that the chain "binds" to the resolving agent ony by one of its ends.
        static member defaultValue =
            {
                minSedDirChainLength = OneMax
                maxSedDirChainLength = ThreeMax
            }


    type SedDirAgentInfo =
        {
            minSedDirAgentLength : MaxPeptideLength
            maxSedDirAgentLength : MaxPeptideLength
        }

        /// Default is that we want resolving agents of length 3 only.
        static member defaultValue =
            {
                minSedDirAgentLength = ThreeMax
                maxSedDirAgentLength = ThreeMax
            }


    type SedDirInfo =
        {
            sedDirReagentInfo : SedDirReagentInfo
            sedDirAgentInfo : SedDirAgentInfo
        }

        static member defaultValue =
            {
                sedDirReagentInfo = SedDirReagentInfo.defaultValue
                sedDirAgentInfo = SedDirAgentInfo.defaultValue
            }


    type SubstInfoParam =
        {
            maxPeptideLength : MaxPeptideLength
            numberOfAminoAcids : NumberOfAminoAcids
            sedDirInfo : SedDirInfo
        }


    let createAllSubst chiralAminoAcids  peptides peptideCatalysts =
        Substance.allSimple
        @
        (chiralAminoAcids |> List.map (fun a -> Chiral a))
        @
        (peptides |> List.map (fun p -> PeptideChain p))
        @
        (ChiralSugar.all |> List.map ChiralSug)
        @
        (peptideCatalysts |> List.map ActivatedPeptide |> List.map ActivatedPeptideChain)


    let createAllInd (allSubst : list<Substance>) : SubstanceMap = allSubst |> List.mapi (fun i s -> (s, SubstanceIndex i)) |> Map.ofList
    let getPeptideCatalysts (peptides : list<Peptide>) = peptides |> List.filter (fun p -> p.length > 2)


    type SubstInfo =
        {
            infoParam : SubstInfoParam
            aminoAcids : list<AminoAcid>
            chiralAminoAcids : list<ChiralAminoAcid>
            chiralSugars : list<ChiralSugar>
            peptides : list<Peptide>
            peptideCatalysts : list<Peptide>
            synthCatalysts : list<SynthCatalyst>
            sugSynthCatalysts : list<SugCatalyst>
            enSynthCatalysts : list<EnSynthCatalyst>
            acSynthCatalysts : list<AcSynthCatalyst>
            destrCatalysts : list<DestrCatalyst>
            enDestrCatalysts : list<EnDestrCatalyst>
            acDestrCatalysts : list<AcDestrCatalyst>
            ligCatalysts : list<LigCatalyst>
            enLigCatalysts : list<EnLigCatalyst>
            acFwdLigCatalysts : list<AcFwdLigCatalyst>
            acBkwLigCatalysts : list<AcBkwLigCatalyst>
            ligationPairs : list<LigationReaction>
            racemCatalysts : list<RacemizationCatalyst>
            enRacemCatalysts : list<EnRacemCatalyst>
            acRacemCatalysts : list<AcRacemCatalyst>

            sedDirReagents : Map<AminoAcid, list<SedDirReagent>>
            sedDirAgents : list<SedDirAgent>

            allChains : list<list<ChiralAminoAcid>>
            allSubst : list<Substance>
            allInd : SubstanceMap
            allNamesMap : Map<Substance, SubstanceName>
        }

        static member create (p : SubstInfoParam) =
            let peptides = Peptide.getPeptides p.maxPeptideLength p.numberOfAminoAcids
            let chiralAminoAcids = ChiralAminoAcid.getAminoAcids p.numberOfAminoAcids
            let allChains = (chiralAminoAcids |> List.map (fun a -> [ a ])) @ (peptides |> List.map (fun p -> p.aminoAcids))
            let allLigChains = allChains |> List.filter(fun a -> a.Length < p.maxPeptideLength.length)
            let aminoAcids = AminoAcid.getAminoAcids p.numberOfAminoAcids
            let peptideCatalysts = getPeptideCatalysts peptides
            let allSubst = createAllSubst chiralAminoAcids peptides peptideCatalysts

            let reagents =
                allChains
                |> List.filter(fun a -> a.Length >= p.sedDirInfo.sedDirReagentInfo.minSedDirChainLength.length && a.Length <= p.sedDirInfo.sedDirReagentInfo.maxSedDirChainLength.length)
                |> List.map (fun e -> SedDirReagent e)

            let simReagents a = reagents |> List.filter (fun e -> e.firstAminoAcid = Some (L a) || e.firstAminoAcid = Some (R a))

            let ligationPairs =
                List.allPairs allLigChains allLigChains
                |> List.filter (fun (a, b) -> a.Length + b.Length <= p.maxPeptideLength.length)
                |> List.distinct
                |> List.sort
                |> List.map LigationReaction

            {
                infoParam = p
                aminoAcids = aminoAcids
                chiralAminoAcids = chiralAminoAcids
                chiralSugars = ChiralSugar.all
                peptides = peptides
                peptideCatalysts = peptideCatalysts
                synthCatalysts = peptideCatalysts |> List.map (fun p -> SynthCatalyst p)
                sugSynthCatalysts = peptideCatalysts |> List.map (fun p -> SugCatalyst p)
                enSynthCatalysts = peptideCatalysts |> List.map (fun p -> EnSynthCatalyst p)
                acSynthCatalysts = peptideCatalysts |> List.map (fun p -> p |> ActivatedPeptide |> AcSynthCatalyst)
                destrCatalysts = peptideCatalysts |> List.map (fun p -> DestrCatalyst p)
                enDestrCatalysts = peptideCatalysts |> List.map (fun p -> EnDestrCatalyst p)
                acDestrCatalysts = peptideCatalysts |> List.map (fun p -> p |> ActivatedPeptide |> AcDestrCatalyst)
                ligCatalysts = peptideCatalysts |> List.map (fun p -> LigCatalyst p)
                enLigCatalysts = peptideCatalysts |> List.map (fun p -> EnLigCatalyst p)
                acFwdLigCatalysts = peptideCatalysts |> List.map (fun p -> p |> ActivatedPeptide |> AcFwdLigCatalyst)
                acBkwLigCatalysts = peptideCatalysts |> List.map (fun p -> p |> ActivatedPeptide |> AcBkwLigCatalyst)
                ligationPairs = ligationPairs
                racemCatalysts = peptideCatalysts |> List.map (fun p -> RacemizationCatalyst p)
                enRacemCatalysts = peptideCatalysts |> List.map (fun p -> EnRacemCatalyst p)
                acRacemCatalysts = peptideCatalysts |> List.map (fun p -> p |> ActivatedPeptide |> AcRacemCatalyst)
                sedDirReagents = aminoAcids |> List.map (fun a -> (a, simReagents a)) |> Map.ofList

                sedDirAgents =
                    allChains
                    |> List.filter(fun a -> a.Length >= p.sedDirInfo.sedDirAgentInfo.minSedDirAgentLength.length && a.Length <= p.sedDirInfo.sedDirAgentInfo.maxSedDirAgentLength.length)
                    |> List.map (fun e -> SedDirAgent e)

                allChains = allChains
                allSubst = allSubst
                allInd = createAllInd allSubst
                allNamesMap = allSubst |> List.map (fun s -> s, SubstanceName s.name) |> Map.ofList
            }

        member si.synthesisReactions = si.chiralAminoAcids |> List.map SynthesisReaction
        member si.destructionReactions = si.chiralAminoAcids |> List.map DestructionReaction
        member si.ligationReactions = si.ligationPairs
        member si.racemizationReactions = si.chiralAminoAcids |> List.map RacemizationReaction

        member si.sugSynthInfo i t =
            {
                pairCollision = i
                a = si.chiralSugars |> Array.ofList
                b = si.sugSynthCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.SugarSynthesisName
                successNumberType = t
            }

        member si.acPairsInfo i t =
            {
                pairCollision = i

                a = si.chiralSugars |> Array.ofList
                b = si.peptideCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.ActivationName
                successNumberType = t
            }

        member si.catSynthInfo i t =
            {
                pairCollision = i
                a = si.synthesisReactions |> Array.ofList
                b = si.synthCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.CatalyticSynthesisName
                successNumberType = t
            }

        member si.enCatSynthInfo i t =
            {
                tripleCollision = i
                a = si.synthesisReactions |> Array.ofList
                b = si.enSynthCatalysts |> Array.ofList
                c = si.chiralSugars |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                getEnantiomerC = getEnantiomer
                reactionName = ReactionName.EnCatalyticSynthesisName
                successNumberType = t
            }

        member si.acCatSynthInfo i t =
            {
                pairCollision = i
                a = si.synthesisReactions |> Array.ofList
                b = si.acSynthCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.AcCatalyticSynthesisName
                successNumberType = t
            }

        member si.catDestrInfo i t =
            {
                pairCollision = i
                a = si.destructionReactions |> Array.ofList
                b = si.destrCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.CatalyticDestructionName
                successNumberType = t
            }

        member si.enCatDestrInfo i t =
            {
                tripleCollision = i
                a = si.destructionReactions |> Array.ofList
                b = si.enDestrCatalysts |> Array.ofList
                c = si.chiralSugars |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                getEnantiomerC = getEnantiomer
                reactionName = ReactionName.EnCatalyticDestructionName
                successNumberType = t
            }

        member si.acCatDestrInfo i t =
            {
                pairCollision = i
                a = si.destructionReactions |> Array.ofList
                b = si.acDestrCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.AcCatalyticDestructionName
                successNumberType = t
            }

        member si.catLigInfo i t =
            {
                pairCollision = i
                a = si.ligationReactions |> Array.ofList
                b = si.ligCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.CatalyticLigationName
                successNumberType = t
            }

        member si.enCatLigInfo i t =
            {
                tripleCollision = i
                a = si.ligationReactions |> Array.ofList
                b = si.enLigCatalysts |> Array.ofList
                c = si.chiralSugars |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                getEnantiomerC = getEnantiomer
                reactionName = ReactionName.EnCatalyticLigationName
                successNumberType = t
            }

        member si.acFwdCatLigInfo i t =
            {
                pairCollision = i
                a = si.ligationReactions |> Array.ofList
                b = si.acFwdLigCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.AcFwdCatalyticLigationName
                successNumberType = t
            }

        member si.acBkwCatLigInfo i t =
            {
                pairCollision = i
                a = si.ligationReactions |> Array.ofList
                b = si.acBkwLigCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.AcBkwCatalyticLigationName
                successNumberType = t
            }

        member si.catRacemInfo i t =
            {
                pairCollision = i
                a = si.racemizationReactions |> Array.ofList
                b = si.racemCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.CatalyticRacemizationName
                successNumberType = t
            }

        member si.enCatRacemInfo i t =
            {
                tripleCollision = i
                a = si.racemizationReactions |> Array.ofList
                b = si.enRacemCatalysts |> Array.ofList
                c = si.chiralSugars |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                getEnantiomerC = getEnantiomer
                reactionName = ReactionName.EnCatalyticRacemizationName
                successNumberType = t
            }

        member si.acCatRacemInfo i t =
            {
                pairCollision = i
                a = si.racemizationReactions |> Array.ofList
                b = si.acRacemCatalysts |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.AcCatalyticRacemizationName
                successNumberType = t
            }

        member si.sedDirInfo i t =
            {
                pairCollision = i
                a = si.chiralAminoAcids |> Array.ofList
                b = si.sedDirAgents |> Array.ofList
                getEnantiomerA = getEnantiomer
                getEnantiomerB = getEnantiomer
                reactionName = ReactionName.SedimentationDirectName
                successNumberType = t
            }


    // A term of a derivative is a coefficient times the amounts of zero to four substances, given by their indices.
    type LevelZero = double


    [<NumericCarrier("an element of the derivative arrays: the coefficient and the index the kernel reads")>]
    type LevelOne =
        {
            coeff : double
            j1 : int
        }


    [<NumericCarrier("an element of the derivative arrays: the coefficient and the indices the kernel reads")>]
    type LevelTwo =
        {
            coeff : double
            j1 : int
            j2 : int
        }


    [<NumericCarrier("an element of the derivative arrays: the coefficient and the indices the kernel reads")>]
    type LevelThree =
        {
            coeff : double
            j1 : int
            j2 : int
            j3 : int
        }


    [<NumericCarrier("an element of the derivative arrays: the coefficient and the indices the kernel reads")>]
    type LevelFour =
        {
            coeff : double
            j1 : int
            j2 : int
            j3 : int
            j4 : int
        }


    /// The coefficient of one term of a derivative: a rate times the net number of molecules, negative when consumed.
    [<Struct>]
    type DerivativeCoefficient =
        | DerivativeCoefficient of double

        member this.value = let (DerivativeCoefficient v) = this in v


    /// The time derivative of one substance amount.
    [<Struct>]
    type DerivativeValue =
        | DerivativeValue of double

        member this.value = let (DerivativeValue v) = this in v


    /// Two substances in the order their amounts are multiplied.
    type SubstancePair =
        {
            s1 : Substance
            s2 : Substance
        }


    /// Three substances in the order their amounts are multiplied.
    type SubstanceTriple =
        {
            s1 : Substance
            s2 : Substance
            s3 : Substance
        }


    /// Four substances in the order their amounts are multiplied.
    type SubstanceQuadruple =
        {
            s1 : Substance
            s2 : Substance
            s3 : Substance
            s4 : Substance
        }


    type SubstUpdateInfo =
        | NoSubst
        | OneSubst of Substance
        | TwoSubst of SubstancePair
        | ThreeSubst of SubstanceTriple
        | FourSubst of SubstanceQuadruple

        static member create i =
            match i with
            | [] -> NoSubst
            | h1 :: t1 ->
                match t1 with
                | [] -> h1 |> OneSubst
                | h2 :: t2 ->
                    match t2 with
                    | [] -> TwoSubst { s1 = h1; s2 = h2 }
                    | h3 :: t3 ->
                        match t3 with
                        | [] -> ThreeSubst { s1 = h1; s2 = h2; s3 = h3 }
                        | h4 :: t4 ->
                            match t4 with
                            | [] -> FourSubst { s1 = h1; s2 = h2; s3 = h3; s4 = h4 }
                            | _ -> failwith $"SubstUpdateInfo: invalid input: %A{i}"


    /// All terms of the derivative of one substance, by the number of amounts they multiply.
    [<NumericCarrier("the derivative arrays: level0 holds the bare coefficients the kernel sums")>]
    type ModelIndices =
        {
            level0 : array<LevelZero>
            level1 : array<LevelOne>
            level2 : array<LevelTwo>
            level3 : array<LevelThree>
            level4 : array<LevelFour>
        }

        static member defaultValue =
            {
                level0 = [||]
                level1 = [||]
                level2 = [||]
                level3 = [||]
                level4 = [||]
            }

        static member create (m : SubstanceMap) (i : list<DerivativeCoefficient * SubstUpdateInfo>) : ModelIndices =
            let idx s = m.[s].value

            let l0 =
                i
                |> List.map (fun (v, e) -> match e with | NoSubst -> Some v.value | _ -> None)
                |> List.choose id

            let l1 =
                i
                |> List.map (fun (v, e) -> match e with | OneSubst s -> Some ({ coeff = v.value; j1 = idx s } : LevelOne) | _ -> None)
                |> List.choose id

            let l2 =
                i
                |> List.map (fun (v, e) -> match e with | TwoSubst s -> Some ({ coeff = v.value; j1 = idx s.s1; j2 = idx s.s2 } : LevelTwo) | _ -> None)
                |> List.choose id

            let l3 =
                i
                |> List.map (fun (v, e) -> match e with | ThreeSubst s -> Some ({ coeff = v.value; j1 = idx s.s1; j2 = idx s.s2; j3 = idx s.s3 } : LevelThree) | _ -> None)
                |> List.choose id

            let l4 =
                i
                |> List.map (fun (v, e) -> match e with | FourSubst s -> Some ({ coeff = v.value; j1 = idx s.s1; j2 = idx s.s2; j3 = idx s.s3; j4 = idx s.s4 } : LevelFour) | _ -> None)
                |> List.choose id

            {
                level0 = l0 |> Array.ofList
                level1 = l1 |> Array.ofList
                level2 = l2 |> Array.ofList
                level3 = l3 |> Array.ofList
                level4 = l4 |> Array.ofList
            }


    /// The terms of the L and of the R total of one amino acid.
    type ChiralTotalTerms =
        {
            leftTerms : array<LevelOne>
            rightTerms : array<LevelOne>
        }


    let calculateTotalSubst (totalSubst : array<LevelOne>) (amounts : SubstanceAmounts) : SubstanceAmount =
        let x = amounts.value
        let mutable sum = 0.0

        for t in totalSubst do
            sum <- sum + t.coeff * x.[t.j1]

        SubstanceAmount sum


    let calculateTotals (totals : array<ChiralTotalTerms>) (amounts : SubstanceAmounts) : array<ChiralTotal> =
        totals
        |> Array.map (fun t -> { leftTotal = calculateTotalSubst t.leftTerms amounts; rightTotal = calculateTotalSubst t.rightTerms amounts })


    let calculateDerivativeValue (amounts : SubstanceAmounts) (indices : ModelIndices) : DerivativeValue =
        let x = amounts.value
        let mutable sum = 0.0

        for coeff in indices.level0 do
            sum <- sum + coeff

        for t in indices.level1 do
            sum <- sum + t.coeff * x.[t.j1]

        for t in indices.level2 do
            sum <- sum + t.coeff * x.[t.j1] * x.[t.j2]

        for t in indices.level3 do
            sum <- sum + t.coeff * x.[t.j1] * x.[t.j2] * x.[t.j3]

        for t in indices.level4 do
            sum <- sum + t.coeff * x.[t.j1] * x.[t.j2] * x.[t.j3] * x.[t.j4]

        DerivativeValue sum


    /// The amounts as the native ODE solver hands them over: its own memory, valid during the call only.
    [<Struct; NoEquality; NoComparison>]
    type SubstanceAmountsPointer =
        | SubstanceAmountsPointer of nativeptr<double>

        member this.value = let (SubstanceAmountsPointer v) = this in v


    let calculateByRefDerivativeValue (amounts : SubstanceAmountsPointer) (indices : ModelIndices) : DerivativeValue =
        let x = amounts.value
        let mutable sum = 0.0

        for coeff in indices.level0 do
            sum <- sum + coeff

        for t in indices.level1 do
            sum <- sum + t.coeff * (NativePtr.get x t.j1)

        for t in indices.level2 do
            sum <- sum + t.coeff * (NativePtr.get x t.j1) * (NativePtr.get x t.j2)

        for t in indices.level3 do
            sum <- sum + t.coeff * (NativePtr.get x t.j1) * (NativePtr.get x t.j2) * (NativePtr.get x t.j3)

        for t in indices.level4 do
            sum <- sum + t.coeff * (NativePtr.get x t.j1) * (NativePtr.get x t.j2) * (NativePtr.get x t.j3) * (NativePtr.get x t.j4)

        DerivativeValue sum


    type ModelCalculationData =
        {
            totalSubst : array<LevelOne>
            totals : array<ChiralTotalTerms>
            modelIndices : array<ModelIndices>
        }

        static member defaultValue =
            {
                totalSubst = [||]
                totals = [||]
                modelIndices = [||]
            }

        member md.getDerivative (x : SubstanceAmounts) : SubstanceDerivatives =
            let y = x.toNonNegative
            md.modelIndices |> Array.map (fun i -> (calculateDerivativeValue y i).value) |> SubstanceDerivatives

        member md.getTotalSubst (x : SubstanceAmounts) : SubstanceAmount = x.toNonNegative |> calculateTotalSubst md.totalSubst
        member md.getTotals (x : SubstanceAmounts) : array<ChiralTotal> = x.toNonNegative |> calculateTotals md.totals
        member md.derivativeCalculator = DerivativeCalculator.FullArray (fun _ x -> (x |> SubstanceAmounts |> md.getDerivative).value)

        static member createTotalSubst (si : SubstInfo) : array<LevelOne> =
            si.allSubst
            |> List.map (fun s -> ({ coeff = double s.atoms; j1 = si.allInd.[s].value } : LevelOne))
            |> Array.ofList

        static member createTotals (si : SubstInfo) : array<ChiralTotalTerms> =
            let g a =
                si.allSubst
                |> List.map (fun s -> match s.noOfAminoAcid a with | Some i -> Some ({ coeff = double i.value; j1 = si.allInd.[s].value } : LevelOne) | None -> None)
                |> List.choose id
                |> Array.ofList

            let y =
                si.aminoAcids
                |> List.map (fun a -> { leftTerms = L a |> g; rightTerms = R a |> g })
                |> Array.ofList

            y

        static member createModelIndices (si : SubstInfo) (allReac : list<AnyReaction>) =
            let normalized = allReac |> List.map (fun e -> e.reaction.info.normalized(), e.forwardRate, e.backwardRate)

            let processReaction i o (ReactionRate v) =
                let r = i |> SubstUpdateInfo.create

                (i |> List.map(fun e -> e, -1))
                @
                (o |> List.map(fun e -> e, 1))
                |> List.groupBy fst
                |> List.map (fun (s, e) -> s, e |> List.map snd |> List.sum)
                |> List.filter (fun (_, e) -> e <> 0)
                |> List.map (fun (s, m) -> s, ((double m) * v |> DerivativeCoefficient, r))

            let getRates chooser =
                normalized
                |> List.map (fun (r, f, b) -> r, chooser (f, b))
                |> List.choose (fun (e, r) -> r |> Option.bind (fun v -> Some (e, v)))

            let allMap =
                (getRates fst |> List.map (fun (r, v) -> processReaction r.inputNormalized r.outputNormalized v))
                @
                (getRates snd |> List.map (fun (r, v) -> processReaction r.outputNormalized r.inputNormalized v))
                |> List.concat
                |> List.groupBy (fun (s, _) -> s)
                |> List.map (fun (s, l) -> si.allInd.[s], l |> List.map (fun (_, e) -> e) |> ModelIndices.create si.allInd)
                |> Map.ofList

            [| for i in 0..(si.allSubst.Length - 1) -> allMap.TryFind (SubstanceIndex i) |]
            |> Array.map (fun e -> match e with | Some v -> v | None -> ModelIndices.defaultValue)

        static member create (si : SubstInfo) (allReac : list<AnyReaction>) =
            {
                totalSubst = ModelCalculationData.createTotalSubst si
                totals = ModelCalculationData.createTotals si
                modelIndices = ModelCalculationData.createModelIndices si allReac
            }


    type ClmModelBinaryData =
        {
            calculationData : ModelCalculationData
            allRawReactions : list<ReactionName * ReactionCount>
            allReactions : list<ReactionName * ReactionCount>
        }


    type ModelAllData =
        {
            modelDataParams : ModelDataParams
            modelBinaryData : ClmModelBinaryData
        }

        member this.getModelDataParamsWithExtraData() : ModelDataParamsWithExtraData<ChiralTotal> =
            let numberOfAminoAcids = this.modelDataParams.modelInfo.numberOfAminoAcids
            let maxPeptideLength = this.modelDataParams.modelInfo.maxPeptideLength
            let chiralAminoAcids = ChiralAminoAcid.getAminoAcids numberOfAminoAcids
            let peptides = Peptide.getPeptides maxPeptideLength numberOfAminoAcids
            let peptideCatalysts = getPeptideCatalysts peptides
            let allSubst = createAllSubst chiralAminoAcids peptides peptideCatalysts
            let allInd = createAllInd allSubst

            {
                regularParams =
                    {
                        modelDataParams = this.modelDataParams
                        allSubstData = AllSubstData.create allSubst allInd this.modelBinaryData.allRawReactions this.modelBinaryData.allReactions
                    }

                funcParams =
                    ModelDataFuncParams.create
                        this.modelBinaryData.calculationData.getTotals
                        this.modelBinaryData.calculationData.getTotalSubst
                        this.modelBinaryData.calculationData.getDerivative
            }


    type ModelDataRaw =
        {
            seedValue : ModelSeed option
            modelData : ModelAllData
        }


    type ModelData =
        {
            modelDataId : ModelDataId
            clmTaskInfo : ClmTaskInfo
            data : ModelDataRaw
        }

        member this.seedValue = this.data.seedValue
        member this.modelData = this.data.modelData
