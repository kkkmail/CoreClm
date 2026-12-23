namespace Clm

module Substances =

    /// The short text a substance or an amino acid is shown by.
    [<Struct>]
    type SubstanceName =
        | SubstanceName of string

        member this.value = let (SubstanceName v) = this in v


    /// A number of amino acids or sugars that a substance is built of.
    type ResidueCount =
        | ResidueCount of int

        member this.value = let (ResidueCount v) = this in v


    /// How many residues of a substance are L and how many are R.
    type ChiralResidueCounts =
        {
            leftCount : ResidueCount
            rightCount : ResidueCount
        }

        static member singleLeft : ChiralResidueCounts = { leftCount = ResidueCount 1; rightCount = ResidueCount 0 }
        static member singleRight : ChiralResidueCounts = { leftCount = ResidueCount 0; rightCount = ResidueCount 1 }


    type NumberOfAminoAcids =
        | OneAminoAcid
        | TwoAminoAcids
        | ThreeAminoAcids
        | FourAminoAcids
        | FiveAminoAcids
        | SixAminoAcids
        | SevenAminoAcids
        | EightAminoAcids
        | NineAminoAcids
        | TenAminoAcids
        | ElevenAminoAcids
        | TwelveAminoAcids
        | ThirteenAminoAcids
        | FourteenAminoAcids
        | FifteenAminoAcids
        | SixteenAminoAcids

        | SeventeenAminoAcids
        | EighteenAminoAcids
        | NineteenAminoAcids
        | TwentyAminoAcids
        | TwentyOneAminoAcids
        | TwentyTwoAminoAcids
        | TwentyThreeAminoAcids
        | TwentyFourAminoAcids
        | TwentyFiveAminoAcids
        | TwentySixAminoAcids
        | TwentySevenAminoAcids
        | TwentyEightAminoAcids
        | TwentyNineAminoAcids
        | ThirtyAminoAcids
        | ThirtyOneAminoAcids
        | ThirtyTwoAminoAcids

        member this.length =
            match this with
            | OneAminoAcid -> 1
            | TwoAminoAcids -> 2
            | ThreeAminoAcids -> 3
            | FourAminoAcids -> 4
            | FiveAminoAcids -> 5
            | SixAminoAcids -> 6
            | SevenAminoAcids -> 7
            | EightAminoAcids -> 8
            | NineAminoAcids -> 9
            | TenAminoAcids -> 10
            | ElevenAminoAcids -> 11
            | TwelveAminoAcids -> 12
            | ThirteenAminoAcids -> 13
            | FourteenAminoAcids -> 14
            | FifteenAminoAcids -> 15
            | SixteenAminoAcids -> 16

            | SeventeenAminoAcids -> 17
            | EighteenAminoAcids -> 18
            | NineteenAminoAcids -> 19
            | TwentyAminoAcids -> 20
            | TwentyOneAminoAcids -> 21
            | TwentyTwoAminoAcids -> 22
            | TwentyThreeAminoAcids -> 23
            | TwentyFourAminoAcids -> 24
            | TwentyFiveAminoAcids -> 25
            | TwentySixAminoAcids -> 26
            | TwentySevenAminoAcids -> 27
            | TwentyEightAminoAcids -> 28
            | TwentyNineAminoAcids -> 29
            | ThirtyAminoAcids -> 30
            | ThirtyOneAminoAcids -> 31
            | ThirtyTwoAminoAcids -> 32

        static member all =
            [
                OneAminoAcid
                TwoAminoAcids
                ThreeAminoAcids
                FourAminoAcids
                FiveAminoAcids
                SixAminoAcids
                SevenAminoAcids
                EightAminoAcids
                NineAminoAcids
                TenAminoAcids
                ElevenAminoAcids
                TwelveAminoAcids
                ThirteenAminoAcids
                FourteenAminoAcids
                FifteenAminoAcids
                SixteenAminoAcids

                SeventeenAminoAcids
                EighteenAminoAcids
                NineteenAminoAcids
                TwentyAminoAcids
                TwentyOneAminoAcids
                TwentyTwoAminoAcids
                TwentyThreeAminoAcids
                TwentyFourAminoAcids
                TwentyFiveAminoAcids
                TwentySixAminoAcids
                TwentySevenAminoAcids
                TwentyEightAminoAcids
                TwentyNineAminoAcids
                ThirtyAminoAcids
                ThirtyOneAminoAcids
                ThirtyTwoAminoAcids
            ]

        static member tryCreate n =
            NumberOfAminoAcids.all |> List.tryPick (fun a -> if a.length = n then Some a else None)

        static member defaultValue = EightAminoAcids


    type MaxPeptideLength =
        | OneMax // Not used as peptide length but is needed in some places.
        | TwoMax
        | ThreeMax
        | FourMax
        | FiveMax

        member this.length =
            match this with
            | OneMax -> 1
            | TwoMax -> 2
            | ThreeMax -> 3
            | FourMax -> 4
            | FiveMax -> 5

        // Don't have OneMax here because we don't create peptides of length 1. If you need OneMax, then you must explicitly use it.
        static member all =
            [
                TwoMax
                ThreeMax
                FourMax
                FiveMax
            ]

        static member tryCreate n =
            MaxPeptideLength.all |> List.tryPick (fun a -> if a.length = n then Some a else None)

        static member defaultValue = ThreeMax


    type AchiralSubst =
        | Abundant
        | Food
        | Waste

        static member all =
            [
                Abundant
                Food
                Waste
            ]

        member _.length = 0

        member this.name =
            match this with
            | Abundant -> "abundant"
            | Food -> "food"
            | Waste -> "waste"

        member _.atoms = 1
        member s.enantiomer = s
        override s.ToString() = s.name


    type SumSubst =
        | SumSubst

        member _.length = 0
        member _.name = "sum"
        static member w = SumSubst


    type AminoAcid =
        | A01
        | A02
        | A03
        | A04
        | A05
        | A06
        | A07
        | A08
        | A09
        | A10
        | A11
        | A12
        | A13
        | A14
        | A15
        | A16

        | A17
        | A18
        | A19
        | A20
        | A21
        | A22
        | A23
        | A24
        | A25
        | A26
        | A27
        | A28
        | A29
        | A30
        | A31
        | A32

        static member all =
            [
                A01
                A02
                A03
                A04
                A05
                A06
                A07
                A08
                A09
                A10
                A11
                A12
                A13
                A14
                A15
                A16

                A17
                A18
                A19
                A20
                A21
                A22
                A23
                A24
                A25
                A26
                A27
                A28
                A29
                A30
                A31
                A32
            ]

        member aminoAcid.name =
            match aminoAcid with
            | A01 -> "A"
            | A02 -> "B"
            | A03 -> "C"
            | A04 -> "D"
            | A05 -> "E"
            | A06 -> "F"
            | A07 -> "G"
            | A08 -> "H"
            | A09 -> "I"
            | A10 -> "J"
            | A11 -> "K"
            | A12 -> "L"
            | A13 -> "M"
            | A14 -> "N"
            | A15 -> "O"
            | A16 -> "P"

            | A17 -> "Q"
            | A18 -> "R"
            | A19 -> "S"
            | A20 -> "T"
            | A21 -> "U"
            | A22 -> "V"
            | A23 -> "W"
            | A24 -> "X"
            | A25 -> "Y"
            | A26 -> "A1"
            | A27 -> "B1"
            | A28 -> "C1"
            | A29 -> "D1"
            | A30 -> "E1"
            | A31 -> "F1"
            | A32 -> "G1"

        member aminoAcid.number =
            match aminoAcid with
            | A01 -> 0
            | A02 -> 1
            | A03 -> 2
            | A04 -> 3
            | A05 -> 4
            | A06 -> 5
            | A07 -> 6
            | A08 -> 7
            | A09 -> 8
            | A10 -> 9
            | A11 -> 10
            | A12 -> 11
            | A13 -> 12
            | A14 -> 13
            | A15 -> 14
            | A16 -> 15

            | A17 -> 16
            | A18 -> 17
            | A19 -> 18
            | A20 -> 19
            | A21 -> 20
            | A22 -> 21
            | A23 -> 22
            | A24 -> 23
            | A25 -> 24
            | A26 -> 25
            | A27 -> 26
            | A28 -> 27
            | A29 -> 28
            | A30 -> 29
            | A31 -> 30
            | A32 -> 31

        static member toString (i : int) =
            match AminoAcid.all |> List.tryFind(fun a -> a.number = i) with
            | Some a -> a.name
            | None -> $"Invalid amino acid index %A{i}"

        static member names : Map<AminoAcid, SubstanceName> = AminoAcid.all |> List.map (fun e -> e, SubstanceName e.name) |> Map.ofList

        static member getAminoAcids (n :NumberOfAminoAcids) =
            AminoAcid.all
            |> List.take n.length

        override a.ToString() = a.name


    type ChiralAminoAcid =
        | L of AminoAcid
        | R of AminoAcid

        member _.length = 1
        member _.atoms = 1

        member aminoAcid.isL =
            match aminoAcid with
            | L _ -> true
            | R _ -> false

        member aminoAcid.isR = aminoAcid.isL |> not

        member aminoAcid.enantiomer =
            match aminoAcid with
            | L a -> R a
            | R a -> L a

        member aminoAcid.aminoAcid =
            match aminoAcid with
            | L a | R a -> a

        static member getAminoAcids n =
            (AminoAcid.getAminoAcids n |> List.map (fun a -> L a))
            @
            (AminoAcid.getAminoAcids n |> List.map (fun a -> R a))

        member aminoAcid.name =
            match aminoAcid with
            | L a -> a.name
            | R a -> a.name.ToLower()

        member aminoAcid.noOfLR : ChiralResidueCounts =
            match aminoAcid with
            | L _ -> ChiralResidueCounts.singleLeft
            | R _ -> ChiralResidueCounts.singleRight

        member aminoAcid.createSameChirality a =
            match aminoAcid with
            | L _ -> L a
            | R _ -> R a

        override aminoAcid.ToString() = aminoAcid.name


    /// Type to describe a symmetry of a directed amino acid pair, e.g. Ab -> LR
    type BindingSymmetry =
        | LL
        | LR
        | RL
        | RR


    type Peptide =
        | Peptide of list<ChiralAminoAcid>

        member peptide.length =
            let (Peptide p) = peptide
            p.Length

        member peptide.atoms = peptide.length

        member peptide.enantiomer =
            let (Peptide p) = peptide
            p |> List.map (fun a -> a.enantiomer) |> Peptide

        member peptide.aminoAcids = let (Peptide p) = peptide in p

        member peptide.name =
            peptide.aminoAcids
            |> List.map (fun a -> a.name)
            |> String.concat ""

        override peptide.ToString() = peptide.name

        member peptide.noOfLR : ChiralResidueCounts =
            let counts =
                peptide.aminoAcids
                |> List.countBy (fun a -> a.isL)
                |> Map.ofList

            let count v =
                match counts.TryFind v with
                | Some c -> c
                | None -> 0
                |> ResidueCount

            { leftCount = count true; rightCount = count false }

        /// Number of (L, R) amino acids in a peptide
        member peptide.noOfAminoAcids : list<ChiralResidueCounts> =
            let (Peptide p) = peptide
            let count a = p |> List.sumBy (fun b -> if a = b then 1 else 0) |> ResidueCount
            AminoAcid.all |> List.map (fun a -> { leftCount = L a |> count; rightCount = R a |> count })


        /// Number of amino acid equal to input amino acid a in a peptide.
        member peptide.noOfAminoAcid (a : ChiralAminoAcid) : ResidueCount option =
            let (Peptide p) = peptide

            match (p |> List.sumBy (fun b -> if a = b then 1 else 0)) with
            | 0 -> None
            | n -> ResidueCount n |> Some


        static member private create m n =
            let rec makePeptide acc l =
                //printfn "makePeptide::l = %A" l
                //printfn "makePeptide::acc = %A" acc
                match l with
                | [] -> acc
                | h :: t ->
                    match acc with
                    | [] -> makePeptide (h |> List.map (fun e -> [e])) t
                    | _ ->
                        //let pairs = (List.allPairs h acc)
                        //printfn "makePeptide::pairs = %A" pairs
                        //let x = pairs |> List.map (fun e -> e)
                        makePeptide ((List.allPairs h acc) |> List.map (fun (a, e) -> a :: e)) t

            let aa = ChiralAminoAcid.getAminoAcids n
            //printfn "aa = %A" aa
            [ for _ in 1..m -> aa ]
            |> makePeptide []
            |> List.map (fun e -> Peptide e)

        /// Peptides start from length 2.
        static member getPeptides (m : MaxPeptideLength) n =
            [ for i in 2..m.length -> Peptide.create i n]
            |> List.concat


    type ActivatedPeptide =
        | ActivatedPeptide of Peptide

        member a.length = let (ActivatedPeptide p) = a in p.length
        member a.atoms = let (ActivatedPeptide p) = a in p.atoms
        member a.enantiomer = let (ActivatedPeptide p) = a in ActivatedPeptide p.enantiomer
        member a.name = let (ActivatedPeptide p) = a in p.name + "*"
        override a.ToString() = a.name
        member a.noOfLR = let (ActivatedPeptide p) = a in p.noOfLR
        member a.aminoAcids = let (ActivatedPeptide p) = a in p.aminoAcids
        member a.noOfAminoAcids = let (ActivatedPeptide p) = a in p.noOfAminoAcids
        member a.noOfAminoAcid b = let (ActivatedPeptide p) = a in p.noOfAminoAcid b
        member a.peptide = let (ActivatedPeptide p) = a in p


    type Sugar =
        | Z

        member sugar.name = "Z"
        override sugar.ToString() = sugar.name

    type ChiralSugar =
        | Ls of Sugar
        | Rs of Sugar

        member _.length = 1
        member _.atoms = 1

        member sugar.isL =
            match sugar with
            | Ls _ -> true
            | Rs _ -> false

        member sugar.isR = sugar.isL |> not

        member sugar.enantiomer =
            match sugar with
            | Ls s -> Rs s
            | Rs s -> Ls s

        member sugar.sugar =
            match sugar with
            | Ls s | Rs s -> s

        member sugar.name =
            match sugar with
            | Ls a -> a.name
            | Rs a -> a.name.ToLower()

        member sugar.noOfLR : ChiralResidueCounts =
            match sugar with
            | Ls _ -> ChiralResidueCounts.singleLeft
            | Rs _ -> ChiralResidueCounts.singleRight

        override sugar.ToString() = sugar.name

        static member all =
            [ Ls Z; Rs Z ]


    type Substance =
        | Simple of AchiralSubst
        | Chiral of ChiralAminoAcid
        | PeptideChain of Peptide
        | ActivatedPeptideChain of ActivatedPeptide
        | ChiralSug of ChiralSugar
        | Sum of SumSubst

        member substance.enantiomer =
            match substance with
            | Simple f -> f |> Simple
            | Chiral c -> c.enantiomer |> Chiral
            | PeptideChain p -> p.enantiomer |> PeptideChain
            | ActivatedPeptideChain p -> p.enantiomer |> ActivatedPeptideChain
            | ChiralSug s -> s.enantiomer |> ChiralSug
            | Sum s -> s |> Sum

        member substance.name =
            match substance with
            | Simple f -> f.name
            | Chiral c -> c.name
            | ChiralSug s -> s.name
            | PeptideChain p -> p.name
            | ActivatedPeptideChain p -> p.name
            | Sum s -> s.name

        override substance.ToString() = substance.name

        member substance.noOfAminoAcid (a : ChiralAminoAcid) : ResidueCount option =
            match substance with
            | Simple _ -> None
            | Chiral c ->
                match c = a with
                | true -> ResidueCount 1 |> Some
                | false -> None
            | PeptideChain p -> p.noOfAminoAcid a
            | ActivatedPeptideChain p -> p.noOfAminoAcid a
            | ChiralSug _ -> None
            | Sum _ -> None

        member substance.isSimple =
            match substance with
            | Simple _ -> true
            | Chiral _ -> false
            | PeptideChain _ -> false
            | ActivatedPeptideChain _ -> false
            | ChiralSug _ -> false
            | Sum _ -> false

        member substance.atoms =
            match substance with
            | Simple f -> f.atoms
            | Chiral c -> c.atoms
            | PeptideChain p -> p.atoms
            | ActivatedPeptideChain p -> p.atoms
            | ChiralSug s -> s.atoms
            | Sum _ -> 0

        member substance.hasAminoAcids =
            match substance with
            | Simple _ -> false
            | Chiral _ -> true
            | PeptideChain _ -> true
            | ActivatedPeptideChain _ -> true
            | ChiralSug _ -> false
            | Sum _ -> false

        member substance.hasSugar =
            match substance with
            | Simple _ -> false
            | Chiral _ -> false
            | PeptideChain _ -> false
            | ActivatedPeptideChain _ -> false
            | ChiralSug _ -> true
            | Sum _ -> false

        member substance.length =
            match substance with
            | Simple _ -> 0
            | Chiral c -> c.atoms
            | PeptideChain p -> p.atoms
            | ActivatedPeptideChain a -> a.length
            | ChiralSug _ -> 0
            | Sum _ -> 0

        member substance.aminoAcids =
            match substance with
            | Simple _ -> []
            | Chiral c -> [ c ]
            | PeptideChain p -> p.aminoAcids
            | ActivatedPeptideChain a -> a.aminoAcids
            | ChiralSug _ -> []
            | Sum _ -> []

        static member food = AchiralSubst.Food |> Simple
        static member waste = AchiralSubst.Waste |> Simple
        static member abundant = AchiralSubst.Abundant |> Simple

        static member allSimple =
            AchiralSubst.all
            |> List.map (fun e -> e |> Simple)

        static member chiralL (a : AminoAcid) = a |> L |> Chiral

        static member fromList (a : list<ChiralAminoAcid>) =
            match a.Length with
            | 1 -> Chiral a.Head
            | _ -> Peptide a |> PeptideChain


    /// The index of a substance in every array that has one element per substance.
    type SubstanceIndex =
        | SubstanceIndex of int

        member this.value = let (SubstanceIndex v) = this in v


    /// Maps substances to array / vector indices.
    type SubstanceMap = Map<Substance, SubstanceIndex>


    /// How many of a substance take part in a reaction on one side of it. Zero for what is shown but not consumed.
    type Multiplicity =
        | Multiplicity of int

        member this.value = let (Multiplicity v) = this in v


    /// How much of a substance, or of several together, there is; counted in amino acids where atoms are summed.
    type SubstanceAmount =
        | SubstanceAmount of double

        member this.value = let (SubstanceAmount v) = this in v


    /// The amount of every substance, by SubstanceIndex: the vector the ODE solver integrates.
    [<Softellect.Sys.NumericCarrier("the ODE state vector: its elements are the solver's numbers, read by the derivative kernel")>]
    type SubstanceAmounts =
        | SubstanceAmounts of double[]

        member this.value = let (SubstanceAmounts v) = this in v

        /// The solver may step slightly below zero; everything calculated from the amounts takes such values as zero.
        member this.toNonNegative : SubstanceAmounts = this.value |> Array.map (max 0.0) |> SubstanceAmounts

        /// The state the distributed solver starts from: the same array, not a copy.
        member this.toVector : Softellect.Math.Primitives.Vector<double> = Softellect.Math.Primitives.Vector this.value


    /// The time derivative of every substance amount, by SubstanceIndex.
    [<Softellect.Sys.NumericCarrier("the ODE derivative vector: its elements are the solver's numbers, written by the derivative kernel")>]
    type SubstanceDerivatives =
        | SubstanceDerivatives of double[]

        member this.value = let (SubstanceDerivatives v) = this in v


    /// The L and the R amount of one amino acid, over all substances that hold it.
    type ChiralTotal =
        {
            leftTotal : SubstanceAmount
            rightTotal : SubstanceAmount
        }


    /// Two chains, the shorter first, and of equally long ones the lesser.
    type OrderedChains =
        {
            firstChain : list<ChiralAminoAcid>
            secondChain : list<ChiralAminoAcid>
        }


    let orderPairs (a : list<ChiralAminoAcid>, b : list<ChiralAminoAcid>) : OrderedChains =
        let straight = { firstChain = a; secondChain = b }
        let swapped = { firstChain = b; secondChain = a }

        if a.Length < b.Length
        then straight
        else
            if a.Length > b.Length
            then swapped
            else
                if a <= b then straight
                else swapped


    let inline getEnantiomer i = ((^T) : (member enantiomer : 'T) i)


    let getTotalsValue (allInd : SubstanceMap) (allSubst : list<Substance>) (aminoAcids : list<AminoAcid>) (amounts : SubstanceAmounts) : list<ChiralTotal> =
        let x = amounts.value

        let g a =
            allSubst
            |> List.map (fun s -> match s.noOfAminoAcid a with | Some i -> Some (x.[allInd.[s].value] * (double i.value)) | None -> None)
            |> List.choose id
            |> List.sum
            |> SubstanceAmount

        aminoAcids |> List.map (fun a -> { leftTotal = L a |> g; rightTotal = R a |> g })


    let getTotalSubstValue (allInd : SubstanceMap) (allSubst : list<Substance>) (amounts : SubstanceAmounts) : SubstanceAmount =
        let x = amounts.value
        allSubst |> List.map (fun s -> x.[allInd.[s].value] * (double s.atoms)) |> List.sum |> SubstanceAmount
