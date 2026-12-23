namespace Gillespie

open System
open ClmSys.ModelPrimitives
open Clm.Distributions
open Clm.Substances

module SsaPrimitives =

    /// Called MoleculeCount in Softellect.Math.Models
    type NoOfMolecules =
        | NoOfMolecules of int

        static member zero = NoOfMolecules 0
        static member one = NoOfMolecules 1

        static member (+) (NoOfMolecules a, NoOfMolecules b) =
            NoOfMolecules (a + b)

        static member (-) (NoOfMolecules a, NoOfMolecules b) =
            max (a - b) 0 |> NoOfMolecules

        member n.value = let (NoOfMolecules v) = n in v


    /// The number of molecules of every species, by SubstanceIndex.
    [<Struct>]
    [<Softellect.Sys.NumericCarrier("the state vector of tau-leaping: the counts the simulation loop reads and writes by index")>]
    type MoleculeCounts =
        | MoleculeCounts of int[]

        member this.value = let (MoleculeCounts v) = this in v
        member this.countOf (i : SubstanceIndex) : NoOfMolecules = NoOfMolecules this.value.[i.value]


    /// How likely a reaction, or any of several, is to occur in a unit of time.
    [<Struct>]
    type Propensity =
        | Propensity of double

        member this.value = let (Propensity v) = this in v
        static member Zero : Propensity = Propensity 0.0
        static member (+) (Propensity a, Propensity b) : Propensity = Propensity (a + b)


    type ReactionRate
        with

        /// A reaction that consumes nothing occurs at its rate, whatever the system holds.
        member this.toPropensity : Propensity = Propensity this.value


    /// The position of a step in a simulation, starting from 0.
    [<Struct>]
    type StepNumber =
        | StepNumber of int

        member this.value = let (StepNumber v) = this in v


    /// How much time one step of a simulation takes: tau, or the drawn time to the next reaction.
    [<Struct>]
    type TimeStep =
        | TimeStep of double

        member this.value = let (TimeStep v) = this in v

        /// The time after so many equal steps.
        member this.timeAt (n : StepNumber) : SimulationTime = (double n.value) * this.value |> SimulationTime


    /// The time inside a simulated system.
    and [<Struct>] SimulationTime =
        | SimulationTime of double

        member this.value = let (SimulationTime v) = this in v
        static member zero : SimulationTime = SimulationTime 0.0
        static member (+) (SimulationTime t, TimeStep d) : SimulationTime = SimulationTime (t + d)


    type NoOfSteps =
        | NoOfSteps of int

        member this.value = let (NoOfSteps v) = this in v


    /// How long a simulation ran on the computer.
    type SimulationRunTime =
        | SimulationRunTime of TimeSpan

        member this.value = let (SimulationRunTime v) = this in v


    /// The volume of a simulated system.
    type SystemVolume =
        | SystemVolume of double

        member this.value = let (SystemVolume v) = this in v
        static member defaultValue : SystemVolume = SystemVolume 1.0


    type ChiralMolecule =
        {
            left : NoOfMolecules
            right : NoOfMolecules
        }

        /// The difference of the raw counts, because (-) of NoOfMolecules stops at zero.
        member m.ee : EnantiomericExcess =
            (double (m.left.value - m.right.value)) / (double (max 1 (m.left.value + m.right.value))) |> EnantiomericExcess

        member m.n : NoOfMolecules = m.left + m.right

        static member range (NoOfMolecules n) : list<ChiralMolecule> =
            [ for i in 0..n -> { left = NoOfMolecules i; right = NoOfMolecules (n - i) } ]


    /// TODO kk:20220320 - Use a custom type until the decision is made whether or not to use type Substance.
    /// If Substance is to be used the replace this by a type alias.
    type Species =
        | AnySpecies of SubstanceName
        | FoodSpecies
        | WasteSpecies
        | ChiralSpecies of ChiralMolecule

//        member m.value = let (Molecule v) = m in v

        member this.describe : string =
            match this with
            | AnySpecies s -> $"Any \"{s.value}\""
            | FoodSpecies -> "Food"
            | WasteSpecies -> "Waste"
            | ChiralSpecies m -> $"Chiral {{ left = {m.left.value}\n         right = {m.right.value} }}"


    /// TODO kk:20220320 - Use a local type until the decision is made whether or not to use type Substance.
    type SpeciesReactionNormalizedInfo =
        {
            inputNormalized : list<Species>
            outputNormalized : list<Species>
        }


    /// TODO kk:20220320 - Use a local type until the decision is made whether or not to use type Substance.
    type SpeciesReactionInfo =
        {
            input : list<Species * Multiplicity>
            output : list<Species * Multiplicity>
        }

        member this.normalized : SpeciesReactionNormalizedInfo =
            let normalize d =
                d
                |> List.map (fun (s, Multiplicity i) -> [ for _ in 0..(i-1) -> s ])
                |> List.concat
                |> List.sort

            {
                inputNormalized = this.input |> normalize
                outputNormalized = this.output |> normalize
            }


    /// What a reaction does, in words.
    type ReactionDescription =
        | ReactionDescription of string

        member this.value = let (ReactionDescription v) = this in v


    type ReactionRateInfo =
        {
            info : SpeciesReactionNormalizedInfo
            rate : ReactionRate
            description : ReactionDescription
        }
