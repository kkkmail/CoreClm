namespace ClmSys

/// Quantities of a CLM model that every tier above names.
/// The seed of a model run is Softellect.Math.Models.ModelSeed, its end time (tEnd) is EvolutionTime.
module ModelPrimitives =

    /// The value (ee1 - ee2) where both are EnantiomericExcess.
    type EeDiff =
        | EeDiff of double

        member this.value = let (EeDiff v) = this in v


    /// (L - R) / (L + R), on [-1, 1], or its absolute value or average where the name says so.
    type EnantiomericExcess =
        | EnantiomericExcess of double

        member this.value = let (EnantiomericExcess v) = this in v
        static member zero : EnantiomericExcess = EnantiomericExcess 0.0
        static member (-) (EnantiomericExcess a, EnantiomericExcess b) : EeDiff = (a - b) |> EeDiff


    /// y0: the total amount of matter a run starts with, counted in amino acids.
    type InitialConcentration =
        | InitialConcentration of decimal

        member this.value = let (InitialConcentration v) = this in v
        member this.toDouble : double = double this.value


    /// Whether a run starts with the abundant substance present.
    type AbundantUsage =
        | UseAbundant
        | IgnoreAbundant

        static member ofFlag (useAbundant : bool) : AbundantUsage =
            match useAbundant with
            | true -> UseAbundant
            | false -> IgnoreAbundant

        /// The UseAbundant column.
        member this.toDb : bool =
            match this with
            | UseAbundant -> true
            | IgnoreAbundant -> false


    type NumberOfSubstances =
        | NumberOfSubstances of int

        member this.value = let (NumberOfSubstances v) = this in v


    /// A number of reactions, of one kind or in all.
    type ReactionCount =
        | ReactionCount of int64

        member this.value = let (ReactionCount v) = this in v


    /// The free text a model or a set of default values is described by.
    type ModelDescription =
        | ModelDescription of string

        member this.value = let (ModelDescription v) = this in v
