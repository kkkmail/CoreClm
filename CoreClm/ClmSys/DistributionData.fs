namespace ClmSys

module DistributionData =

    /// The probability that a draw gives a value at all, on [0, 1]. A distribution without one always gives a value.
    type DistributionThreshold =
        | DistributionThreshold of double

        member this.value = let (DistributionThreshold v) = this in v


    /// What a drawn value is multiplied by, before the shift.
    type DistributionScale =
        | DistributionScale of double

        member this.value = let (DistributionScale v) = this in v


    /// What is added to a drawn value, after the scale.
    type DistributionShift =
        | DistributionShift of double

        member this.value = let (DistributionShift v) = this in v


    /// A unitless factor of a reaction rate, drawn or given.
    [<Struct>]
    type RateMultiplier =
        | RateMultiplier of double

        member this.value = let (RateMultiplier v) = this in v

        /// A distribution of multipliers with this mean is a unit distribution scaled by it.
        member this.toDistributionScale : DistributionScale = DistributionScale this.value

        /// A distribution of multipliers centered at this value is shifted by it.
        member this.toDistributionShift : DistributionShift = DistributionShift this.value


    /// The rate that a drawn unitless value is multiplied by: forwardScale and backwardScale of the random parameters.
    type RateScale =
        | RateScale of double

        member this.value = let (RateScale v) = this in v


    /// Describes how to resolve collisions when sampling from a large set of elements.
    ///     1. NoCollisionResolution - just sample from the distribution.
    ///     2. ExcludeDuplicates - make sure that there are no duplicates in the sample.
    type CollisionResolutionType =
        | NoCollisionResolution
        | ExcludeDuplicates

        /// Reads the case name that a serialize() text carries.
        static member tryCreate (s : string) : CollisionResolutionType option =
            match s with
            | nameof(NoCollisionResolution) -> Some NoCollisionResolution
            | nameof(ExcludeDuplicates) -> Some ExcludeDuplicates
            | _ -> None
