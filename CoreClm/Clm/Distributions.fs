namespace Clm

open System
open Softellect.Sys
open Softellect.Math.Models
open ClmSys.ModelPrimitives
open ClmSys.DistributionData

// The distributions that we need fall into the following categories:
//     1. EE distributions. They must produce values on (-1, 1) and usually have mean of 0.
//     2. Unconditional rate distributions (RateDistribution). They must produce values on (0, infinity) with mean of 1.
//         This distribution is usually skewed toward 0.
//     3. Conditional rate distributions (RateDistribution).
//        They must produce values on (0, infinity) with mean of 1.
//        This distribution produces value near mean.
module Distributions =

    /// Why some records and unions of this assembly hold plain numbers and texts.
    [<Literal>]
    let GeneratedModelSource = "the generated model source, which the operator keeps out of the elevation rules, fills it with plain values"


    /// A value drawn from a distribution, or its mean or standard deviation, which are in the same units.
    [<Struct>]
    type DistributionValue =
        | DistributionValue of double

        member this.value = let (DistributionValue v) = this in v


    /// The probability that a three-point distribution gives 0. It gives -1 and 1 with equal probability: (1 - q) / 2.
    /// If q <= 0 then it becomes a BiDelta distribution.
    /// If q > = 1 then it becomes a Delta distribution.
    type ZeroProbability =
        | ZeroProbability of double

        member this.value = let (ZeroProbability v) = this in v


    /// A number drawn uniformly on [0, 1), and what each distribution makes of it.
    [<Struct>]
    type UniformDraw =
        | UniformDraw of double

        member this.value = let (UniformDraw v) = this in v

        /// Generates only 0.
        member _.toDelta : DistributionValue = DistributionValue 0.0

        /// Generates only -1 and 1 with equal probability.
        member this.toBiDelta : DistributionValue = (if this.value < 0.5 then -1.0 else 1.0) |> DistributionValue

        member this.toTriDelta (q : ZeroProbability) : DistributionValue =
            let v = this.value

            match q.value with
            | x when x >= 1.0 -> this.toDelta
            | x when x <= 0.0 -> this.toBiDelta
            | x when ((1.0 - x) / 2.0) < v && v < ((1.0 + x) / 2.0) -> this.toDelta
            | _ -> this.toBiDelta

        /// Generates values on (-1, 1).
        member this.toUniform : DistributionValue = 2.0 * (this.value - 0.5) |> DistributionValue

        /// Generates values on (0, 3) with mean 1.
        member this.toTriangular : DistributionValue = 3.0 * (1.0 - sqrt(1.0 - this.value)) |> DistributionValue

        /// Generates values on (-1, 1) with max / mean at 0.
        member this.toSymmetricTriangular : DistributionValue =
            let v = this.value
            (if v < 0.5 then -1.0 + sqrt(2.0 * v) else 1.0 - sqrt(2.0 * (1.0 - v))) |> DistributionValue


    /// https://en.wikipedia.org/wiki/Marsaglia_polar_method
    let getGaussian (r : unit -> UniformDraw) (mean : DistributionValue) (stdDev : DistributionValue) : DistributionValue =
        let rec getS () =
            let u = r().value * 2.0 - 1.0
            let v = r().value * 2.0 - 1.0
            let s = u * u + v * v

            if s > 0.0 && s < 1.0 then (s, u)
            else getS ()

        let (s, u) = getS ()
        let mul = -2.0 * (log s) / s |> sqrt
        mean.value + stdDev.value * u * mul |> DistributionValue


    type ReactionRate =
        | ReactionRate of double

        member r.value = let (ReactionRate v) = r in v

        /// A reaction with a given rate is a unit value scaled by that rate.
        member r.toRateScale : RateScale = RateScale r.value


    [<Literal>]
    let DistributionTypeName = "DistributionType"

    [<Literal>]
    let DeltaName = "Delta"

    [<Literal>]
    let BiDeltaName = "BiDelta"

    [<Literal>]
    let TriDeltaName = "TriDeltaName"

    [<Literal>]
    let UniformName = "Uniform"

    [<Literal>]
    let TriangularName = "Triangular"

    [<Literal>]
    let SymmetricTriangularName = "SymmetricTriangular"


    [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>]
    type DistributionType =
        | Delta
        | BiDelta
        | TriDelta of double
        | Uniform
        | Triangular
        | SymmetricTriangular

        member d.transform (v : UniformDraw) : DistributionValue =
            match d with
            | Delta -> v.toDelta
            | BiDelta -> v.toBiDelta
            | TriDelta q ->
                let zeroProbability = ZeroProbability q
                v.toTriDelta zeroProbability
            | Uniform -> v.toUniform
            | Triangular -> v.toTriangular
            | SymmetricTriangular -> v.toSymmetricTriangular

        member d.mean : DistributionValue =
            match d with
            | Delta -> 0.0
            | BiDelta -> 0.0
            | TriDelta _ -> 0.0
            | Uniform -> 0.0
            | Triangular -> 1.0
            | SymmetricTriangular -> 0.0
            |> DistributionValue

        member d.stdDev : DistributionValue =
            match d with
            | Delta -> 0.0
            | BiDelta -> 1.0 / 2.0 |> sqrt
            | TriDelta q -> (1.0 - q) |> sqrt
            | Uniform -> 1.0 / 3.0 |> sqrt
            | Triangular -> 1.0 / 2.0 |> sqrt
            | SymmetricTriangular -> 1.0 / 6.0 |> sqrt
            |> DistributionValue


    /// The typed readers of this and the other such records are methods, because Json.NET would store a property beside the fields.
    type DistributionParams =
        {
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] threshold : double option
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] scale : double option
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelSource)>] shift : double option
        }

        member p.thresholdOpt() : DistributionThreshold option = p.threshold |> Option.map DistributionThreshold
        member p.scaleOpt() : DistributionScale option = p.scale |> Option.map DistributionScale
        member p.shiftOpt() : DistributionShift option = p.shift |> Option.map DistributionShift

        static member defaultValue =
            {
                threshold = None
                scale = None
                shift = None
            }

        static member create (threshold : DistributionThreshold option) (scale : DistributionScale option) (shift : DistributionShift option) =
            {
                threshold = threshold |> Option.map _.value
                scale = scale |> Option.map _.value
                shift = shift |> Option.map _.value
            }


    type DistributionParamsWithType =
        {
            distributionType : DistributionType
            distributionParams : DistributionParams
        }


    /// A non-negative random integer.
    type RandomInteger =
        | RandomInteger of int

        member this.value = let (RandomInteger v) = this in v


    /// How many elements a draw chooses from.
    type ChoiceCount =
        | ChoiceCount of int

        member this.value = let (ChoiceCount v) = this in v


    /// The zero-based index of the element that a draw chose.
    [<Struct>]
    type ChoiceIndex =
        | ChoiceIndex of int

        member this.value = let (ChoiceIndex v) = this in v


    type RandomValueGetter =
        {
            seed : ModelSeed
            next : unit -> RandomInteger
            nextN : ChoiceCount -> ChoiceIndex
            nextDouble : unit -> UniformDraw
        }

        /// Returns true when rnd returns a value greater or equal than 0.5.
        member rnd.nextBool() = rnd.nextDouble().value >= 0.5

        /// Returns 0 all the time.
        static member zero =
            {
                seed = ModelSeed 0
                next = fun () -> RandomInteger 0
                nextN = fun _ -> ChoiceIndex 0
                nextDouble = fun () -> UniformDraw 0.0
            }

        static member create (so : ModelSeed option) : RandomValueGetter =
            let seed =
                match so with
                | Some s -> s
                | None -> Random().Next() |> ModelSeed

            let rnd = Random(seed.value)

            {
                seed = seed
                next =
                    fun () ->
                        let v = rnd.Next() |> RandomInteger
//                        printfn $"RandomValueGetter.next = {v}"
                        v

                nextN =
                    fun (ChoiceCount n) ->
                        let v = rnd.Next n |> ChoiceIndex
//                        printfn $"RandomValueGetter.nextN {n} = {v}"
                        v

                nextDouble =
                    fun () ->
                        let v = rnd.NextDouble() |> UniformDraw
//                        printfn $"RandomValueGetter.nextDouble = {v}"
                        v
            }

        static member create() = RandomValueGetter.create None


    type SuccessNumberType =
        | RandomValueBased
        | ThresholdBased


    /// Generates number of successes using either:
    ///    1. Given distribution (RandomValueGetter).
    ///    2. Value of threshold parameter of distribution.
    type SuccessNumberGetter =
        | RandomValueGetterBased of RandomValueGetter
        | ThresholdValueBased of RandomValueGetter

        member this.randomValueGetter =
            match this with | RandomValueGetterBased r | ThresholdValueBased r -> r

        override this.ToString() =
            match this with
            | RandomValueGetterBased v -> $"{nameof(RandomValueGetterBased)}, seed = {v.seed.value}"
            | ThresholdValueBased v -> $"{nameof(ThresholdValueBased)}, seed = {v.seed.value}"


    /// Whether a draw gives a value at all: the threshold of a distribution decides.
    type ValueAvailability =
        | ValueDefined
        | ValueUndefined


    /// How many tries of a number of tries give a value.
    type SuccessNumber =
        | SuccessNumber of int

        member this.value = let (SuccessNumber v) = this in v


    /// First scale, then shift. This is more convenient here than the other way around.
    type Distribution =
        | Distribution of DistributionParamsWithType

        member this.value = let (Distribution v) = this in v

        member d.isDefined (rnd : RandomValueGetter) : ValueAvailability =
            match d.value.distributionParams.thresholdOpt() with
            | Some t ->
                match rnd.nextDouble().value < t.value with
                | true -> ValueDefined
                | false -> ValueUndefined
            | None -> ValueDefined

        member private d.scale (x : DistributionValue) : DistributionValue =
            let scale =
                match d.value.distributionParams.scaleOpt() with
                | Some s -> s.value
                | None -> 1.0

            x.value * scale |> DistributionValue

        member private d.shift (x : DistributionValue) : DistributionValue =
            let shift =
                match d.value.distributionParams.shiftOpt() with
                | Some s -> s.value
                | None -> 0.0

            x.value + shift |> DistributionValue

        member private d.scaleShift (x : DistributionValue) : DistributionValue = x |> d.scale |> d.shift

        member d.distributionParams = d.value.distributionParams
        member d.nextDouble (rnd : RandomValueGetter) : DistributionValue = rnd.nextDouble() |> d.value.distributionType.transform |> d.scaleShift

        member d.mean : DistributionValue = d.value.distributionType.mean |> d.scaleShift
        member d.stdDev : DistributionValue = d.value.distributionType.stdDev |> d.scale

        member d.nextDoubleOpt (rnd : RandomValueGetter) : DistributionValue option =
            match d.isDefined rnd with
            | ValueDefined -> d.nextDouble rnd |> Some
            | ValueUndefined -> None

        member d.createScaled (newScale : DistributionScale option) = { d.value with distributionParams = { d.value.distributionParams with scale = newScale |> Option.map _.value } } |> Distribution
        member d.createShifted (newShift : DistributionShift option) = { d.value with distributionParams = { d.distributionParams with shift = newShift |> Option.map _.value } } |> Distribution
        member d.createThresholded (newThreshold : DistributionThreshold option) = { d.value with distributionParams = { d.distributionParams with threshold = newThreshold |> Option.map _.value } } |> Distribution
        member _.next (rnd : RandomValueGetter) : RandomInteger = rnd.next()
        member _.nextN (rnd : RandomValueGetter) (n : ChoiceCount) : ChoiceIndex = rnd.nextN n

        member d.successNumber (s : SuccessNumberGetter) (noOfTries : ReactionCount) : SuccessNumber =
            match d.value.distributionParams.thresholdOpt() with
            | Some (DistributionThreshold p) ->
                let mean = 1.0
                let m = (mean * p) * (double noOfTries.value) |> DistributionValue

                let (DistributionValue sn) =
                    match s with
                        | RandomValueGetterBased rnd ->
                            let stdDev = 0.0
                            let st = (stdDev * stdDev + p * (1.0 - p) * mean * mean) * (double noOfTries.value) |> sqrt |> DistributionValue
                            getGaussian rnd.nextDouble m st
                        | ThresholdValueBased _ -> m
//                printfn "Distribution.successNumber: noOfTries = %A, p = %A, m = %A, s = %A, sn = %A" noOfTries p m (s.ToString()) sn
                min (max 0L (int64 sn)) noOfTries.value |> int
            | None -> noOfTries.value |> int
            |> SuccessNumber

        member d.thresholdValue : DistributionThreshold =
            match d.value.distributionParams.thresholdOpt() with
            | Some p -> p
            | None -> DistributionThreshold 1.0

        static member createDelta p = { distributionType = Delta; distributionParams = p } |> Distribution
        static member createBiDelta p = { distributionType = BiDelta; distributionParams = p } |> Distribution
        static member createTriDelta (q : ZeroProbability) p = { distributionType = TriDelta q.value; distributionParams = p } |> Distribution
        static member createUniform p = { distributionType = Uniform; distributionParams = p } |> Distribution
        static member createTriangular p = { distributionType = Triangular; distributionParams = p } |> Distribution
        static member createSymmetricTriangular p = { distributionType = SymmetricTriangular; distributionParams = p } |> Distribution


    /// EE distributions. They are specially formatted distributions to return values only between [-1 and 1].
    type EeDistribution =
        | EeDistribution of Distribution

        member eed.nextDouble (rnd : RandomValueGetter) : EnantiomericExcess =
            let (EeDistribution d) = eed
            max (min (d.nextDouble rnd).value 1.0) (-1.0) |> EnantiomericExcess

        static member createSymmetricTriangular() =
            Distribution.createSymmetricTriangular (DistributionParams.create None None None) |> EeDistribution

        static member createBiDelta (scale : DistributionScale option) =
            Distribution.createBiDelta (DistributionParams.create None scale None) |> EeDistribution

        static member createTriDelta (q : ZeroProbability) (scale : DistributionScale option) =
            Distribution.createTriDelta q (DistributionParams.create None scale None) |> EeDistribution

        static member private getMeanAndWidth (mean : EnantiomericExcess) : DistributionShift * DistributionScale option =
            match mean.value with
            | x when x <= -1.0 -> DistributionShift -1.0, None
            | x when -1.0 < x && x < 1.0 -> DistributionShift x, min (1.0 - x) (x + 1.0) |> DistributionScale |> Some
            | x when x >= 1.0 -> DistributionShift 1.0, None
            | _ -> DistributionShift 0.0, DistributionScale 1.0 |> Some

        static member private createCenteredDelta (mean : EnantiomericExcess) =
            let m, _ = EeDistribution.getMeanAndWidth mean
            Distribution.createDelta (DistributionParams.create None None (Some m)) |> EeDistribution

        static member private createCentered (mean : EnantiomericExcess) =
            let m, w = EeDistribution.getMeanAndWidth mean

            match w with
            | Some s -> Distribution.createSymmetricTriangular (DistributionParams.create None (Some s) (Some m)) |> EeDistribution
            | None -> EeDistribution.createCenteredDelta mean

        static member getDeltaEeDistrOpt (rate : ReactionRate option) (rateEnant : ReactionRate option) =
            match rate, rateEnant with
            | Some (ReactionRate r), Some (ReactionRate re) -> (r - re) / (r + re) |> EnantiomericExcess |> EeDistribution.createCenteredDelta |> Some
            | _ -> None

        static member getCenteredEeDistrOpt (rate : ReactionRate option) (rateEnant : ReactionRate option) =
            match rate, rateEnant with
            | Some (ReactionRate r), Some (ReactionRate re) -> (r - re) / (r + re) |> EnantiomericExcess |> EeDistribution.createCentered |> Some
            | _ -> None

        static member getDefaultEeDistrOpt = EeDistribution.getCenteredEeDistrOpt


    type EeDistributionGetter =
        | NoneEeGetter
        | DeltaEeDistributionGetter
        | CenteredEeDistributionGetter

        member ee.getDistr =
            match ee with
            | NoneEeGetter -> (fun _ _ -> None)
            | DeltaEeDistributionGetter -> EeDistribution.getDeltaEeDistrOpt
            | CenteredEeDistributionGetter -> EeDistribution.getCenteredEeDistrOpt


    /// Distribution of rate multipliers for catalytic reactions.
    type RateMultiplierDistribution =
        | NoneRateMult
        | RateMultDistr of Distribution

        static member private normalize (d : DistributionValue option) : RateMultiplier option =
            d |> Option.bind (fun e -> max e.value 0.0 |> RateMultiplier |> Some)

        member this.value =
            match this with
            | NoneRateMult -> None
            | RateMultDistr d -> Some d

        member this.nextDoubleOpt (rnd : RandomValueGetter) : RateMultiplier option =
            match this with
            | NoneRateMult -> None
            | RateMultDistr d -> d.nextDoubleOpt rnd |> RateMultiplierDistribution.normalize

        member this.nextDouble (rnd : RandomValueGetter) : RateMultiplier option =
            match this with
            | NoneRateMult -> None
            | RateMultDistr d -> d.nextDouble rnd |> Some |> RateMultiplierDistribution.normalize

        static member createNone = NoneRateMult

        static member createDelta (threshold : DistributionThreshold option) (rate : RateMultiplier) =
            Distribution.createDelta (DistributionParams.create threshold None (Some rate.toDistributionShift)) |> RateMultDistr

        static member createTriangular (threshold : DistributionThreshold option) (rate : RateMultiplier) =
            Distribution.createTriangular (DistributionParams.create threshold (Some rate.toDistributionScale) None) |> RateMultDistr

        static member createSymmetricTriangular (threshold : DistributionThreshold option) (rate : RateMultiplier) =
            Distribution.createSymmetricTriangular (DistributionParams.create threshold (Some rate.toDistributionScale) (Some rate.toDistributionShift)) |> RateMultDistr


    type RateMultiplierDistributionGetter =
        | NoneRateMultDistrGetter
        | DeltaRateMultDistrGetter
        | TriangularRateMultDistrGetter
        | SymmetricTriangularRateMultDistrGetter

        member this.getDistr (threshold : DistributionThreshold option) (rate : RateMultiplier) : RateMultiplierDistribution =
            match this with
            | NoneRateMultDistrGetter -> RateMultiplierDistribution.createNone
            | DeltaRateMultDistrGetter -> RateMultiplierDistribution.createDelta threshold rate
            | TriangularRateMultDistrGetter -> RateMultiplierDistribution.createTriangular threshold rate
            | SymmetricTriangularRateMultDistrGetter -> RateMultiplierDistribution.createSymmetricTriangular threshold rate
