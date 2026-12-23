namespace FredholmSolver

open FSharp.Collections
open MathNet.Numerics.Distributions
open System
open Softellect.Math.Primitives
open Softellect.Sys.Primitives
open Softellect.Sys.Core

module Primitives =

    let private powers = [ ("K", 1_000L); ("M", 1_000_000L); ("G", 1_000_000_000L); ("T", 1_000_000_000_000L); ("P", 1_000_000_000_000_000L); ("E", 1_000_000_000_000_000_000L) ]


    /// A part of a model name: the digits of one parameter, or the letter in front of them.
    type ModelNamePart =
        | ModelNamePart of string

        member this.value = let (ModelNamePart v) = this in v

        static member create (actualValue : double) : ModelNamePart =
            let actualValDec = decimal actualValue
            let roundedActualVal = Decimal.Round(actualValDec, 10)

            // Local function to extract decimal part from a decimal number.
            let extractDecimalPart (decValue: decimal) =
                if decValue = 0.0M then "0"
                else
                    let str = string decValue
                    str.Split('.').[1]

            if roundedActualVal < 1.0M then extractDecimalPart roundedActualVal
            else
                // If actualValue is greater than or equal to 1.
                let wholePart = int roundedActualVal
                let decimalPartStr = extractDecimalPart (roundedActualVal - decimal wholePart)
                $"%d{wholePart}_%s{decimalPartStr}"
            |> ModelNamePart

        /// None when the parameter has its default value: a model name shows only what differs.
        static member tryCreate (defaultValue : double, actualValue : double) : ModelNamePart option =
            let epsilon = 1e-10M // tolerance for comparing decimals

            // Convert doubles to decimals and round to eliminate noise.
            let defaultValDec = decimal defaultValue
            let actualValDec = decimal actualValue
            let roundedActualVal = Decimal.Round(actualValDec, 10)

            // Check if the values are effectively the same.
            if Math.Abs (defaultValDec - roundedActualVal) < epsilon then None
            else ModelNamePart.create actualValue |> Some

        /// None when the parameter has its default value.
        static member tryCreate (defaultValue : int64, actualValue : int64) : ModelNamePart option =
            if defaultValue = actualValue then None
            else
                let suffix, power = powers |> List.find (fun (_, power) -> (actualValue / power) / 1000L = 0L)
                let adjustedValue = double actualValue / double power
                let formattedString = (ModelNamePart.create adjustedValue).value

                if formattedString.EndsWith("_0")
                then formattedString.Replace("_0", suffix)
                else formattedString.Replace("_", suffix)
                |> ModelNamePart
                |> Some

        /// None when all the parameters have their default values.
        static member tryCreate (defaultValues : double array, actualValues : double array) : ModelNamePart option =
            let separator = "#"
            let toPart (d : double) (a : double) = ModelNamePart.tryCreate (d, a)
            let toDigits (v : double) = (ModelNamePart.create v).value
            let pairOptionToStr (opt : ModelNamePart option) = opt |> Option.map _.value |> Option.defaultValue EmptyString
            let toCommonStr a b = Array.map2 toPart a b |> Array.map pairOptionToStr |> joinStrings "#"

            if defaultValues.Length = actualValues.Length then
                let pairedOptions = Array.map2 toPart defaultValues actualValues

                match pairedOptions |> Array.tryFindIndex (fun x -> x.IsSome) with
                | Some i ->
                    match i with
                    | 1 -> pairedOptions[1]
                    | _ -> Array.map pairOptionToStr pairedOptions |> joinStrings separator |> ModelNamePart |> Some
                | None -> None
            else if defaultValues.Length > actualValues.Length then
                let defaultValuesShort = defaultValues |> Array.take actualValues.Length
                let commonStr = toCommonStr defaultValuesShort actualValues
                let missingDefaults = defaultValues[actualValues.Length..] |> Array.map toDigits |> joinStrings "#"
                Some (ModelNamePart $"!{commonStr}{separator}{missingDefaults}")
            else
                let actualValuesShort = actualValues |> Array.take defaultValues.Length
                let commonStr = toCommonStr defaultValues actualValuesShort
                let extraActuals = actualValues[defaultValues.Length..] |> Array.map toDigits |> joinStrings "#"
                Some (ModelNamePart $"{commonStr}{separator}{extraActuals}")


    let bindPrefix (p : ModelNamePart) (v : ModelNamePart option) : ModelNamePart option =
        v |> Option.map (fun e -> ModelNamePart $"{p.value}{e.value}")


    /// Whether the rows of a matrix are evolved one after another or at the same time.
    type EvolutionParallelism =
        | EvolveSequentially
        | EvolveInParallel


    /// Encapsulation of a Poisson distribution sampler.
    /// It takes a value of lambda and returns next random number of events.
    type PoissonSingleSampler =
        | PoissonSingleSampler of (float -> int64)

        member inline private r.value = let (PoissonSingleSampler v) = r in v
        member r.nextPoisson lambda = r.value lambda

        /// One draw: raw numbers in and out, as the evolution loops hold them.
        static member sample (rnd : Random) (lambda : double) : int64 =
            if lambda <= 2e9 then
                // Use MathNet.Numerics.Distributions for small lambda
                try
                    int64 (Poisson.Sample(rnd, lambda))
                with e ->
                    failwith $"lambda: {lambda}, exception: {e}"
            else
                // Use Gaussian approximation for large lambda
                let mu = lambda
                let sigma = sqrt lambda
                let sample = Normal.Sample(rnd, mu, sigma)
                int64 (Math.Round(sample))

        static member create rnd = PoissonSingleSampler.sample rnd |> PoissonSingleSampler


    /// A number of samplers that can be used at the same time: one for each row of a matrix.
    type SamplerCount =
        | SamplerCount of int

        member this.value = let (SamplerCount v) = this in v


    /// Encapsulation of a Poisson distribution sampler factory suitable for both sequential and parallel code.
    type PoissonMultiSampler =
        {
            sampler : PoissonSingleSampler
            parallelSampler : PoissonSingleSampler[]
        }

        static member create (n : SamplerCount) (rnd : Random) =
            let r() = Random(rnd.Next())
            let sampler = PoissonSingleSampler.create (r())
            let parallelSampler = [| for _ in 0..(n.value - 1) -> PoissonSingleSampler.create (r()) |]
            {
                sampler = sampler
                parallelSampler = parallelSampler
            }


    type PoissonSampler =
        | SingleSampler of PoissonSingleSampler
        | MultiSampler of PoissonMultiSampler

        member p.sampler =
            match p with
            | SingleSampler s -> s
            | MultiSampler s -> s.sampler

        /// The sampler of a row of a matrix.
        member p.getSampler (i : GridIndex) : PoissonSingleSampler =
            match p with
            | SingleSampler s -> s
            | MultiSampler s -> s.parallelSampler[i.value]

        member p.length =
            match p with
            | SingleSampler _ -> 0
            | MultiSampler s -> s.parallelSampler.Length

        static member createMultiSampler (n : SamplerCount) (rnd : Random) : PoissonSampler = PoissonMultiSampler.create n rnd |> MultiSampler
        static member createSingleSampler rnd = PoissonSingleSampler.create rnd |> SingleSampler


    // Softellect.Math has this quantity as the generic ZeroThreshold<'T>, but ZeroThreshold<double> in a record field is a bare
    // number to ELEV008: its type carries no NumericCarrier mark. With the mark there, this type can go.
    /// A parameter to control when a value in a sparse array should be treated as exact zero (and ignored).
    type SparseZeroThreshold =
        | SparseZeroThreshold of double

        member r.value = let (SparseZeroThreshold v) = r in v
        static member defaultValue = SparseZeroThreshold 1.0e-05
