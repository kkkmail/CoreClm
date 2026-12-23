open System
open Plotly.NET

open Softellect.Sys.Core
open Clm.Distributions
open Gillespie.SsaPrimitives
open Gillespie.LotkaVolterra
open FredholmSolver.Primitives
open System.Diagnostics

//open Gillespie.SsaSolver
open Gillespie.SsaSolverMutable

/// How many numbers to draw from a Poisson distribution.
type PoissonSampleCount =
    | PoissonSampleCount of int

    member this.value = let (PoissonSampleCount v) = this in v


/// The expected number of events: lambda of a Poisson distribution.
type PoissonMean =
    | PoissonMean of double

    member this.value = let (PoissonMean v) = this in v


let noOfPoissonSamples = PoissonSampleCount 1_000_000
let lambda = PoissonMean 2.0e12
//let lambda = (float (Int32.MaxValue)) - 10.0 * (sqrt(float (Int32.MaxValue)))

printfn $"Sampling for lambda = {lambda.value} ..."
let rnd = new Random()
let sw = Stopwatch.StartNew()
let poissonSamples = [| for _ in 1 .. noOfPoissonSamples.value -> PoissonSingleSampler.sample rnd lambda.value |]
printfn $"Sampling {noOfPoissonSamples.value} one by one took: {sw.Elapsed.TotalSeconds} seconds."
printfn $"Average = {(poissonSamples |> Array.map float |> Array.average)}."

//sw.Restart()
//Poisson.Samples(x, lambda)
//printfn $"Sampling {noOfPoissonSamples} together took: {sw.Elapsed.TotalSeconds} seconds."
//printfn $"Average = {(x |> Array.map float |> Array.average)}."

let noOfSteps = NoOfSteps 1_000_000
//let noOfSteps = NoOfSteps 1_000
let noOfFoxes = NoOfMolecules 10
let noOfHares = NoOfMolecules 1_000

let populations =
    {
        noOfHares = NoOfMolecules 1_000
        noOfFoxes = NoOfMolecules 10
    }

let rates =
    {
        haresMultiplyRate = ReactionRate 1.0 // Hares multiply: dx / dt = a * x
        haresEatenRate = ReactionRate 0.03 // Hares got eaten: dx / dt = -b * x * y
        foxesDieOffRate = ReactionRate 1.0 // Foxes die off: dy / dt = -c * x
        foxesMultiplyRate = ReactionRate 0.01 // Foxes multiply: dy / dt = d * x * y
        haresResurrectRate = ReactionRate 0.1 // Hares resurrect: dx / dt = e
        foxesResurrectRate = ReactionRate 0.1 // Foxes resurrect: dx / dt = f
        haresDieOffRate = ReactionRate 0.000_1 // Hares die from overpopulation: dx / dt = -g * x * x
    }


let v0 = MutableStateVector.create (createSpecies populations) (createReactions rates)
let r1 = Random(1)
let r2 = Random(2)
let draw (r : Random) () : UniformDraw = r.NextDouble() |> UniformDraw


let steps = [ for i in 0..noOfSteps.value -> StepNumber i ]



let getData (i : StepNumber) (v : MutableStateVector) : LotkaVolterraData =
    {
        t = v.time
        foxes = getMutableValueOrDefault v.state fox NoOfMolecules.zero
        hares = getMutableValueOrDefault v.state hare NoOfMolecules.zero
        step = i
    }

//printfn $"v0: %A{v0}"
//let v1 = v0.evolve r1.NextDouble r2.NextDouble
//printfn $"v1: %A{v1}"

let evolve (i : StepNumber) (v : MutableStateVector) (data : list<LotkaVolterraData>) : MutableStateVector * list<LotkaVolterraData> =
    let vNew = v.evolve (draw r1) (draw r2)
//    printfn $"{i}, t: {vNew.time}, population: {vNew.state}"
    vNew, (getData i vNew) :: data

//steps
//|> List.fold (fun acc r -> evolve acc r) v0
//|> ignore


let getResults() =
    steps
    |> List.fold (fun (v, d) i -> evolve i v d) (v0, [])
    |> snd

let results, elapsed = time getResults () |> (fun (r, t) -> r, SimulationRunTime t)

printfn $"Took: {elapsed.value}"

let foxChart = Chart.Line(results |> List.map (fun e -> e.t.value, double e.foxes.value), Name = "Foxes")

let hareChart = Chart.Line(results |> List.map (fun e -> e.t.value, double e.hares.value), Name = "Hares")

printfn "Plotting..."
foxChart |> Chart.show
hareChart |> Chart.show
