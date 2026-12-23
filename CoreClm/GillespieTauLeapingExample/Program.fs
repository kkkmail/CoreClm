open System
open Plotly.NET

open Softellect.Sys.Core
open Clm.Distributions
open Clm.Substances
open Gillespie.SsaPrimitives
open Gillespie.TauLeaping2
open Gillespie.LotkaVolterra


let hareIndex = SubstanceIndex 0
let foxIndex = SubstanceIndex 1


let createLotkaVolterraSystem (rates : LotkaVolterraRateData) : SparseSystemState =
    {
        molecules = MoleculeCounts [| 1_000; 10 |]  // Initial counts: 1_000 hares, 10 foxes
        reactions =
            [
                { reactants = [{ index = hareIndex; count = Multiplicity 1 }]; products = [{ index = hareIndex; count = Multiplicity 2 }]; rateConstant = rates.haresMultiplyRate }
                { reactants = [{ index = hareIndex; count = Multiplicity 1 }; { index = foxIndex; count = Multiplicity 1 }]; products = [{ index = foxIndex; count = Multiplicity 1 }]; rateConstant = rates.haresEatenRate }
                { reactants = []; products = [{ index = hareIndex; count = Multiplicity 1 }]; rateConstant = rates.haresResurrectRate }
                { reactants = [{ index = hareIndex; count = Multiplicity 2 }]; products = [{ index = hareIndex; count = Multiplicity 1 }]; rateConstant = rates.haresDieOffRate }
                { reactants = [{ index = foxIndex; count = Multiplicity 1 }]; products = [{ index = foxIndex; count = Multiplicity 2 }]; rateConstant = rates.foxesMultiplyRate }
                { reactants = [{ index = foxIndex; count = Multiplicity 1 }]; products = []; rateConstant = rates.foxesDieOffRate }
                { reactants = []; products = [{ index = foxIndex; count = Multiplicity 1 }]; rateConstant = rates.foxesResurrectRate }
            ]
    }


// Define the rates for the Lotka-Volterra model
let rates =
    {
        haresMultiplyRate = ReactionRate 1.0
        haresEatenRate = ReactionRate 0.03
        foxesDieOffRate = ReactionRate 1.0
        foxesMultiplyRate = ReactionRate 0.01
        haresResurrectRate = ReactionRate 0.1
        foxesResurrectRate = ReactionRate 0.1
        haresDieOffRate = ReactionRate 0.000_1
    }

// Create the initial system state
let initialState = createLotkaVolterraSystem rates

let tau = TimeStep 10.0
let numSteps = NoOfSteps 1_000_000
//let numSteps = NoOfSteps 100

let getResults() = simulateSparseTauLeaping initialState tau numSteps

let results, elapsed = time getResults () |> (fun (r, t) -> r, SimulationRunTime t)
printfn $"Took: {elapsed.value}"


let data =
    results
    |> List.mapi (fun i state ->
        let step = StepNumber i

        {
            t = tau.timeAt step
            foxes = state.molecules.countOf foxIndex
            hares = state.molecules.countOf hareIndex
            step = step
        })

let foxChart = Chart.Line(data |> List.map (fun e -> e.t.value, float e.foxes.value), Name = "Foxes")
let hareChart = Chart.Line(data |> List.map (fun e -> e.t.value, float e.hares.value), Name = "Hares")

printfn "Plotting..."
foxChart |> Chart.show
hareChart |> Chart.show
