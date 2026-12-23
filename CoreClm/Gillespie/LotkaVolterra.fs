namespace Gillespie

open Clm.Distributions
open Clm.Substances
open SsaPrimitives

module LotkaVolterra =

    let fox : Species = AnySpecies (SubstanceName "fox")
    let hare : Species = AnySpecies (SubstanceName "hare")


    type LotkaVolterraRateData =
        {
            haresMultiplyRate : ReactionRate // Hares multiply: dx / dt = a * x
            haresEatenRate : ReactionRate // Hares got eaten: dx / dt = -b * x * y
            foxesDieOffRate : ReactionRate // Foxes die off: dy / dt = -c * x
            foxesMultiplyRate : ReactionRate // Foxes multiply: dy / dt = d * x * y
            haresResurrectRate : ReactionRate // Hares resurrect: dx / dt = e
            foxesResurrectRate : ReactionRate // Foxes resurrect: dx / dt = f
            haresDieOffRate : ReactionRate // Hares die from overpopulation: dx / dt = -g * x * x
        }


    type LotkaVolterraInitData =
        {
            noOfHares : NoOfMolecules
            noOfFoxes : NoOfMolecules
        }


    type LotkaVolterraData =
        {
            t : SimulationTime
            foxes : NoOfMolecules
            hares : NoOfMolecules
            step : StepNumber
        }


    // https://en.wikipedia.org/wiki/Lotka%E2%80%93Volterra_equations
    let createReactions (d : LotkaVolterraRateData) : list<ReactionRateInfo> =
        [
            {
                description = ReactionDescription "Hares multiply: dx / dt = a * x"
                info =
                    {
                        input = [ hare, Multiplicity 1 ]
                        output = [ hare, Multiplicity 2 ]
                    }
                    |> _.normalized
                rate = d.haresMultiplyRate
            }

            {
                description = ReactionDescription "Hares got eaten: dx / dt = -b * x * y"
                info =
                    {
                        input = [ (hare, Multiplicity 1); (fox, Multiplicity 1) ]
                        output = [ (fox, Multiplicity 1) ]
                    }
                    |> _.normalized
                rate = d.haresEatenRate
            }

            {
                description = ReactionDescription "Hares resurrect: dx / dt = e"
                info =
                    {
                        input = []
                        output = [ hare, Multiplicity 1 ]
                    }
                    |> _.normalized
                rate = d.haresResurrectRate
            }

            {
                description = ReactionDescription "Hares die from overpopulation: dx / dt = -g * x * x"
                info =
                    {
                        input = [ hare, Multiplicity 2 ]
                        output = [ hare, Multiplicity 1 ]
                    }
                    |> _.normalized
                rate = d.haresDieOffRate
            }

            {
                description = ReactionDescription "Foxes multiply: dy / dt = d * x * y"
                info =
                    {
                        input = [ (fox, Multiplicity 1); (hare, Multiplicity 1) ]
                        output = [ (fox, Multiplicity 2); (hare, Multiplicity 1) ]
                    }
                    |> _.normalized
                rate = d.foxesMultiplyRate
            }

            {
                description = ReactionDescription "Foxes die off: dy / dt = -c * x"
                info =
                    {
                        input = [ fox, Multiplicity 1 ]
                        output = []
                    }
                    |> _.normalized
                rate = d.foxesDieOffRate
            }

            {
                description = ReactionDescription "Foxes resurrect: dx / dt = f"
                info =
                    {
                        input = []
                        output = [ fox, Multiplicity 1 ]
                    }
                    |> _.normalized
                rate = d.foxesResurrectRate
            }
        ]


    let createSpecies (d : LotkaVolterraInitData) : list<Species * NoOfMolecules> =
        [
            fox, d.noOfFoxes
            hare, d.noOfHares
        ]
