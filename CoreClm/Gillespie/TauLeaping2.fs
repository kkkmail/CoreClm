namespace Gillespie

open Clm.Distributions
open Clm.Substances
open SsaPrimitives

module TauLeaping2 =

    /// Represents the count of a specific molecule species in a reaction.
    /// - index: Index of the molecule in the system.
    /// - count: Count of molecules of this species in the reaction.
    type ReactionParticipant =
        {
            index : SubstanceIndex
            count : Multiplicity
        }


    /// Represents the structure of a chemical reaction.
    /// - reactants: A list of molecule counts representing reactants in the reaction.
    /// - products: A list of molecule counts representing products of the reaction.
    /// - rateConstant: The rate constant of the reaction.
    type SparseTauLeapingReaction =
        {
            reactants : ReactionParticipant list
            products : ReactionParticipant list
            rateConstant : ReactionRate
        }


    /// Represents the state of the chemical system.
    /// - molecules: An array where each int value represents the count of molecules of a particular species in the system.
    /// - reactions: A list of reactions that can occur in the system.
    type SparseSystemState =
        {
            molecules : MoleculeCounts
            reactions : SparseTauLeapingReaction list
        }


    /// Calculates the propensity of a given reaction based on the current molecule counts.
    let private getPropensity (reaction : SparseTauLeapingReaction) (molecules : MoleculeCounts) : Propensity =
        match reaction.reactants with
        | [] -> reaction.rateConstant.toPropensity  // If there are no reactants, return just the rate constant
        | _ ->
            reaction.reactants
            |> List.map (fun r -> (float molecules.value.[r.index.value]) ** (float r.count.value))
            |> List.reduce (*)
            |> (*) reaction.rateConstant.value
            |> Propensity


    //let tauLeapingStep (state: SystemState) tau =
    //    // Calculate propensities for all reactions
    //    let propensities = state.reactions |> List.map (fun r -> getPropensity r state.molecules)
    
    //    // Calculate the number of times each reaction fires
    //    let numFirings = propensities |> List.map (fun a -> a * tau |> round |> int)

    //    // Update molecule counts
    //    let updatedMolecules = Array.copy state.molecules

    //    state.reactions |> List.iteri (fun i reaction ->
    //        reaction.reactants |> List.iter (fun r -> updatedMolecules.[r.index] <- updatedMolecules.[r.index] - r.count * numFirings.[i])
    //        reaction.products |> List.iter (fun p -> updatedMolecules.[p.index] <- updatedMolecules.[p.index] + p.count * numFirings.[i]))

    //    { molecules = updatedMolecules; reactions = state.reactions }

    let private tauLeapingStep (state : SparseSystemState) (tau : TimeStep) : SparseSystemState =
        // Calculate propensities for all reactions
        let propensities = state.reactions |> List.map (fun r -> getPropensity r state.molecules)
    
        // Calculate the number of times each reaction fires
        let numFirings = propensities |> List.map (fun a -> a.value * tau.value |> round |> int)

        // Update molecule counts
        let updatedMolecules = Array.copy state.molecules.value

        state.reactions |> List.iteri (fun i reaction ->
            reaction.reactants |> List.iter (fun r -> updatedMolecules.[r.index.value] <- updatedMolecules.[r.index.value] - r.count.value * numFirings.[i])
            reaction.products |> List.iter (fun p -> updatedMolecules.[p.index.value] <- updatedMolecules.[p.index.value] + p.count.value * numFirings.[i]))

        // Check and correct negative counts
        for i in 0 .. updatedMolecules.Length - 1 do
            if updatedMolecules.[i] < 0 then updatedMolecules.[i] <- 0

        { molecules = MoleculeCounts updatedMolecules; reactions = state.reactions }


    //let simulateTauLeaping (initialState: SystemState) tau numSteps =
    //    let rec simulate state n =
    //        if n = 0 then [state]
    //        else state :: (simulate (tauLeapingStep state tau) (n - 1))
    //    simulate initialState numSteps

    let simulateSparseTauLeaping (initialState : SparseSystemState) (tau : TimeStep) (numSteps : NoOfSteps) : SparseSystemState list =
        let mutable results = [initialState]
        let mutable currentState = initialState
        for i in 1..numSteps.value do
            currentState <- tauLeapingStep currentState tau
            results <- currentState :: results
        List.rev results



