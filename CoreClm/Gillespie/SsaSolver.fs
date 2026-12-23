namespace Gillespie

//open Clm.Distributions
//open Clm.ReactionTypes
//open Clm.Substances

open Clm.Distributions
open SsaPrimitives

module SsaSolver =

    type SubstanceMap = Map<Species, NoOfMolecules>


    let createSubstanceMap (d : List<Species * NoOfMolecules>) : SubstanceMap = d |> Map.ofList
    let getValueOrDefault m e d = m |> Map.tryFind e |> Option.defaultValue d


    let getPropensity (i : ReactionRateInfo) (m : SubstanceMap) : Propensity =
        match i.info.inputNormalized with
        | [] -> i.rate.toPropensity
        | _ ->
            i.info.inputNormalized
            |> List.fold (fun acc e -> acc * double (m |> Map.tryFind e |> Option.defaultValue NoOfMolecules.zero).value) i.rate.value
            |> Propensity


    let evolveSubstances (m : SubstanceMap) (r : SpeciesReactionNormalizedInfo) : SubstanceMap =
        let remove (map : SubstanceMap) (e : Species) : SubstanceMap =
            match map |> Map.tryFind e with
            | Some v -> map |> Map.add e (v - (NoOfMolecules 1))
            | None -> failwith $"No substances of type {e.describe} are left. Cannot remove."

        let add (map : SubstanceMap) (e : Species) : SubstanceMap =
            match map |> Map.tryFind e with
            | Some v -> map |> Map.add e (v + (NoOfMolecules 1))
            | None -> map |> Map.add e (NoOfMolecules 1)

        let m1 = r.inputNormalized |> List.fold remove m
        let m2 = r.outputNormalized |> List.fold add m1
        m2


    /// See: http://web.math.princeton.edu/multiscale/elv05.pdf
    type StateVector =
        {
            state : SubstanceMap
            reactions : List<ReactionRateInfo>
            volume : SystemVolume
            time : SimulationTime
        }

        static member create (species : List<Species * NoOfMolecules>) (reactions : List<ReactionRateInfo>) : StateVector =
            {
                state = createSubstanceMap species
                reactions = reactions
                volume = SystemVolume.defaultValue
                time = SimulationTime.zero
            }

        member s.totalPropensity : Propensity =
            let a0 =
                s.reactions
                |> List.map (fun e -> (getPropensity e s.state).value)
                |> List.sum

            Propensity a0

        member s.getReactionRateInfo (r2a0 : Propensity) : ReactionRateInfo =
            let rec inner (sum : double) lst =
                match lst with
                | [] -> failwith "This must not happen because: 0 <= r2 < 1."
                | h :: t ->
                    let newSum = sum + (getPropensity h s.state).value

                    if newSum >= r2a0.value then h
                    else inner newSum t

            inner 0.0 s.reactions

        member s.evolve (g1 : unit -> UniformDraw) (g2 : unit -> UniformDraw) : StateVector =
            let r1 = (g1()).value % 1.0
            let r2 = (g2()).value % 1.0
            let a0 = s.totalPropensity

            if a0.value > 0.0
            then
                let deltaT = - (log r1) / (a0.value / s.volume.value) |> TimeStep
                let r2a0 = r2 * a0.value |> Propensity
                let r = s.getReactionRateInfo r2a0
//                printfn $"t = {s.time}, r1 = {r1}, r2 = {r2}, a0 = {a0}, r = {r.description}."

                { s with time = s.time + deltaT; state = evolveSubstances s.state r.info }
            else
                s
