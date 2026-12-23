namespace Gillespie

open System.Linq
open Clm.Distributions
open SsaPrimitives

module SsaSolverMutable =

    let toDictionary (xs:_ seq) (f:'s -> 'k) (g:'s -> 'v) = xs.ToDictionary(f, g)

    type MutableSubstanceMap = System.Collections.Generic.Dictionary<Species, NoOfMolecules>


    type System.Collections.Generic.Dictionary<'K, 'V>
        with
            member m.getValueOrDefault k d =
                match m.TryGetValue k with
                | true, v -> v
                | false, _ -> d


    let createMutableSubstanceMap (d : List<Species * NoOfMolecules>) : MutableSubstanceMap = toDictionary d fst snd
    let getMutableValueOrDefault (m : MutableSubstanceMap) (e : Species) (d : NoOfMolecules) : NoOfMolecules = m.getValueOrDefault e d


    let private getPropensity (i : ReactionRateInfo) (m : MutableSubstanceMap) : Propensity =
        match i.info.inputNormalized with
        | [] -> i.rate.toPropensity
        | _ ->
            i.info.inputNormalized
            |> List.map (fun e -> m.getValueOrDefault e NoOfMolecules.zero)
            |> List.map (fun e -> double e.value)
            |> List.fold (fun acc r -> acc * r) i.rate.value
            |> Propensity


    let private evolveSubstances (m : MutableSubstanceMap) (r : SpeciesReactionNormalizedInfo) : MutableSubstanceMap =
        let remove (map : MutableSubstanceMap) e =
            map[e] <- map[e] - NoOfMolecules.one
            map

        let add (map : MutableSubstanceMap) e =
            let v = m.getValueOrDefault e NoOfMolecules.zero
            m[e] <- v + NoOfMolecules.one
            map

        let m1 = r.inputNormalized |> List.fold remove m
        let m2 = r.outputNormalized |> List.fold add m1
        m2


    /// See: http://web.math.princeton.edu/multiscale/elv05.pdf
    type MutableStateVector =
        {
            state : MutableSubstanceMap
            reactions : List<ReactionRateInfo>
            volume : SystemVolume
            time : SimulationTime
        }

        static member create (species : List<Species * NoOfMolecules>) (reactions : List<ReactionRateInfo>) : MutableStateVector =
            {
                state = createMutableSubstanceMap species
                reactions = reactions
                volume = SystemVolume.defaultValue
                time = SimulationTime.zero
            }

        member s.totalPropensity : Propensity =
            let a0 =
                s.reactions
                |> List.map (fun e -> getPropensity e s.state)
                |> List.sum

            a0

        member s.getReactionRateInfo (r2a0 : Propensity) : ReactionRateInfo =
            let rec inner sum lst =
                match lst with
                | [] -> failwith "This must not happen because: 0 <= r2 < 1."
                | h :: t ->
                    let newSum = sum + (getPropensity h s.state)

                    if newSum.value >= r2a0.value then h
                    else inner newSum t

            inner Propensity.Zero s.reactions

        member s.evolve (g1 : unit -> UniformDraw) (g2 : unit -> UniformDraw) : MutableStateVector =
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
