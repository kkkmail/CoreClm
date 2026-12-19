// Writes real CLM reaction sets to JSON, so that the soup test works on what CLM itself generates and not on an imitation.
// It uses the built CLM assemblies (Release x64) and repeats the few lines of ClmModel that choose the reactions, because ClmModel rebuilds the list of substances for every seed.
// Usage: dotnet fsi --optimize+ export_sets.fsx <output folder> <n> <m> <first seed> <seeds> <default id> [<default id> ...]
// For the first seed of every default id it also writes <id>_<seed>.check: a random point x and CLM's own derivative there (doubles, x first), for check_export.py.
#I "../../../../../CoreClm/ClmGenerator/bin/x64/Release/net10.0"
#r "../../../../../CoreClm/ClmDefaults/bin/x64/Release/net10.0/Softellect.Sys.dll"
#r "../../../../../CoreClm/ClmDefaults/bin/x64/Release/net10.0/Softellect.DistributedProcessing.Core.dll"
#r "Primitives.dll"
#r "ClmSys.dll"
#r "Clm.dll"
#r "ClmImpure.dll"
#r "ClmGenerator.dll"

open System
open System.IO
open System.Text
open Clm.Distributions
open Clm.Substances
open Clm.ReactionTypes
open Clm.Reactions
open Clm.ReactionRatesBase
open Clm.ReactionRates
open Clm.CalculationData
open Clm.Generator.ClmModelData
open ClmImpure.RateProvider
open ClmSys.ModelData
open ClmSys.ContGenPrimitives

let args = fsi.CommandLineArgs |> Array.skip 1
let folder, n, m, seed0, seeds = args.[0], int args.[1], int args.[2], int args.[3], int args.[4]
let ids = args |> Array.skip 5 |> Array.map int64
let out = Console.Out
let quiet f = Console.SetOut TextWriter.Null; (try f () finally Console.SetOut out)   // the generator prints a lot

// ClmDefaults refers to the database project, and with it to the SQL type provider, which a script cannot load. Only the values are needed, so it is opened by reflection; no database is touched.
let defaults =
    let dir = Path.GetFullPath (Path.Combine (__SOURCE_DIRECTORY__, "../../../../../CoreClm/ClmDefaults/bin/x64/Release/net10.0"))
    let t = (Reflection.Assembly.LoadFrom (Path.Combine (dir, "ClmDefaults.dll"))).GetType "ClmDefaults.AllDefaults"
    quiet (fun () -> t.GetProperty("defaultValues").GetValue null :?> Map<ClmDefaultValueId, Clm.ModelParams.ClmDefaultValue>)

let si =
    {
        maxPeptideLength = (MaxPeptideLength.tryCreate m).Value
        numberOfAminoAcids = (NumberOfAminoAcids.tryCreate n).Value
        sedDirInfo = SedDirInfo.defaultValue
    }
    |> SubstInfo.create

let f (x : float) = x.ToString("R", Globalization.CultureInfo.InvariantCulture)
let rate r = match r with | Some (ReactionRate v) -> f v | None -> "null"
let side (l : list<Substance * int>) = l |> List.collect (fun (s, k) -> List.replicate k ("\"" + s.name + "\"")) |> String.concat ","

for id in ids do
    let d = defaults.[ClmDefaultValueId id]
    for seed in seed0 .. seed0 + seeds - 1 do
        let reactions =
            quiet (fun () ->
                let rnd = RandomValueGetter.create (Some seed)
                let rp = ReactionRateProvider (d.defaultRateParams, si, AllRateData)
                let g = RateGenerationData.create rnd RandomChoice rp si d.defaultRateParams.successNumberType CollisionData.defaultValue
                ReactionName.all |> List.collect (g.getReactions rnd rp) |> List.distinct)
        // Plain ligation is the same for every pair of chains, so it is written as one pair of rates and a count.
        let lig, other = reactions |> List.partition (fun r -> r.name = LigationName)
        let ligRates = lig |> List.map (fun r -> r.forwardRate, r.backwardRate) |> List.distinct
        if ligRates.Length > 1 then failwith $"{id}: ligation rates differ between pairs"
        let b = StringBuilder()
        let add (s : string) = b.Append s |> ignore
        add $"{{\"id\":{id},\"seed\":{seed},\"n\":{n},\"m\":{m},\"substances\":{si.allSubst.Length},\"ligations\":{lig.Length},"
        (match ligRates with
         | [ (a, c) ] -> add $"\"ligation\":[{rate a},{rate c}],"
         | _ -> add "\"ligation\":null,")
        add "\"reactions\":[\n"
        other
        |> List.map (fun r -> $"[\"{r.name.name}\",[{side r.reaction.info.input}],[{side r.reaction.info.output}],{rate r.forwardRate},{rate r.backwardRate}]")
        |> String.concat ",\n"
        |> add
        add "]}\n"
        File.WriteAllText (Path.Combine (folder, $"{id}_{seed}.json"), b.ToString())
        if seed = seed0 then
            let rnd = Random 1
            let x = si.allSubst |> List.map (fun _ -> rnd.NextDouble()) |> Array.ofList
            let y = (ModelCalculationData.create si reactions).getDerivative x
            use w = new BinaryWriter (File.Create (Path.Combine (folder, $"{id}_{seed}.check")))
            Array.iter (fun (v : float) -> w.Write v) x
            Array.iter (fun (v : float) -> w.Write v) y
            let names = Path.Combine (folder, $"names_{n}_{m}.txt")
            if not (File.Exists names) then File.WriteAllLines (names, si.allSubst |> List.map (fun s -> s.name))
        printfn $"{id} seed {seed}: {reactions.Length} reactions, {other.Length} besides plain ligation"
