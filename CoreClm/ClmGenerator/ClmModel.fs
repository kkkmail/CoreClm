namespace Clm.Generator

open System
open System.IO
open FSharp.Collections

open Clm.Distributions
open Clm.Substances
open Clm.Reactions
open Clm.ReactionTypes
open Clm.ReactionRatesBase
open Clm.ReactionRates
open Clm.ModelParams
//open Primitives.GeneralData
open Clm.CalculationData
open Clm.Generator.FSharpCodeExt
open Clm.Generator.ClmModelData
open ClmImpure.RateProvider
open ClmSys.ContGenPrimitives
open ClmSys.GeneralErrors
open ClmSys.ClmErrors
open ClmSys.ModelPrimitives
open Softellect.Sys.Primitives
open Softellect.Sys.Errors

module ClmModel =

    type ClmModel (modelParams : ModelGenerationParams, modelDataId : ModelDataId, clmTaskId : ClmTaskId) =
        let rnd = RandomValueGetter.create modelParams.seedValue
        let generationType = RandomChoice
        let reactionShift = modelParams.updateFuncType.reactionShift
        let seedValue = rnd.seed

        let rrp =
            {
                rateParams = modelParams.reactionRateModelParams
                successNumberType = modelParams.successNumberType
            }

        let si =
            {
                maxPeptideLength = modelParams.taskDetails.maxPeptideLength
                numberOfAminoAcids = modelParams.taskDetails.numberOfAminoAcids
                sedDirInfo = SedDirInfo.defaultValue
            }
            |> SubstInfo.create

        let rateProvider = ReactionRateProvider (rrp, si, modelParams.dictionaryUpdateType)
        let bf = RateGenerationData.create rnd generationType rateProvider si modelParams.successNumberType modelParams.collisionData

        let numberOfSubstances = NumberOfSubstances si.allSubst.Length

        let modelInfo =
            {
                versionNumber = modelParams.versionNumber.value
                modelDataId = modelDataId
                numberOfSubstances = numberOfSubstances.value
                numberOfAminoAcids = modelParams.taskDetails.numberOfAminoAcids
                maxPeptideLength = modelParams.taskDetails.maxPeptideLength
                seedValue = seedValue.value
                clmDefaultValueId = modelParams.taskDetails.clmDefaultValueId
                description = modelParams.description |> Option.map _.value
            }

        let noOfRawReactions n = bf.noOfRawReactions n
        let getReactions n = bf.getReactions rnd rateProvider n

        let allReac =
            ReactionName.all
            |> List.map (fun e -> getReactions e)
            |> List.concat
            |> List.distinct

        let noOfReactions =
            allReac
            |> List.groupBy (fun r -> r.name)
            |> List.map (fun (n, l) -> (n, int64 l.Length |> ReactionCount))

        let kW = (SedimentationAllReaction |> SedimentationAll |> rateProvider.getRates generationType rnd).forwardRate

        let allReacMap =
            allReac
            |> List.map (fun e -> e, e.fullName)
            |> Map.ofList

        let substToString s = si.allNamesMap.[s].value
        let reactToString r = allReacMap.[r]
        let lstToString (l : list<Substance * Multiplicity>) =
            l
            |> List.map (fun (s, Multiplicity n) -> (if n = 1 then "" else n.ToString() + " ") + (substToString s))
            |> String.concat " + "

        let xName = "x"
        let xSumName = "xSum"
        let xSumNameN = "xSumN"
        let xSumSquaredNameN = "xSumSquaredN"
        let dName = "d"

        let coeffSedAllName = "kW"

        let indexToString (s : Substance) = si.allInd.[s].value.ToString()
        let substComment (s : Substance) shift = shift + "    // " + (indexToString s) + " - " + (substToString s) + Nl
        let x (s : Substance) = xName + ".[" + (indexToString s) + "]"
        let d (s : Substance) = dName + "" + (indexToString s)

        let rate (l : list<Substance * Multiplicity>) (ReactionRate r) =
            let toPown s n =
                match n with
                | 0 -> "1.0"
                | 1 -> x s
                | _ -> "(pown " + (x s) + " " + n.ToString() + ")"

            let a = l |> List.fold(fun acc (s, Multiplicity n) -> acc + (if acc <> "" then " * " else "") + (toPown s n)) ""
            r.toFSharpCode + " * " + a + " // " + (lstToString l)

        let toMult i =
            match i with
            | 1 -> String.Empty
            | _ -> i.ToString() + ".0 * "

        let processReaction (r : AnyReaction) : list<Substance * string> =
            let update i o r f rc : list<Substance * string> =
                let catalysts =
                    (o |> List.map (fun (s, Multiplicity n) -> s, -n)) @ (i |> List.map (fun (s, Multiplicity n) -> s, n))
                    |> List.groupBy (fun (s, _) -> s)
                    |> List.map (fun (s, e) -> (s, e |> List.fold (fun acc (_, n) -> acc + n) 0))
                    |> List.filter (fun (_, n) -> n = 0)
                    |> List.map (fun (s, _) -> s)
                    |> Set.ofList

                let totalShift = reactionShift + "            "
                let (iSign, oSign) = if f then "-", "" else "", "-"
                let fwd = rate i r
                (
                    i
                    |> List.filter (fun (s, _) -> catalysts.Contains s |> not)
                    |> List.map (fun (s, Multiplicity n) -> (s, (totalShift + iSign + (toMult n) + fwd + " | " + rc + Nl)))
                )
                @
                (
                    o
                    |> List.filter (fun (s, _) -> catalysts.Contains s |> not)
                    |> List.map (fun (s, Multiplicity n) -> (s, (totalShift + oSign + (toMult n) + fwd+ " | " + rc + Nl)))
                )

            let rc = reactToString r

            match r with
            | Forward f -> update f.reaction.info.input f.reaction.info.output f.forwardRate true rc
            | Backward b -> update b.reaction.info.input b.reaction.info.output b.backwardRate false rc
            | Reversible rv ->
                (update rv.reaction.info.input rv.reaction.info.output rv.forwardRate true rc)
                @
                (update rv.reaction.info.output rv.reaction.info.input rv.backwardRate true rc)

        let generateTotals () =
            let g a =
                si.allSubst
                |> List.map (fun s -> match s.noOfAminoAcid a with | Some (ResidueCount i) -> Some (s, i) | None -> None)
                |> List.choose id
                |> List.map (fun (s, i) -> "                    " + (toMult i) + (x s) + " // " + (substToString s))

            let gg (v : list<string>) =
                let a = v |> String.concat Nl
                "                [|" + Nl + a + Nl + "                |]" + Nl + "                |> Array.sum" + Nl

            let gg1 ((a : AminoAcid), l, r) =
                "            // " + a.name + Nl + "            (" + Nl + (gg l) + "                ," + Nl + (gg r) + "            )" + Nl

            let y =
                si.aminoAcids
                |> List.map (fun a -> a, L a |> g, R a |> g)
                |> List.map (fun (a, l, r) -> gg1 (a, l, r))

            let x =
                y
                |> String.concat Nl

            "    let getTotals (x : array<double>) = " + Nl +
            "        [|" + Nl +
            x +
            "        |]"

        let generateTotalSubst() =
            let x =
                si.allSubst
                |> List.map (fun s -> s, s.atoms)
                |> List.map (fun (s, i) -> "            " + (toMult i) + (x s) + " // " + (substToString s))
                |> String.concat Nl

            "    let getTotalSubst (x : array<double>) = " + Nl +
            "        [|" + Nl +
            x +
            Nl + "        |]" + Nl + "        |> Array.sum" + Nl

        let modelDataParamsWithExtraData : ModelDataParamsWithExtraData<ChiralTotal> =
            {
                regularParams =
                    {
                        modelDataParams =
                            {
                                modelInfo = modelInfo
                                allParams = rrp.allParams() |> Array.ofList
                                collisionData = modelParams.collisionData
                                dictionaryUpdateType = modelParams.dictionaryUpdateType
                            }
                        allSubstData =
                            AllSubstData.create si.allSubst si.allInd (ReactionName.all |> List.map (fun n -> n, noOfRawReactions n)) noOfReactions
                    }

                funcParams = ModelDataFuncParams.create (fun _ -> [||]) (fun _ -> SubstanceAmount 0.0) (fun _ -> SubstanceDerivatives [||])
            }

        let generate() =
//            let t0 = DateTime.Now
//            printfn "t0 = %A" t0

            let r0 = allReac |> List.map processReaction

//            printfn "r0.Length = %A" r0.Length
//            let t11 = DateTime.Now
//            printfn "t11 = %A" t11
//            printfn "t11 - t0 = %A" (t11 - t0).TotalSeconds


            let reactions =
                r0
                |> List.concat
                |> List.groupBy (fun (s, _) -> s)
                |> Map.ofList


//            let t1 = DateTime.Now
//            printfn "t1 = %A" t1
//            printfn "t1 - t11 = %A" (t1 - t11).TotalSeconds


            let getReaction s =
                match reactions.TryFind s with
                | Some r -> r |> List.rev |> List.map (fun (_, e) -> e) |> String.concat String.Empty
                | None -> String.Empty


            let getTotalSedReac (s : Substance) shift =
                match kW with
                | Some (ReactionRate _) ->
                    match s with
                    | Simple h ->
                        match h with
                        | Abundant -> String.Empty
                        | Food -> String.Empty
                        | Waste -> Nl + shift + "            " + coeffSedAllName + " * (2.0 * " + xSumName + " * " + xSumNameN + " - " + xSumSquaredNameN + ")"
                    | _ -> Nl + shift + "            " + "-" + coeffSedAllName + " * (2.0 * " + xSumName + " - " + (x s) + ") * " + (x s)
                | None -> String.Empty


            let coeffSedAllCode =
                match kW with
                | Some (ReactionRate k) ->
                    // A whole-number rate gives "1 / 152.0", which does not compile. The text stays the original one (STL spec 0256 .manual/009, R5).
                    "    let " + coeffSedAllName + " = " + k.ToString() + " / " + (si.allSubst.Length - 1).ToString() + ".0" + Nl
                | None -> String.Empty


            let a =
                si.allSubst
                |> List.map (fun s -> Nl + "    " + (substComment s "    ") +  "            [|" + Nl + (getTotalSedReac s "    ") + Nl + (getReaction s) + "            |]" + Nl + "            |> Array.sum" + Nl)


            let dInitCode xPar =
                let shift, g =
                    match xPar with
                    | "" -> "    ", d
                    | _ ->
                        let d1 s =
                            (d s) + " (" + xName + " : array<double>) " + xSumName + " " + xSumNameN + " " + xSumSquaredNameN
                        String.Empty, d1

                si.allSubst
                |> List.map (fun s -> Nl + (substComment s shift) + shift + "    let " + (g s) + " = " + Nl + shift + "        [|" + (getTotalSedReac s shift) + Nl + (getReaction s) + shift + "        |]" + Nl + shift + "        |> Array.sum" + Nl)


            let dArrayCode xPar =
                let shift, g =
                    match xPar with
                    | "" -> "    ", d
                    | _ ->
                        let d1 s = (d s) + " " + xPar + " " + xSumName + " " + xSumNameN + " " + xSumSquaredNameN
                        "", d1

                si.allSubst |> List.map (fun s -> shift + "            " + (g s)) |> String.concat Nl


//            let t2 = DateTime.Now
//            printfn "t2 = %A" t2
//            printfn "t2 - t1 = %A" (t2 - t1).TotalSeconds

            let totalCode = generateTotals()
            let totalSubstCode = generateTotalSubst()


            let sc =
                si.allSubst
                |> List.filter (fun s -> not s.isSimple)
                |> List.map (fun s -> "                " + (s.atoms.ToString()) + ".0 * " + (x s) + " // " + (substToString s))
                |> String.concat Nl


            let sc2 =
                si.allSubst
                |> List.filter (fun s -> not s.isSimple)
                |> List.map (fun s -> "                " + (s.atoms.ToString()) + ".0 * " + (x s) + " * " + (x s) + " // " + (substToString s))
                |> String.concat Nl


            let sumCode = "        let " + xSumName + " = (" + xName + " |> Array.sum) - (" + (x Substance.food) + " + " + (x Substance.waste) + " + " + (x Substance.abundant) + ")" + Nl + Nl
            let sumCodeN = "        let " + xSumNameN + " = " + Nl + "            [|" + Nl + sc + Nl + "            |]" + Nl + "            |> Array.sum" + Nl + Nl
            let sumSquaredCodeN = "        let " + xSumSquaredNameN + " = " + Nl + "            [|" + Nl + sc2 + Nl + "            |]" + Nl + "            |> Array.sum" + Nl
            let shift = "                    "
            let modelDataParamsCode = "    let modelDataParamsWithExtraData =" + Nl + (modelDataParamsWithExtraData.toFSharpCode shift)


            let updateOuterCode =
                match modelParams.updateFuncType with
                | UseArray -> []
                | UseVariables -> []
                | UseFunctions ->
                    dInitCode xName


            let updateInnerCode =
                match modelParams.updateFuncType with
                | UseArray ->
                    [ "        [|" ]
                    @
                    a
                    @
                    [ "        |]" + Nl ]
                | UseVariables ->
                    dInitCode String.Empty
                    @
                    [
                        "        // printfn \"update::Assembling d...\"" + Nl
                        "        let d = "
                        "            [|"
                        dArrayCode String.Empty
                        "            |]" + Nl
                        "        // printfn \"update::Completed.\"" + Nl
                        "        d" + Nl
                    ]
                | UseFunctions ->
                    [ "        [|" ]
                    @
                    [ dArrayCode xName ]
                    @
                    [ "        |]" + Nl ]


            let updateCode =
                updateOuterCode
                @
                [
                    Nl
                    "    let update (xRaw : array<double>) : array<double> = "
                    "        // printfn \"update::Starting...\""
                    "        let x = xRaw |> Array.map (fun e -> max e 0.0)"
                    sumCode
                    sumCodeN
                    sumSquaredCodeN
                ]
                @
                updateInnerCode


            let paramCode =
                "    let seedValue = " + seedValue.value.toFSharpCode + Nl +
                "    let clmDefaultValueId = " + modelParams.taskDetails.clmDefaultValueId.toFSharpCode + Nl +
                "    let numberOfAminoAcids = NumberOfAminoAcids." + (modelParams.taskDetails.numberOfAminoAcids.ToString()) + Nl +
                "    let maxPeptideLength = MaxPeptideLength." + (modelParams.taskDetails.maxPeptideLength.ToString()) + Nl +
                "    let numberOfSubstances = " + numberOfSubstances.value.toFSharpCode + Nl +
                "    let description = " + (modelParams.description.toLiteralFSharpCode (fun e -> e.value.toFSharpCode)) + Nl +
                generateSubst().value +
                coeffSedAllCode


            [
                "namespace Clm.Model" + Nl
                "open System"
                "open Clm.Substances"
                "open Clm.Distributions"
                "open Clm.ModelParams"
                "open Clm.ReactionTypes"
                "open Clm.ReactionRatesBase"
                "open Clm.ReactionRates"
                "open Clm.ReactionRateParams"
                "open Clm.CalculationData"
                "open ClmSys.ModelData"
                "open ClmSys.DistributionData"
                "open ClmSys.ContGenPrimitives" + Nl
                "module ModelData = "
                paramCode + Nl
                totalSubstCode + Nl
                totalCode + Nl
            ]
            @ updateCode
            @ [ modelDataParamsCode ]
            |> List.map FSharpCode


        let generateAndSave (fno : FileName option) =
            try
//                printfn "generateAndSave: Generating..."
                let s = generate()

                let modelDataFile = fno |> Option.defaultValue (FileName DefaultModelDataFile)
                let fileName = ModelDataFolder + modelDataFile.value + ".fs"

//                printfn "generateAndSave: Writing..."
                File.WriteAllLines(fileName, s |> List.map (fun e -> e.value))
//                printfn "Done."

                Ok s
            with
            | e ->
                printfn $"generateAndSave: Exception occurred: %A{e}"
                e |> WriteFileExn |> ClmFileErr |> Error


        let getModelDataImpl clmTaskId =
            {
                modelDataId = modelDataId
                clmTaskInfo =
                    {
                        clmTaskId = clmTaskId
                        taskDetails = modelParams.taskDetails
                    }
                data =
                {
                    seedValue = Some seedValue

                    modelData =
                        {
                            modelDataParams =
                                {
                                    modelInfo = modelInfo
                                    allParams = rateProvider.providerParams.allParams() |> Array.ofList
                                    collisionData = modelParams.collisionData
                                    dictionaryUpdateType = modelParams.dictionaryUpdateType
                                }

                            modelBinaryData =
                                {
                                    calculationData = ModelCalculationData.create si allReac

                                    allRawReactions =
                                        ReactionName.all
                                        |> List.map (fun n -> n, noOfRawReactions n)

                                    allReactions = noOfReactions
                                }
                        }
                }
            }


        member model.allSubstances = si.allSubst
        member model.allReactions = allReac

        /// Writes the generated source under ModelDataFolder and answers it. The name has no extension.
        member model.generateCode (fno : FileName option) : Result<list<FSharpCode>, ClmError> = generateAndSave fno

        member model.getModelData() = getModelDataImpl clmTaskId
