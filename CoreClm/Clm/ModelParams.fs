namespace Clm

open System
open FSharp.Collections
open Softellect.Sys
open Primitives.VersionInfo
//open Primitives.GeneralData
open ClmSys.ContGenPrimitives
//open ClmSys.WorkerNodePrimitives
open Clm.Substances
open Clm.ReactionTypes
open ClmSys.ModelData
open ClmSys.ModelPrimitives
open Clm.ReactionRates
open ClmSys.SolverRunnerPrimitives
//open Primitives.GeneralPrimitives
//open Primitives.GeneralData
open Softellect.Sys.Primitives
open Softellect.DistributedProcessing.Primitives.Common

module ModelParams =

    [<Literal>]
    let DefaultClmRootFolder = DefaultRootDrive + @":\" + ContGenBaseName + @"\Clm\"

    [<Literal>]
    let DefaultResultLocationFolder = DefaultClmRootFolder + "Results"

    [<Literal>]
    let DefaultFileStorageFolder = DefaultClmRootFolder + "FileStorage"

    [<Literal>]
    let ModelDataFolder = __SOURCE_DIRECTORY__ + @"\..\Model\"

    [<Literal>]
    let DefaultModelDataFile = "ModelCode"


    type ModelDataId
        with

        /// The name charts and their files give the model.
        member this.modelName : string = this.value.ToString()


    [<ElevationBoundary(nameof ContractBoundary, Distributions.GeneratedModelSource)>]
    type ModelInfo =
        {
            versionNumber : string
            modelDataId : ModelDataId
            numberOfSubstances : int
            numberOfAminoAcids : NumberOfAminoAcids
            maxPeptideLength : MaxPeptideLength
            seedValue : int
            clmDefaultValueId : ClmDefaultValueId
            description : string option
        }

        member info.substanceCount() : NumberOfSubstances = NumberOfSubstances info.numberOfSubstances


    type ModelDataParams =
        {
            modelInfo : ModelInfo
            allParams : array<ReactionRateModelParamWithUsage>
            collisionData : CollisionData
            dictionaryUpdateType : DictionaryUpdateType
        }


    type AllSubstData =
        {
            allSubst : list<Substance>
            allInd : SubstanceMap
            [<ElevationBoundary(nameof ContractBoundary, Distributions.GeneratedModelSource)>] allRawReactions : list<ReactionName * int64>
            [<ElevationBoundary(nameof ContractBoundary, Distributions.GeneratedModelSource)>] allReactions : list<ReactionName * int64>
        }

        member d.rawReactionCounts() : list<ReactionName * ReactionCount> = d.allRawReactions |> List.map (fun (n, c) -> n, ReactionCount c)
        member d.reactionCounts() : list<ReactionName * ReactionCount> = d.allReactions |> List.map (fun (n, c) -> n, ReactionCount c)

        static member create
            (allSubst : list<Substance>)
            (allInd : SubstanceMap)
            (rawReactions : list<ReactionName * ReactionCount>)
            (reactions : list<ReactionName * ReactionCount>)
            : AllSubstData =
            {
                allSubst = allSubst
                allInd = allInd
                allRawReactions = rawReactions |> List.map (fun (n, c) -> n, c.value)
                allReactions = reactions |> List.map (fun (n, c) -> n, c.value)
            }


    type BinaryInfo =
        {
            aminoAcids : list<AminoAcid>
            maxPeptideLength : MaxPeptideLength // Cannot be easily inferred from the binary data but is needed here and there.
            allSubstData : AllSubstData
        }

        member info.getTotals (x : SubstanceAmounts) : list<ChiralTotal> =
            getTotalsValue info.allSubstData.allInd info.allSubstData.allSubst info.aminoAcids x

        member info.getTotalSubst (x : SubstanceAmounts) : SubstanceAmount =
            getTotalSubstValue info.allSubstData.allInd info.allSubstData.allSubst x


    type ModelDataRegularParams =
        {
            modelDataParams : ModelDataParams
            allSubstData : AllSubstData
        }


    [<Literal>]
    let private GeneratedModelFunction = "a function of the generated model source, which the operator keeps out of the elevation rules, takes and answers plain numbers"


    /// 'Total is what getTotals answers for one amino acid: ChiralTotal, or the pair of plain numbers of the generated source.
    type ModelDataFuncParams<'Total> =
        {
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelFunction)>] getTotals : array<double> -> array<'Total>
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelFunction)>] getTotalSubst : array<double> -> double
            [<ElevationBoundary(nameof ContractBoundary, GeneratedModelFunction)>] getDerivative : array<double> -> array<double>
        }

        static member create
            (getTotals : SubstanceAmounts -> array<'Total>)
            (getTotalSubst : SubstanceAmounts -> SubstanceAmount)
            (getDerivative : SubstanceAmounts -> SubstanceDerivatives)
            : ModelDataFuncParams<'Total> =
            {
                getTotals = fun x -> x |> SubstanceAmounts |> getTotals
                getTotalSubst = fun x -> (x |> SubstanceAmounts |> getTotalSubst).value
                getDerivative = fun x -> (x |> SubstanceAmounts |> getDerivative).value
            }


    type ModelDataParamsWithExtraData<'Total> =
        {
            regularParams : ModelDataRegularParams
            funcParams : ModelDataFuncParams<'Total>
        }

        member info.binaryInfo =
            {
                aminoAcids = AminoAcid.getAminoAcids info.regularParams.modelDataParams.modelInfo.numberOfAminoAcids
                maxPeptideLength = info.regularParams.modelDataParams.modelInfo.maxPeptideLength
                allSubstData = info.regularParams.allSubstData
            }


    type ClmDefaultValue =
        {
            clmDefaultValueId : ClmDefaultValueId
            defaultRateParams : ReactionRateProviderParams
            description : ModelDescription option
        }


    /// Updates description with a given one if there none available at the source.
    let private tryUpdateDescription (d : ModelDescription) (e : ClmDefaultValue) : ClmDefaultValue =
        match e.description with
        | Some _ -> e
        | None -> { e with description = Some d }


    let updateDescription (d : ModelDescription) (lst : list<ClmDefaultValue>) : list<ClmDefaultValue> = lst |> List.map (tryUpdateDescription d)


    /// Whether a solver runner is started on this machine or on a worker node.
    type SolverRunnerLocation =
        | LocalSolverRunner
        | RemoteSolverRunner


    /// Additional information needed to produce command line params for solver runner.
    type ModelCommandLineData =
        {
            modelDataId : ModelDataId
            workerNodeId : WorkerNodeId
            minUsefulEe : MinUsefulEe
            remote : SolverRunnerLocation
            noOfProgressPoints : NoOfProgressPoints
        }


    /// Parameters, which come from ClmTask & related data.
    type ModelCommandLineParam =
        {
            tEnd : EvolutionTime
            y0 : InitialConcentration
            useAbundant : AbundantUsage
        }


    /// What the parts of a result file name are joined with.
    type FileNameSeparator =
        | FileNameSeparator of string

        member this.value = let (FileNameSeparator v) = this in v


    type ClmResultInfo =
        {
            resultLocation : FolderName
            separator : FileNameSeparator
        }

        static member defaultValue =
            {
                resultLocation = FolderName DefaultResultLocationFolder
                separator = FileNameSeparator "_"
            }


    type ClmTaskDetails =
        {
            clmDefaultValueId : ClmDefaultValueId
            clmTaskPriority : ClmTaskPriority
            numberOfAminoAcids : NumberOfAminoAcids
            maxPeptideLength : MaxPeptideLength
        }


    type ClmTaskInfo =
        {
            clmTaskId : ClmTaskId
            taskDetails : ClmTaskDetails
        }


    type ClmTask =
        {
            clmTaskInfo : ClmTaskInfo
            commandLineParams : list<ModelCommandLineParam>
            numberOfRepetitions : RepetitionCount
            remainingRepetitions : RepetitionCount
            createdOn : ClmTaskCreatedOn
        }
