namespace Clm

open ClmSys.SolverRunnerPrimitives
open Clm.CalculationData
open Clm.Substances
open ModelParams
open ClmSys.ContGenPrimitives
open Softellect.DistributedProcessing.Primitives.Common

module ClmData =

    /// Treat all values of u less than this as zero.
    let private negativeValuesCorrector : NegativeValuesCorrectorType = UseNonNegative 1.0e-12


    /// That's 'I in the type signature.
    type ClmInitialData =
        {
            defaultValueId : ClmDefaultValueId
            modelCommandLineParam : ModelCommandLineParam
            modelData : ModelData
        }


    /// That's 'D in the type signature.
    type ClmSolverData =
        {
            derivativeCalculator : DerivativeCalculator
            evolutionTime : EvolutionTime
            initialValues : SubstanceAmounts
            // Add information about chartLabels.
        }

        member d.inputParams =
            {
                startTime = EvolutionTime 0m
                endTime = d.evolutionTime
            }

        member d.odeParams =
            {
                stepSize = OdeStepSize 0.0
                absoluteTolerance = AbsoluteTolerance.defaultValue
                odeSolverType = OdePack (Bdf, ChordWithDiagonalJacobian, negativeValuesCorrector)
                derivative = d.derivativeCalculator
            }


    /// That's 'P in the type signature.
    type ClmProgressData =
        {
            eeData : EeData
        }

        static member defaultValue =
            {
                eeData = EeData.defaultValue
            }


    /// That's 'C in the type signature.
    type ClmChartData =
        | NoClmChartData
