namespace FredholmSolver

open Clm.ChartData
open Clm.Substances
open FredholmSolver.Kernel
open FredholmSolver.Common
open Softellect.DistributedProcessing.Primitives.Common
open Softellect.Math.Primitives
open Softellect.Math.Evolution

module EeInfDiffModel =

    type SubstanceType =
        | FoodSubstance
        | WasteSubstance
        | ProtocellSubstance


    /// The food of the differential model: a real number, where Softellect.Math.Models.FoodData counts molecules.
    type DiffFoodData =
        | DiffFoodData of double

        member r.value = let (DiffFoodData v) = r in v


    /// The waste of the differential model: a real number, where Softellect.Math.Models.WasteData counts molecules.
    type DiffWasteData =
        | DiffWasteData of double

        member r.value = let (DiffWasteData v) = r in v


    type ProtocellData =
        | ProtocellData of Matrix<double>

        member r.value = let (ProtocellData v) = r in v


    type SubstanceLinearData =
        | SubstanceLinearData of LinearData<SubstanceType, double>

        member r.value = let (SubstanceLinearData v) = r in v

        static member create (x : DiffFoodData) (w: DiffWasteData) (p : ProtocellData) =
            let retVal =
                LinearData<SubstanceType, double>.defaultValue
                    .append(FoodSubstance, x.value)
                    .append(WasteSubstance, w.value)
                    .append(ProtocellSubstance, p.value)
                |> SubstanceLinearData

            retVal

        member d.food =
            let v = d.value[FoodSubstance]

            match v.dataType with
            | ScalarData -> d.value.data[v.start.value]
            | _ -> failwith $"Incorrect data type: {v.dataType} for scalar data Food."

        member d.waste =
            let v = d.value[WasteSubstance]

            match v.dataType with
            | ScalarData -> d.value.data[v.start.value]
            | _ -> failwith $"Incorrect data type: {v.dataType} for scalar data Waste."

        member d.protocell =
            let v = d.value[ProtocellSubstance]

            match v.dataType with
            | MatrixData shape ->
                {
                    start = v.start.value
                    d1 = shape.rows.value
                    d2 = shape.columns.value
                    x = d.value.data
                }
            | _ -> failwith $"Incorrect data type: {v.dataType} for matrix data Protocell."




    type EeInfDiffInitParams =
        {
            /// The amount of protocells at the start.
            eps : SubstanceAmount
            protocellInitParams : ProtocellInitParams

            /// The amount of all substances together, which the evolution keeps.
            total : SubstanceAmount
        }

        static member defaultValue =
            {
                eps = SubstanceAmount 1.0e-2
                protocellInitParams = ProtocellInitParams.defaultValue
                total = SubstanceAmount 10.0
            }

        member p.shifted (shift : GridShift) = { p with protocellInitParams = ProtocellInitParams.create shift }


    type EeInfDiffModelParams =
        {
            eeInfModelParams : EeInfModelParams
            diffInitParams : EeInfDiffInitParams
        }

        member _.evolutionType = EvolutionType.DifferentialEvolution
        member p.shifted (shift : GridShift) = { p with diffInitParams = p.diffInitParams.shifted shift }
        member p.named (n : ModelName) = { p with eeInfModelParams.name = n }

        /// Default linear value, mostly for tests, as it does not have many practical purposes.
        static member defaultValue =
            {
                eeInfModelParams = EeInfModelParams.defaultValue
                diffInitParams = EeInfDiffInitParams.defaultValue
            }

        /// Default value with quadratic kernel and non-linear gamma.
        /// This is the main starting point where we can vary k0, eps0, gamma0, etc...
        static member defaultNonLinearValue =
            { EeInfDiffModelParams.defaultValue with eeInfModelParams = EeInfModelParams.defaultNonLinearValue }

        static member withK0 k0 p : EeInfDiffModelParams = { p with eeInfModelParams = p.eeInfModelParams |> EeInfModelParams.withK0 k0 }
        static member withEps0 eps0 p : EeInfDiffModelParams = { p with eeInfModelParams = p.eeInfModelParams |> EeInfModelParams.withEps0 eps0 }
        static member withGamma0 gamma0 p : EeInfDiffModelParams = { p with eeInfModelParams = p.eeInfModelParams |> EeInfModelParams.withGamma0 gamma0 }
        static member withDomainIntervals d p : EeInfDiffModelParams = { p with eeInfModelParams = p.eeInfModelParams |> EeInfModelParams.withDomainIntervals d }


    type EeInfDiffModel =
        {
            kernelData : KernelData
            gamma : Gamma
            diffInitialValues : SubstanceLinearData
            diffModelParams : EeInfDiffModelParams // To keep all params used to create a model.
        }

        /// Calculates a derivative.
        member md.derivative (x : SubstanceLinearData) =
            let f = x.food
            let w = x.waste
            let u = x.protocell

            let p = md.diffModelParams.eeInfModelParams
            let k = md.kernelData
            let g = md.gamma.value
            let n = p.numberOfMolecules.value
            let s = p.recyclingRate.value

            let gamma_u = g * u
            let int_gamma_u = (k.domain2D.integrateValues gamma_u).value
            let int_k_u = k.integrateValues u
            let int_int_k_u = (k.domain2D.integrateValues int_k_u).value
            let f_n = (pown f n)

            let df = (double n) * (s * w - f_n * int_int_k_u) |> DiffFoodData
            let dw = - s * w + int_gamma_u |> DiffWasteData
            let du = (f_n * int_k_u - gamma_u) |> ProtocellData

            let retVal = SubstanceLinearData.create df dw du
            retVal

        member md.derivativeCalculator (f : SliceTime -> SubstanceLinearData -> unit) (i : LinearDataInfo<SubstanceType>) : DerivativeCalculator =
            let d t x =
                let v = LinearData<SubstanceType, double>.create i x |> SubstanceLinearData
                f (SliceTime t) v
                let dx = md.derivative v
                dx.value.data

            FullArray d

        member md.invariant (v : SubstanceLinearData) : SubstanceAmount =
            let f = v.food
            let w = v.waste
            let u = v.protocell
            let n = md.diffModelParams.eeInfModelParams.numberOfMolecules.value

            let int_u = (md.kernelData.domain2D.integrateValues u).value
            let inv = (double n) * (int_u + w) + f
            SubstanceAmount inv

        static member create (mp : EeInfDiffModelParams) : EeInfDiffModel =
            let k = KernelData.create mp.evolutionType mp.eeInfModelParams.kernelParams

            let f = DiffFoodData (mp.diffInitParams.total.value - (double mp.eeInfModelParams.numberOfMolecules.value) * mp.diffInitParams.eps.value)
            let w = DiffWasteData 0.0
            let u = mp.diffInitParams.protocellInitParams.getU mp.diffInitParams.eps k.domain2D |> ProtocellData
            let sd = SubstanceLinearData.create f w u

            {
                kernelData = k
                gamma = Gamma.create k.domain2D mp.eeInfModelParams.gammaFuncValue
                diffInitialValues = sd
                diffModelParams = mp
            }
