namespace FredholmSolver

open Softellect.Math.Primitives
open Softellect.Math.Sparse
open Softellect.Math.Tridiagonal
open Softellect.Math.Evolution
open Softellect.Math.Models
open FredholmSolver.Common

module EeInfIntModel2 =
    // Aliases to avoid opening the whole FredholmSolver.Primitives module.
    // let toModelStringInt64 = Primitives.toModelStringInt64
    // let bindPrefix = Primitives.bindPrefix

    // Aliases to avoid opening the whole FredholmSolver.Kernel module.
    type EeInfModelParams = Kernel.EeInfModelParams
    type KaFuncValue = Kernel.KaFuncValue
    type K0 = Kernel.K0

    // ==========================================

    type Kernel.GammaFuncValue
        with
        member g.gammaFunc2 (d : Domain2D) : Multiplier<Point2D> =
            match g with
            | Kernel.ScalarGamma e -> Multiplier (fun _ -> e.value)
            | Kernel.SeparableGamma e ->
                Multiplier (fun p -> e.eeInfScale.value * (e.tEeInf.calculate ((d.d0.pointAt p.i0).value, (d.d1.pointAt p.i1).value)))
            | Kernel.SphericalGamma e ->
                Multiplier (fun p -> e.scale.value * (e.taylorApproximation.calculate (Kernel.radius (d.d0.pointAt p.i0) (d.d1.pointAt p.i1)).value))


    type Kernel.KaFuncValue
        with
        member k.kaFunc2 (d : Domain2D) : Multiplier<Point2D> =
            match k with
            | Kernel.IdentityKa e -> Multiplier (fun _ -> e.value)
            | Kernel.SeparableKa e ->
                Multiplier (fun p -> e.eeInfScale.value * (e.tEeInf.calculate ((d.d0.pointAt p.i0).value, (d.d1.pointAt p.i1).value)))
            | Kernel.SphericalKa e ->
                Multiplier (fun p -> e.scale.value * (e.taylorApproximation.calculate (Kernel.radius (d.d0.pointAt p.i0) (d.d1.pointAt p.i1)).value))


    type Kernel.EpsFuncValue
        with
        member e.eps0 =
            match e with
            | Kernel.ScalarEps e0 -> e0


    type DomainIntervals
        with

        /// The transition matrix has one row for each interval.
        member d.toGridSize : GridSize = GridSize d.value

    // ==========================================

    type SubstanceData = SubstanceData<Point2D>
    type EvolutionContext = EvolutionContext<Point2D, int64>

    // ==========================================

    /// Renamed from EeInfIntModel to EeInfIntModel2 to avoid confusion with the original EeInfIntModel.
    type EeInfIntModel2 =
        {
            // kernelData : KernelData
            // gamma : Gamma
            model : SimpleEvolutionModel<Point2D, Coord2D>
            // evolutionContext : EvolutionContext<Point2D, int64>
            intInitialValues : SubstanceData
            intModelParams : EeInfIntModelParams // To keep all params used to create a model.
            domain2D : Domain2D
        }

        // member private md.unpack() =
        //     let p = md.intModelParams.eeInfModelParams
        //     md.kernelData, md.gamma, p.numberOfMolecules.value, p.recyclingRate.value

        member md.modelString = md.intModelParams.modelString

        /// Calculates a new state of the system after one epoch.
        /// !!! This is different from a derivative above, which calculates the "difference" between states !!!
        member md.evolve (ec : EvolutionContext) (x : SubstanceData) = md.model.evolveStep ec x

        member md.invariant (x : SubstanceData) = md.model.invariant x

        static member create (mp : EeInfIntModelParams) : EeInfIntModel2 =
            let totalMolecules = mp.intInitParams.totalMolecules
            let n = mp.eeInfModelParams.numberOfMolecules
            let d = mp.eeInfModelParams.kernelParams.domainIntervals

            // Need to rescale kaFuncValue.
            let kMult = pown (double totalMolecules.value) n.value
            let kp = mp.eeInfModelParams.kernelParams
            let k0 = kp.kaFuncValue.k0.value / kMult |> K0.K0
            let kpScaled = { kp with kaFuncValue = kp.kaFuncValue.withK0 k0 }
            let e0 = mp.eeInfModelParams.kernelParams.epsEeFuncValue.eps0.value

            let domain = mp.eeInfModelParams.kernelParams.domain2D()

            // let k = Kernel.KernelData.create mp.evolutionType kpScaled
            // let gamma = Kernel.Gamma.create k.domain2D mp.eeInfModelParams.gammaFuncValue

            let f = totalMolecules.value - (int64 n.value) * mp.intInitParams.uInitial.value |> FoodData
            let w = 0L |> WasteData

            // Legacy domain.
            // let domain2D = Kernel.Domain2D.create mp.eeInfModelParams.kernelParams.domainIntervals.value mp.eeInfModelParams.kernelParams.infMaxValue.value

            // TODO kk:20250411 - getU and getSymmetricIntU should be merged.
            let u =
                (mp.intInitParams.protocellInitParams.getSymmetricIntU mp.intInitParams.uInitial domain).value
                |> Array.mapi (fun i v -> v |> Array.mapi (fun j e -> { x = { i0 = GridIndex i; i1 = GridIndex j }; value = e}))
                |> Array.concat
                |> SparseArray.create
                |> ProtoCellData

            // TODO kk:20250325 - This needs to be adjusted to account that eps is for Gaussian distribution.
            // TODO kk:20250325 - Tridiagonal matrices need to be updated to use different probabilities in different directions.
            let a = (1.0 - e0)

            let gamma = mp.eeInfModelParams.gammaFuncValue.gammaFunc2 domain
            // let kaFunc0 = mp.eeInfModelParams.kernelParams.kaFuncValue.kaFunc domain
            let multiplier = kpScaled.kaFuncValue.kaFunc2 domain
            let evolutionMatrix : SparseMatrix<Point2D, double> = createTridiagonalMatrix2D BoundaryConfig.ProportionalScaling d.toGridSize (TransitionProbability a)

            let model =
                {
                    replication =
                        {
                            multiplier = multiplier
                            evolutionMatrix = evolutionMatrix
                        }

                    decay = gamma
                    recyclingRate = mp.eeInfModelParams.recyclingRate
                    numberOfMolecules = n
                    converter = conversionParameters2D domain
                }

            {
                // kernelData = k
                // gamma = Gamma.create k.domain2D mp.eeInfModelParams.gammaFuncValue
                model = model
                // evolutionContext = ec
                intInitialValues =
                    {
                        food = f
                        waste = w
                        protocell = u
                    }
                intModelParams = mp
                domain2D = domain
            }
