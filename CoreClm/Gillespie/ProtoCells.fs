namespace Gillespie

open ClmSys.ModelPrimitives
open ClmSys.DistributionData
open Gillespie.SsaPrimitives

module ProtoCells =

    /// x0 of the rate multiplier: the enantiomeric excess where the square root in it reaches zero.
    type RateMultiplierRadius =
        | RateMultiplierRadius of double

        member this.value = let (RateMultiplierRadius v) = this in v


    /// a0 of the rate multiplier: how strongly it grows with the enantiomeric excess.
    type RateMultiplierAmplitude =
        | RateMultiplierAmplitude of double

        member this.value = let (RateMultiplierAmplitude v) = this in v


    type RateMultiplierData =
        {
            x0 : RateMultiplierRadius
            a0 : RateMultiplierAmplitude
        }

        ///These numbers approximate binomial rate multiplier for m = 20, n = 10^4 with very good precision.
        /// See: Freedholm__002.nb
        static member m20_n10000 =
            {
                x0 = RateMultiplierRadius 1.025
                a0 = RateMultiplierAmplitude 0.289021
            }

        ///These numbers approximate binomial rate multiplier for m = 4, n = 10^4 with good precision.
        /// See: Freedholm__002.nb
        static member m4_n10000 =
            {
                x0 = RateMultiplierRadius 1.005
                a0 = RateMultiplierAmplitude 0.552177
            }


    /// Calculates approximate normalized rate multiplier.
    let normalizedRateMultiplier (d : RateMultiplierData) (x : EnantiomericExcess) : RateMultiplier =
        1.0 + d.a0.value * (d.x0.value - sqrt(d.x0.value * d.x0.value - x.value * x.value)) |> RateMultiplier


    type ProtoCell =
        | ProtoCell of ChiralMolecule

        member c.value = let (ProtoCell v) = c in v


    /// What kFunc gives for a number of molecules and an enantiomeric excess.
    type KFuncValue =
        | KFuncValue of double

        member this.value = let (KFuncValue v) = this in v


    /// What pFunc gives for a number of molecules and a change of the enantiomeric excess.
    type PFuncValue =
        | PFuncValue of double

        member this.value = let (PFuncValue v) = this in v


    /// g: how much the two enantiomers of a protocell differ in the model.
    type AsymmetryFactor =
        | AsymmetryFactor of double

        member this.value = let (AsymmetryFactor v) = this in v


    type ProtoCellModelData =
        {
            noOfMolecules : NoOfMolecules
            kFunc : NoOfMolecules -> EnantiomericExcess -> KFuncValue
            kFuncEps : KFuncValue // kFunc values less than that will be considered as exact zeros.
            pFunc : NoOfMolecules -> EeDiff -> PFuncValue
            pFuncEps : PFuncValue // kFunc values less than that will be considered as exact zeros.
            asymmetryFactor : AsymmetryFactor // g Factor
        }


    type ProtoCellReactionType =
        | DecayIntoWaste
//        | DecayIntoSmthElse // Not Implemented yet
//        | Grow // Not Implemented yet
//        | Divide // Not Implemented yet
        | Multiply // Consumes food and energy and produces another protocell.
