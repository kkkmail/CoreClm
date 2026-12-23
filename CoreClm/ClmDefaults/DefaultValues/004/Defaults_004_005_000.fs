namespace ClmDefaults

open Clm.ReactionRates
open Clm.ModelParams
open ClmDefaults.DefaultValuesExt
open Clm.Distributions
open ClmSys.ContGenPrimitives
open ClmSys.DistributionData
open ClmSys.ModelPrimitives
open Clm.ReactionRatesBase

module Defaults_004_005_000 =

    /// Activated catalytic reactions playground.
    ///
    /// The value of activationScarcity is set to 1 because we want to activate all "chosen" catalysts
    /// and they are already scarce enough.
    type ActivatedDataParam =
        {
            activationScarcity : DistributionThreshold
            activationMultiplier : RateMultiplier

            acCatSynthScarcity : DistributionThreshold
            acCatSynthMultiplier : RateMultiplier
            acCatSynthSimilarity : DistributionThreshold

            acCatDestrScarcity : DistributionThreshold
            acCatDestrMultiplier : RateMultiplier
            acCatDestrSimilarity : DistributionThreshold

            ligForward : RateScale
            ligBackward : RateScale

            acFwdCatLigScarcity : DistributionThreshold
            acFwdCatLigMultiplier : RateMultiplier
            acFwdCatLigSimilarity : DistributionThreshold

            acBkwCatLigScarcity : DistributionThreshold
            acBkwCatLigMultiplier : RateMultiplier
            acBkwCatLigSimilarity : DistributionThreshold

            sugarForward : RateScale
            sugarBackward : RateScale
            sugarScarcity : DistributionThreshold
        }

        /// The fields as an F# record of plain numbers prints them.
        member private p.fieldTexts : list<string> =
            [
                $"activationScarcity = %A{p.activationScarcity.value}"
                $"activationMultiplier = %A{p.activationMultiplier.value}"
                $"acCatSynthScarcity = %A{p.acCatSynthScarcity.value}"
                $"acCatSynthMultiplier = %A{p.acCatSynthMultiplier.value}"
                $"acCatSynthSimilarity = %A{p.acCatSynthSimilarity.value}"
                $"acCatDestrScarcity = %A{p.acCatDestrScarcity.value}"
                $"acCatDestrMultiplier = %A{p.acCatDestrMultiplier.value}"
                $"acCatDestrSimilarity = %A{p.acCatDestrSimilarity.value}"
                $"ligForward = %A{p.ligForward.value}"
                $"ligBackward = %A{p.ligBackward.value}"
                $"acFwdCatLigScarcity = %A{p.acFwdCatLigScarcity.value}"
                $"acFwdCatLigMultiplier = %A{p.acFwdCatLigMultiplier.value}"
                $"acFwdCatLigSimilarity = %A{p.acFwdCatLigSimilarity.value}"
                $"acBkwCatLigScarcity = %A{p.acBkwCatLigScarcity.value}"
                $"acBkwCatLigMultiplier = %A{p.acBkwCatLigMultiplier.value}"
                $"acBkwCatLigSimilarity = %A{p.acBkwCatLigSimilarity.value}"
                $"sugarForward = %A{p.sugarForward.value}"
                $"sugarBackward = %A{p.sugarBackward.value}"
                $"sugarScarcity = %A{p.sugarScarcity.value}"
            ]

        member p.describe : string =
            let fields = p.fieldTexts |> String.concat "\n  "
            $"{{ {fields} }}"

        /// The stored description of a default value is this text.
        override p.ToString() =
            let fields = p.fieldTexts |> String.concat " "
            $"parameters: {{ {fields} }}"

        static member zero =
            {
                activationScarcity = DistributionThreshold 0.0
                activationMultiplier = RateMultiplier 1.0

                acCatSynthScarcity = DistributionThreshold 0.0
                acCatSynthMultiplier = RateMultiplier 1.0
                acCatSynthSimilarity = DistributionThreshold 0.0

                acCatDestrScarcity = DistributionThreshold 0.0
                acCatDestrMultiplier = RateMultiplier 1.0
                acCatDestrSimilarity = DistributionThreshold 0.0

                ligForward = RateScale 0.001
                ligBackward = RateScale 0.010

                acFwdCatLigScarcity = DistributionThreshold 0.0
                acFwdCatLigMultiplier = RateMultiplier 1.0
                acFwdCatLigSimilarity = DistributionThreshold 0.0

                acBkwCatLigScarcity = DistributionThreshold 0.0
                acBkwCatLigMultiplier = RateMultiplier 1.0
                acBkwCatLigSimilarity = DistributionThreshold 0.0

                sugarForward = RateScale 100.0
                sugarBackward = RateScale 0.001
                sugarScarcity = DistributionThreshold 0.001
            }

        static member zero01 =
            {
                ActivatedDataParam.zero
                    with
                    sugarForward = RateScale 10.0
            }

        static member zero02 =
            {
                ActivatedDataParam.zero
                    with
                    sugarScarcity = DistributionThreshold 0.002
            }

        static member zero03 =
            {
                ActivatedDataParam.zero
                    with
                    sugarScarcity = DistributionThreshold 0.0005
            }

        /// Use: "ContGenAdm.exe add -i 4005000004 -n 10 -m 3 -y 10 -t 250000 -r 1 -g > -a.txt" for these values.
        static member codeGenValue_001 =
            {
                activationScarcity = DistributionThreshold 1.0
                activationMultiplier = RateMultiplier 10_000.0

                acCatSynthScarcity = DistributionThreshold 0.001_000
                acCatSynthMultiplier = RateMultiplier 100_000.0
                acCatSynthSimilarity = DistributionThreshold 0.1

                acCatDestrScarcity = DistributionThreshold 0.001_000
                acCatDestrMultiplier = RateMultiplier 100_000.0
                acCatDestrSimilarity = DistributionThreshold 0.1

                ligForward = RateScale 0.001
                ligBackward = RateScale 0.010

                acFwdCatLigScarcity = DistributionThreshold 0.000_000_100
                acFwdCatLigMultiplier = RateMultiplier 100_000.0
                acFwdCatLigSimilarity = DistributionThreshold 0.000_000_100

                acBkwCatLigScarcity = DistributionThreshold 0.000_000_100
                acBkwCatLigMultiplier = RateMultiplier 100_000.0
                acBkwCatLigSimilarity = DistributionThreshold 0.000_000_100

                sugarForward = RateScale 100.0
                sugarBackward = RateScale 0.001
                sugarScarcity = DistributionThreshold 0.001
            }

        /// Use: "ContGenAdm.exe add -i 4005000006 -n 7 -m 3 -y 10 -t 250000 -r 1 -g > -a.txt" for these values.
        static member codeGenValue_002 =
            {
                activationScarcity = DistributionThreshold 1.0
                activationMultiplier = RateMultiplier 10_000.0

                acCatSynthScarcity = DistributionThreshold 0.001_000
                acCatSynthMultiplier = RateMultiplier 100_000.0
                acCatSynthSimilarity = DistributionThreshold 0.1

                acCatDestrScarcity = DistributionThreshold 0.001_000
                acCatDestrMultiplier = RateMultiplier 100_000.0
                acCatDestrSimilarity = DistributionThreshold 0.1

                ligForward = RateScale 0.001
                ligBackward = RateScale 0.010

                acFwdCatLigScarcity = DistributionThreshold 0.000_001_000
                acFwdCatLigMultiplier = RateMultiplier 100_000.0
                acFwdCatLigSimilarity = DistributionThreshold 0.000_000_100

                acBkwCatLigScarcity = DistributionThreshold 0.000_001_000
                acBkwCatLigMultiplier = RateMultiplier 100_000.0
                acBkwCatLigSimilarity = DistributionThreshold 0.000_000_100

                sugarForward = RateScale 100.0
                sugarBackward = RateScale 0.001
                sugarScarcity = DistributionThreshold 0.001
            }


        /// Use: "ContGenAdm.exe add -i 4005000005 -n 20 -m 3 -y 10 -t 250000 -r 1 -g > -a.txt" for these values.
        static member defaultValue =
            {
                activationScarcity = DistributionThreshold 1.0
                activationMultiplier = RateMultiplier 10_000.0

                acCatSynthScarcity = DistributionThreshold 0.000_050
                acCatSynthMultiplier = RateMultiplier 100_000.0
                acCatSynthSimilarity = DistributionThreshold 0.2

                acCatDestrScarcity = DistributionThreshold 0.000_050
                acCatDestrMultiplier = RateMultiplier 100_000.0
                acCatDestrSimilarity = DistributionThreshold 0.2

                ligForward = RateScale 0.001
                ligBackward = RateScale 0.010

                acFwdCatLigScarcity = DistributionThreshold 0.000_000_002
                acFwdCatLigMultiplier = RateMultiplier 100_000.0
                acFwdCatLigSimilarity = DistributionThreshold 0.000_000_002

                acBkwCatLigScarcity = DistributionThreshold 0.000_000_002
                acBkwCatLigMultiplier = RateMultiplier 100_000.0
                acBkwCatLigSimilarity = DistributionThreshold 0.000_000_002

                sugarForward = RateScale 100.0
                sugarBackward = RateScale 0.001
                sugarScarcity = DistributionThreshold 0.001
            }


    let private data =
            let d = ActivatedDataParam.defaultValue

            let d105 = { d with
                                acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                                acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                                acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                                acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 0.0 } // 105

            [
                ActivatedDataParam.zero               // 0
                ActivatedDataParam.zero01             // 1
                ActivatedDataParam.zero02             // 2
                ActivatedDataParam.zero03             // 3

                ActivatedDataParam.codeGenValue_001   // 4

                d                                     // 5
                ActivatedDataParam.codeGenValue_002   // 6

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 1.5 }   // 7
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 1.5 }   // 8
                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 1.5 } // 9
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 1.5 } // 10

                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.0 }   // 11
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.5 }   // 12 +
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.8 }   // 13
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.6 }   // 14

                { d with
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.0
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.8 }   // 15 +

                // ===============================================================

                { d with sugarForward = RateScale 0.0 }                                      // 16

                // ===============================================================

                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.6
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.0 }   // 17

                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.8
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.5 }   // 18

                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.6
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.5 }   // 19

                // ===============================================================

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.5 }   // 20
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.4 }   // 21
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0 }   // 22

                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.5
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 3.0 }   // 23

                // ===============================================================

                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.8 } // 24
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.8 } // 25

                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 1.5
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.8 } // 26

                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.5
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 3.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 1.5
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.8 } // 27

                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6 } // 28
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.6 } // 29

                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 3.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 1.5
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.8 } // 30

                // ===============================================================

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.1 }   // 31
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.2 }   // 32
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.3 }   // 33
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.7 }   // 34
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.9 }   // 35
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 1.1 }   // 36
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 1.2 }   // 37
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 1.3 }   // 38
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 1.4 }   // 39
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 2.0 }   // 40
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 2.5 }   // 41
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 3.0 }   // 42

                // ===============================================================

                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.6 }   // 43
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.8 }   // 44
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 1.2 }   // 45
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 3.0 }   // 46
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 4.0 }   // 47
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 5.0 }   // 48

                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.0 }   // 49
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.1 }   // 50
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.2 }   // 51
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.3 }   // 52
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.4 }   // 53
                { d with acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.5 }   // 54

                // ===============================================================

                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.2 } // 55
                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.4 } // 56
                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 1.2 } // 57
                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 2.0 } // 58
                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 2.5 } // 59
                { d with acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 3.0 } // 60

                // ===============================================================

                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.2 } // 61
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.4 } // 62
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 1.2 } // 63
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 2.0 } // 64
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 2.5 } // 65
                { d with acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 3.0 } // 66

                // ===============================================================

                // From: AcCat_FactorAnalysis__004.nb
                { d with
                         acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 1.74953
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.974201 } // 67

                // ===============================================================

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 1.5 }   // 68

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.0 }   // 69

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6 } // 70

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.4 } // 71

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.8 } // 72

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.6 } // 73

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.8 } // 74

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.2 } // 75

                // ===============================================================

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 0.5 }   // 76

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 1.5 }   // 77

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acFwdCatLigSimilarity = d.acFwdCatLigSimilarity * ThresholdFactor 0.5 } // 78

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acFwdCatLigSimilarity = d.acFwdCatLigSimilarity * ThresholdFactor 1.5 } // 79

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acBkwCatLigSimilarity = d.acBkwCatLigSimilarity * ThresholdFactor 0.5 } // 80

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acBkwCatLigSimilarity = d.acBkwCatLigSimilarity * ThresholdFactor 1.5 } // 81

                // ===============================================================

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 0.0 }   // 82

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acFwdCatLigSimilarity = d.acFwdCatLigSimilarity * ThresholdFactor 0.0 } // 83

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.6
                         acBkwCatLigSimilarity = d.acBkwCatLigSimilarity * ThresholdFactor 0.0 } // 84

                // ===============================================================

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0 } // 85

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0 } // 86

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.2 } // 87

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.4}  // 88

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.0 }   // 89

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.2 }   // 90

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.4 }   // 91

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.6 }   // 92

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.8 }   // 93

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.5 }   // 94

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 3.0 }   // 95

                // ===============================================================
                // 3 pair of parameters (acCatSynth, acFwdCatLig, acBkwCatLig) set to 0.

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0 } // 96

                // All are zeros, which makes it effectively produce only sugar.
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.0 }   // 97

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.5 }   // 98

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 1.5 }   // 99

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.0 }   // 100

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 2.5 }   // 101

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 3.0 }   // 102

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 4.0 }   // 103

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 5.0 }   // 104

                // ===============================================================

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 0.0 } // 105

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 0.5 } // 106

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 1.5 } // 107

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 2.0 } // 108

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 2.5 } // 109

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 3.0 } // 110

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 3.5 } // 111

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 4.0 } // 112

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 4.5 } // 113

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrSimilarity = d.acCatDestrSimilarity * ThresholdFactor 5.0 } // 114

                // ===============================================================

                { d105 with sugarScarcity = d105.sugarScarcity * ThresholdFactor 0.2 }         // 115
                { d105 with sugarScarcity = d105.sugarScarcity * ThresholdFactor 0.5 }         // 116
                { d105 with sugarScarcity = d105.sugarScarcity * ThresholdFactor 2.0 }         // 117
                { d105 with sugarScarcity = d105.sugarScarcity * ThresholdFactor 5.0 }         // 118

                // ===============================================================
                // 3 pair of parameters (acCatSynth, acFwdCatLig, acBkwCatLig) set to 0.
                // See 96 - 104 above.

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.1 }   // 119

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.2 }   // 120

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.3 }   // 121

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.4 }   // 122

                // acCatDestrScarcity is effectively zero but not exactly zero to distinguish from exact zero
                // which EXCLUDES generation of relevant reactions.
                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.000_000_001 }   // 123

                { d with acCatSynthScarcity = d.acCatSynthScarcity * ThresholdFactor 0.0
                         acFwdCatLigScarcity = d.acFwdCatLigScarcity * ThresholdFactor 0.0
                         acBkwCatLigScarcity = d.acBkwCatLigScarcity * ThresholdFactor 0.0
                         acCatDestrScarcity = d.acCatDestrScarcity * ThresholdFactor 0.05 }  // 124

                // ===============================================================
            ]
            |> withRowNumberUniqueOrFail


    let private getDefaultValue (n : DefaultValueOffset, e : ActivatedDataParam) : ClmDefaultValue =
        let clmDefaultValueId = ClmDefaultValueId 4_005_000_000L + n
        printfn $"clmDefaultValueId = {clmDefaultValueId.caseText}, e = {e.describe}"

        let description = e.ToString() |> ModelDescription
        let catRateGenType = ByEnantiomerPairs FixedVal
        let successNumberType = ThresholdBased

        let defaultRateParams =
            //===========================================================
            let wasteRecyclingParam = ReactionRateProviderParams.defaultWasteRecyclingParam (ReactionRate 0.1)
            //===========================================================
            let synthParam = ReactionRateProviderParams.defaultSynthRndParamImpl (Some (RateScale 0.001), Some (RateScale 0.001))

            let acCatSynthRndParam = (synthParam, Some e.acCatSynthScarcity, e.acCatSynthMultiplier)

            let acCatSynthParam =
                ReactionRateProviderParams.defaultAcCatSynthSimParam acCatSynthRndParam (Some e.acCatSynthSimilarity) catRateGenType
            //===========================================================
            let destrParam = ReactionRateProviderParams.defaultDestrRndParamImpl (Some (RateScale 0.001), None)

            let acCatDestrRndParam = (destrParam, Some e.acCatDestrScarcity, e.acCatDestrMultiplier)

            let acCatDestrParam =
                ReactionRateProviderParams.defaultAcCatDestrSimParam acCatDestrRndParam (Some e.acCatDestrSimilarity) catRateGenType
            //===========================================================
            let ligParam = ReactionRateProviderParams.defaultLigRndParamImpl (e.ligForward, e.ligBackward)

            let acFwdCatLigParam =
                ReactionRateProviderParams.defaultAcFwdCatLigSimParam (ligParam, Some e.acFwdCatLigScarcity, e.acFwdCatLigMultiplier) (Some e.acFwdCatLigSimilarity) catRateGenType

            let acBkwCatLigParam =
                ReactionRateProviderParams.defaultAcBkwCatLigSimParam (ligParam, Some e.acBkwCatLigScarcity, e.acBkwCatLigMultiplier) (Some e.acBkwCatLigSimilarity) catRateGenType
            //===========================================================
            let sugParam = ReactionRateProviderParams.defaultSugarSynthRndParamImpl (Some e.sugarForward, Some e.sugarBackward, Some e.sugarScarcity)
            //===========================================================
            let activationParam = ReactionRateProviderParams.defaultActivationParamImpl (Some e.activationScarcity, e.activationMultiplier)
            //===========================================================
            let rates =
                [
                    wasteRecyclingParam
                    synthParam |> SynthesisRateParam
                    destrParam |> DestructionRateParam
                    ligParam |> LigationRateParam

                    if e.sugarForward > RateScale.zero && e.sugarScarcity > DistributionThreshold.zero
                    then
                        sugParam |> SugarSynthesisRateParam

                        if (e.activationScarcity > DistributionThreshold.zero) then activationParam
                        if (e.activationScarcity > DistributionThreshold.zero && e.acCatSynthScarcity > DistributionThreshold.zero) then acCatSynthParam
                        if (e.activationScarcity > DistributionThreshold.zero && e.acCatDestrScarcity > DistributionThreshold.zero) then acCatDestrParam

                        if (e.activationScarcity > DistributionThreshold.zero && e.acFwdCatLigScarcity > DistributionThreshold.zero) then acFwdCatLigParam
                        if (e.activationScarcity > DistributionThreshold.zero && e.acBkwCatLigScarcity > DistributionThreshold.zero) then acBkwCatLigParam
                ]
            //===========================================================

            {
                rateParams = rates
                successNumberType = successNumberType
            }

        {
            clmDefaultValueId = clmDefaultValueId
            defaultRateParams = defaultRateParams
            description = Some description
        }

    let defaultValues_004_005_000 : list<ClmDefaultValue> =
        printfn "\n"

        data
        |> List.map getDefaultValue
        |> updateDescription (ModelDescription "All activated reactions - cat lig with similarity + all sugars playground.")
