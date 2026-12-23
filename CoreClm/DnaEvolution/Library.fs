namespace DnaEvolution

open Softellect.Math.Primitives

module Levenshtein =

    /// Computes Levenshtein distance.
    /// http://www.fssnip.net/bj/title/Levenshtein-distance
    let levenshtein (word1 : Word) (word2 : Word) : EditDistance =
        let preprocess = fun (word : Word) -> word.value.ToLower().ToCharArray()
        let chars1, chars2 = preprocess word1, preprocess word2
        let m, n = chars1.Length, chars2.Length
        let table : int[,] = Array2D.zeroCreate (m + 1) (n + 1)

        for i in 0..m do
            for j in 0..n do
                match i, j with
                | i, 0 -> table.[i, j] <- i
                | 0, j -> table.[i, j] <- j
                | _, _ ->
                    let delete = table.[i-1, j] + 1
                    let insert = table.[i, j-1] + 1

                    let substitute =
                        if chars1.[i - 1] = chars2.[j - 1]
                            then table.[i-1, j-1] //same character
                            else table.[i-1, j-1] + 2
                    table.[i, j] <- List.min [delete; insert; substitute]

        EditDistance table.[m, n]

    type DnaLetter =
        | A
        | B
        | C
        | D

        static member all = [| A; B; C; D |]


    /// The two strands of one molecule.
    type Dna =
        {
            firstStrand : List<DnaLetter>
            secondStrand : List<DnaLetter>
        }
