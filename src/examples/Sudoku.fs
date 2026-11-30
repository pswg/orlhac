#nowarn "3391"
namespace Examples

open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine

module Sudoku =
    /// The 81 cells, shared by the rules and every puzzle.
    let cells = intVarMatrix "cell" 9 9 (1L, 9L)

    /// Base model for sudoku, extend to build each puzzle.
    let baseModel: Model =
        cpModel {
            for i in 0..8 do
                // All cells in the i-th row are different
                add (AllDifferent [ for j in 0..8 -> cells[i, j] ])

                // All cells in the i-th column are different
                add (AllDifferent [ for j in 0..8 -> cells[j, i] ])

                // All cells in the i-th 3x3 box are different
                let r0, c0 = (i / 3) * 3, (i % 3) * 3
                add (AllDifferent [ for j in 0..8 -> cells[r0 + (j / 3), c0 + (j % 3)] ])
        }

    /// The rules plus one puzzle's givens.
    let forPuzzle (puzzle: int64 option[,]) : Model =
        cpModel {
            extend baseModel

            addAll
                [
                    for r in 0..8 do
                        for c in 0..8 do
                            match puzzle[r, c] with
                            | Some v -> cells[r, c] .== v
                            | None -> ()
                ]
        }

    let isSolvable (puzzle: int64 option[,]) =
        match solve (forPuzzle puzzle) with
        | Optimal _
        | Feasible _ -> true
        | Infeasible
        | Unknown -> false
