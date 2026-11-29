#nowarn "3391"
namespace Examples

open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine

module domains =
    let run =
        // explicit domains
        let a = var "a" (Range(0L, 10L))

        let b =
            var
                "b"
                (Values[1L
                        3L
                        5L
                        7L])

        // implicit domains
        let c = intVar "c" (0L, 10L)
        let d = intVar "d" [ 1L; 3L; 5L; 7L ]

        // range syntax
        let e = intVar "e" [ 0L .. 10L ]

        let x = intVar "x" (0L, 10L)
        let y = intVar "y" [ 1L; 3L; 5L; 7L ]

        // presence literals must have a {0, 1} domain
        let p = boolVar "p"

        let i = fixedSizeIntervalVar "i" x 3L
        let j = optionalIntervalVar "j" y (y + 2L) p

        let model =
            cpModel {
                add (x + y .<= 8L)
                add (x .>= 2L)
                add (Seq.sum [ a; b; c; d; e; x; y ] .== 20L)
                add (NoOverlap [ i; j ])
                add (onlyEnforceIf [ p ] (x .>= y))
                maximize (x + y)
            }

        let solution = solve model

        printfn
            "solution %s"
            (match solution with
             | Feasible vars -> sprintf "feasible x=%d y=%d p=%d" vars[x] vars[y] vars[p]
             | Optimal vars -> sprintf "optimal x=%d y=%d p=%d" vars[x] vars[y] vars[p]
             | Infeasible -> "infeasible"
             | Unknown -> "unknown")
