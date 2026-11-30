#nowarn "3391"
namespace Examples

open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine

module statistics =
    let run =
        let x = intVar "x" (0L, 10L)
        let y = intVar "y" (0L, 10L)

        let model =
            cpModel {
                add (x + y .<= 8L)
                maximize (x + 2L * y)
            }

        // One solve: the solution and the solver's counters
        let solution, stats = solveWithStats model

        match solution with
        | Optimal vars -> printfn "optimal x=%d y=%d" vars[x] vars[y]
        | _ -> printfn "no optimal solution"

        printfn
            "time=%A branches=%d conflicts=%d objective=%A bound=%A"
            stats.WallTime
            stats.Branches
            stats.Conflicts
            stats.ObjectiveValue
            stats.BestObjectiveBound

        // Infeasible: no objective values
        let _, bad = solveWithStats (cpModel { add (x .> 20L) })
        printfn "infeasible objective=%A" bad.ObjectiveValue

        // Enumeration: counters are cumulative at each solution
        solveAllWithStats (cpModel { add (x + y .== 3L) })
        |> Seq.truncate 3
        |> Seq.iter (fun (vars, s) -> printfn "x=%d y=%d at %A" vars[x] vars[y] s.WallTime)
