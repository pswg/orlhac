#nowarn "3391"
namespace Tests

open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.SolverEngine

module Helpers =

    /// The variable assignment of an optimal or feasible solution; fails the test otherwise.
    let values (s: Solution) : Map<string, int64> =
        match s with
        | Optimal m
        | Feasible m -> m.AsMap
        | other -> failwith $"Expected a solution but got {other}"

    let isInfeasible (s: Solution) =
        match s with
        | Infeasible -> true
        | _ -> false

    let assertInfeasible (s: Solution) =
        Assert.True(isInfeasible s, $"Expected infeasible but got {s}")

    /// The raw SolutionValues of an optimal or feasible solution.
    let solved (s: Solution) : SolutionValues =
        match s with
        | Optimal m
        | Feasible m -> m
        | other -> failwith $"Expected a solution but got {other}"
