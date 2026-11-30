#nowarn "3391"
namespace Tests

open System
open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
open Tests.Helpers

module StatisticsTests =

    let private x = intVar "x" (0L, 10L)
    let private y = intVar "y" (0L, 10L)

    let private withObjective =
        cpModel {
            add (x + y .<= 8L)
            maximize (x + 2L * y)
        }

    let private objectiveOf (s: Solution) = (solved s).[x + 2L * y]

    [<Fact>]
    let ``solveWithStats returns the same solution as solve`` () =
        let sol, _ = solveWithStats withObjective
        Assert.Equal(objectiveOf (solve withObjective), objectiveOf sol)

    [<Fact>]
    let ``objective value matches the evaluated objective`` () =
        let sol, stats = solveWithStats withObjective
        Assert.Equal(Some(float (objectiveOf sol)), stats.ObjectiveValue)
        Assert.Equal(stats.ObjectiveValue, stats.BestObjectiveBound)

    [<Fact>]
    let ``no objective gives no objective values`` () =
        let _, stats = solveWithStats (cpModel { add (x .== 1L) })
        Assert.Equal(None, stats.ObjectiveValue)
        Assert.Equal(None, stats.BestObjectiveBound)

    [<Fact>]
    let ``infeasible model gives no objective values`` () =
        let sol, stats = solveWithStats (cpModel { add (x .> 20L) })
        assertInfeasible sol
        Assert.Equal(None, stats.ObjectiveValue)

    [<Fact>]
    let ``wall time is not negative`` () =
        let _, stats = solveWithStats withObjective
        Assert.True(stats.WallTime >= TimeSpan.Zero)

    let private pairs = cpModel { add (x + y .== 3L) }

    [<Fact>]
    let ``solveAllWithStats yields the same solutions as solveAll`` () =
        let key (s: SolutionValues) = s[x], s[y]
        let a = solveAll pairs |> Seq.map key |> Seq.toList
        let b = solveAllWithStats pairs |> Seq.map (fst >> key) |> Seq.toList
        Assert.Equal<(int64 * int64) list>(a, b)

    [<Fact>]
    let ``solveAllWithStats counters never decrease`` () =
        let stats = solveAllWithStats pairs |> Seq.map snd |> Seq.toList
        Assert.NotEmpty stats

        Assert.True(
            stats
            |> List.pairwise
            |> List.forall (fun (a, b) -> b.WallTime >= a.WallTime && b.Conflicts >= a.Conflicts)
        )

    [<Fact>]
    let ``solveAllWithStats has no objective values`` () =
        let stats =
            solveAllWithStats withObjective |> Seq.truncate 1 |> Seq.map snd |> Seq.toList

        Assert.All(
            stats,
            fun s ->
                Assert.Equal(None, s.ObjectiveValue)
                Assert.Equal(None, s.BestObjectiveBound)
        )

    [<Fact>]
    let ``taking one pair leaves the engine usable`` () =
        Assert.Equal(1, solveAllWithStats pairs |> Seq.truncate 1 |> Seq.length)
        Assert.Equal(4, solveAllWithStats pairs |> Seq.length)
