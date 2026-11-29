#nowarn "3391"
namespace Tests

open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
open Tests.Helpers

module EnumerationTests =

    let private x = intVar "x" (1L, 3L)
    let private y = intVar "y" (1L, 3L)
    let private pairs = cpModel { add (x .< y) }

    let private pairsOf sols =
        sols |> Seq.map (fun (s: SolutionValues) -> s[x], s[y]) |> Set.ofSeq

    [<Fact>]
    let ``solveAll yields every solution`` () =
        Assert.Equal<Set<int64 * int64>>(Set.ofList [ 1L, 2L; 1L, 3L; 2L, 3L ], pairsOf (solveAll pairs))

    [<Fact>]
    let ``infeasible model yields an empty sequence`` () =
        let m = cpModel { add (x .> 5L) }
        Assert.True(Seq.isEmpty (solveAll m))

    [<Fact>]
    let ``exactly one solution is detectable with truncate`` () =
        let one =
            cpModel {
                add (x .== 2L)
                add (y .== 3L)
            }

        Assert.Equal(1, solveAll one |> Seq.truncate 2 |> Seq.length)
        Assert.Equal(2, solveAll pairs |> Seq.truncate 2 |> Seq.length)

    [<Fact>]
    let ``enumerator resumes without repeating`` () =
        use e = (solveAll pairs).GetEnumerator()

        let got =
            [
                for _ in 1..3 ->
                    (Assert.True(e.MoveNext())
                     e.Current[x], e.Current[y])
            ]

        Assert.Equal(3, Set.count (Set.ofList got))
        Assert.False(e.MoveNext())

    [<Fact>]
    let ``early disposal stops the search`` () =
        let big =
            cpModel { add (allDifferent [ for i in 0..7 -> intVar $"v{i}" (0L, 7L) ]) }

        Assert.Equal(2, solveAll big |> Seq.truncate 2 |> Seq.length)

    [<Fact>]
    let ``objective is ignored and optimal solutions can be filtered`` () =
        let m =
            cpModel {
                add (x .< y)
                maximize (x + y)
            }

        Assert.Equal(3, Seq.length (solveAll m))
        let best = solved (solve m)

        let optimal =
            solveAll m |> Seq.filter (fun s -> s[x + y] = best[x + y]) |> Seq.toList

        Assert.Equal(1, optimal.Length)

    [<Fact>]
    let ``enumerating twice gives the same set`` () =
        let s = solveAll pairs
        Assert.Equal<Set<int64 * int64>>(pairsOf s, pairsOf s)
