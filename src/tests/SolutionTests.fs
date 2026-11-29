#nowarn "3391"
namespace Tests

open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
open Tests.Helpers

module SolutionTests =

    [<Fact>]
    let ``values are read by variable`` () =
        let x = intVar "x" (0L, 10L)
        let y = intVar "y" (0L, 10L)

        let sol =
            solved (
                solve (
                    cpModel {
                        add (x .== 4L)
                        add (y .== 7L)
                    }
                )
            )

        Assert.Equal(4L, sol[x])
        Assert.Equal(7L, sol[y])

    [<Fact>]
    let ``values can be read by name and by Var`` () =
        let x = intVar "x" (0L, 10L)
        let sol = solved (solve (cpModel { add (x .== 4L) }))
        Assert.Equal(4L, sol["x"])

        match x with
        | Ref v -> Assert.Equal(4L, sol[v])
        | _ -> failwith "expected Ref"

    [<Fact>]
    let ``expressions over variables are evaluated`` () =
        let x = intVar "x" (0L, 10L)
        let y = intVar "y" (0L, 10L)
        let b = boolVar "b"

        let sol =
            solved (
                solve (
                    cpModel {
                        add (x .== 4L)
                        add (y .== 7L)
                        add (b .== 0L)
                    }
                )
            )

        Assert.Equal(11L, sol[x + y])
        Assert.Equal(1L, sol[y - x - 2L])
        Assert.Equal(-8L, sol[-2L * x])
        Assert.Equal(1L, sol[not' b])
        Assert.Equal(5L, sol[Const 5L])

    [<Fact>]
    let ``array and matrix elements can be indexed directly`` () =
        let g = intVarMatrix "g" 2 2 (1L, 4L)

        let sol =
            solved (
                solve (
                    cpModel {
                        add (
                            AllDifferent
                                [
                                    for i in 0..1 do
                                        for j in 0..1 -> g[i, j]
                                ]
                        )
                    }
                )
            )

        let all =
            [
                for i in 0..1 do
                    for j in 0..1 -> sol[g[i, j]]
            ]
            |> List.sort

        Assert.Equal<int64 list>([ 1L; 2L; 3L; 4L ], all)

    [<Fact>]
    let ``reading an unreferenced variable explains why it is missing`` () =
        let x = intVar "x" (0L, 10L)
        let unused = intVar "unused" (0L, 10L)
        let sol = solved (solve (cpModel { add (x .== 1L) }))
        let ex = Assert.Throws<System.ArgumentException>(fun () -> sol[unused] |> ignore)
        Assert.Contains("unused", ex.Message)

    [<Fact>]
    let ``ContainsKey and AsMap expose the raw assignment`` () =
        let x = intVar "x" (0L, 10L)
        let sol = solved (solve (cpModel { add (x .== 2L) }))
        Assert.True(sol.ContainsKey "x")
        Assert.False(sol.ContainsKey "nope")
        Assert.Equal<Map<string, int64>>(Map.ofList [ "x", 2L ], sol.AsMap)

    [<Fact>]
    let ``pattern matching on a solution gives indexable values`` () =
        let x = intVar "x" (0L, 10L)

        let text =
            match solve (cpModel { add (x .== 6L) }) with
            | Optimal values
            | Feasible values -> sprintf "x=%i" values[x]
            | _ -> "no solution"

        Assert.Equal("x=6", text)

    [<Fact>]
    let ``a variable array is read as an int64 array`` () =
        let xs = intVarArray "x" 3 (0L, 9L)

        let sol =
            solved (
                solve (
                    cpModel {
                        add (xs[0] .== 1L)
                        add (xs[1] .== 2L)
                        add (xs[2] .== 3L)
                    }
                )
            )

        let read: int64[] = sol[xs]
        Assert.Equal<int64[]>([| 1L; 2L; 3L |], read)

    [<Fact>]
    let ``a variable matrix is read as an int64 matrix`` () =
        let g = intVarMatrix "g" 2 3 (0L, 20L)

        let m =
            cpModel {
                addAll
                    [
                        for r in 0..1 do
                            for c in 0..2 -> g[r, c] .== int64 (r * 10 + c)
                    ]
            }

        let read: int64[,] = (solved (solve m))[g]
        Assert.Equal(2, Array2D.length1 read)
        Assert.Equal(3, Array2D.length2 read)

        for r in 0..1 do
            for c in 0..2 do
                Assert.Equal(int64 (r * 10 + c), read[r, c])
