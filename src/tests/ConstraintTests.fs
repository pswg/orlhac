#nowarn "3391"
namespace Tests

open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
open Tests.Helpers

module ConstraintTests =

    // --- Linear comparisons ---

    let private solveWith (cmp: Expr -> Expr -> Constraint) (k: int64) =
        let x = intVar "x" (0L, 10L)

        let lo =
            (values (
                solve (
                    cpModel {
                        add (cmp x (Const k))
                        minimize x
                    }
                )
            ))["x"]

        let hi =
            (values (
                solve (
                    cpModel {
                        add (cmp x (Const k))
                        maximize x
                    }
                )
            ))["x"]

        lo, hi

    [<Fact>]
    let ``strict less than excludes the bound`` () =
        Assert.Equal((0L, 4L), solveWith (.<) 5L)

    [<Fact>]
    let ``strict greater than excludes the bound`` () =
        Assert.Equal((6L, 10L), solveWith (.>) 5L)

    [<Fact>]
    let ``less or equal includes the bound`` () =
        Assert.Equal((0L, 5L), solveWith (.<=) 5L)

    [<Fact>]
    let ``greater or equal includes the bound`` () =
        Assert.Equal((5L, 10L), solveWith (.>=) 5L)

    [<Fact>]
    let ``equality pins the value`` () =
        Assert.Equal((5L, 5L), solveWith (.==) 5L)

    [<Fact>]
    let ``inequality excludes one value`` () =
        let x = intVar "x" (4L, 6L)

        let m =
            cpModel {
                add (x .!= 5L)
                add (x .!= 4L)
            }

        Assert.Equal(6L, (values (solve m))["x"])

    // --- Arithmetic ---

    [<Fact>]
    let ``addition and scaling combine`` () =
        let x = intVar "x" (0L, 10L)
        let y = intVar "y" (0L, 10L)

        let m =
            cpModel {
                add (2L * x + y .== 7L)
                add (x .== 3L)
            }

        Assert.Equal(1L, (values (solve m))["y"])

    [<Fact>]
    let ``subtraction and unary minus`` () =
        let x = intVar "x" (0L, 10L)
        let y = intVar "y" (0L, 10L)

        let m =
            cpModel {
                add (x - y .== 2L)
                add (-y .== -3L)
            }

        let r = values (solve m)
        Assert.Equal(5L, r["x"])
        Assert.Equal(3L, r["y"])

    [<Fact>]
    let ``constants may appear on either side`` () =
        let x = intVar "x" (0L, 10L)

        let m =
            cpModel {
                add (10L - x .== 4L)
                add (1L + x .== 7L)
            }

        Assert.Equal(6L, (values (solve m))["x"])

    [<Fact>]
    let ``Seq.sum builds a sum expression`` () =
        let xs = intVarArray "x" 4 (0L, 5L)
        let m = cpModel { add (Seq.sum xs .== 20L) }
        Assert.Equal(20L, values (solve m) |> Map.toSeq |> Seq.sumBy snd)

    // --- AllDifferent ---

    [<Fact>]
    let ``AllDifferent forces distinct values`` () =
        let xs = intVarArray "x" 3 (1L, 3L)
        let r = values (solve (cpModel { add (AllDifferent(List.ofArray xs)) }))
        Assert.Equal(3, r |> Map.toSeq |> Seq.map snd |> Seq.distinct |> Seq.length)

    [<Fact>]
    let ``AllDifferent is infeasible when the domain is too small`` () =
        let xs = intVarArray "x" 3 (1L, 2L)
        assertInfeasible (solve (cpModel { add (AllDifferent(List.ofArray xs)) }))

    [<Fact>]
    let ``a 4x4 latin square solves`` () =
        let g = intVarMatrix "g" 4 4 (1L, 4L)

        let m =
            cpModel {
                addAll
                    [
                        for i in 0..3 do
                            AllDifferent [ for j in 0..3 -> g[i, j] ]
                            AllDifferent [ for j in 0..3 -> g[j, i] ]
                    ]
            }

        let r = values (solve m)

        for i in 0..3 do
            let row = [ for j in 0..3 -> r[$"g[{i},{j}]"] ] |> List.sort
            Assert.Equal<int64 list>([ 1L; 2L; 3L; 4L ], row)

    // --- Literal constraints ---

    let private bools n = boolVarArray "b" n

    let private assignment (r: Map<string, int64>) n = [ for i in 0 .. n - 1 -> r[$"b[{i}]"] ]

    [<Fact>]
    let ``AtLeastOne forbids all false`` () =
        let b = bools 3

        let m =
            cpModel {
                add (AtLeastOne(List.ofArray b))
                minimize (Seq.sum b)
            }

        Assert.Equal(1L, List.sum (assignment (values (solve m)) 3))

    [<Fact>]
    let ``AtMostOne allows at most one true`` () =
        let b = bools 3

        let m =
            cpModel {
                add (AtMostOne(List.ofArray b))
                maximize (Seq.sum b)
            }

        Assert.Equal(1L, List.sum (assignment (values (solve m)) 3))

    [<Fact>]
    let ``AtMostOne allows none`` () =
        let b = bools 3

        let m =
            cpModel {
                add (AtMostOne(List.ofArray b))
                minimize (Seq.sum b)
            }

        Assert.Equal(0L, List.sum (assignment (values (solve m)) 3))

    [<Fact>]
    let ``ExactlyOne forces exactly one true`` () =
        let b = bools 4

        let lo =
            values (
                solve (
                    cpModel {
                        add (ExactlyOne(List.ofArray b))
                        minimize (Seq.sum b)
                    }
                )
            )

        let hi =
            values (
                solve (
                    cpModel {
                        add (ExactlyOne(List.ofArray b))
                        maximize (Seq.sum b)
                    }
                )
            )

        Assert.Equal(1L, List.sum (assignment lo 4))
        Assert.Equal(1L, List.sum (assignment hi 4))

    [<Fact>]
    let ``ExactlyOne is infeasible with contradictory literals`` () =
        let b = bools 2

        let m =
            cpModel {
                add (ExactlyOne(List.ofArray b))
                add (b[0] .== 1L)
                add (b[1] .== 1L)
            }

        assertInfeasible (solve m)

    [<Fact>]
    let ``AllOf forces every literal true`` () =
        let b = bools 3
        let r = values (solve (cpModel { add (AllOf(List.ofArray b)) }))
        Assert.Equal<int64 list>([ 1L; 1L; 1L ], assignment r 3)

    [<Fact>]
    let ``negated literals are supported`` () =
        let b = bools 2
        let r = values (solve (cpModel { add (AllOf [ not' b[0]; b[1] ]) }))
        Assert.Equal<int64 list>([ 0L; 1L ], assignment r 2)

    [<Fact>]
    let ``literal constraints reject non-boolean variables`` () =
        let x = intVar "x" (0L, 5L)
        let m = cpModel { add (AtLeastOne [ x ]) }
        Assert.Throws<System.ArgumentException>(fun () -> solve m |> ignore) |> ignore

    [<Fact>]
    let ``a boolean can also be used arithmetically`` () =
        let b = boolVar "b"
        let x = intVar "x" (0L, 10L)

        let m =
            cpModel {
                add (x .== 3L * b + 2L)
                maximize x
            }

        let r = values (solve m)
        Assert.Equal(5L, r["x"])
        Assert.Equal(1L, r["b"])

    // --- OnlyEnforceIf ---

    [<Fact>]
    let ``OnlyEnforceIf enforces when the literal is true`` () =
        let b = boolVar "b"
        let x = intVar "x" (0L, 10L)

        let m =
            cpModel {
                add (b .== 1L)
                add (onlyEnforceIf [ b ] (x .>= 8L))
                minimize x
            }

        Assert.Equal(8L, (values (solve m))["x"])

    [<Fact>]
    let ``OnlyEnforceIf is relaxed when the literal is false`` () =
        let b = boolVar "b"
        let x = intVar "x" (0L, 10L)

        let m =
            cpModel {
                add (b .== 0L)
                add (onlyEnforceIf [ b ] (x .>= 8L))
                minimize x
            }

        Assert.Equal(0L, (values (solve m))["x"])

    [<Fact>]
    let ``OnlyEnforceIf supports a negated literal`` () =
        let b = boolVar "b"
        let x = intVar "x" (0L, 10L)

        let m =
            cpModel {
                add (b .== 0L)
                add (onlyEnforceIf [ not' b ] (x .>= 8L))
                minimize x
            }

        Assert.Equal(8L, (values (solve m))["x"])

    [<Fact>]
    let ``OnlyEnforceIf with several literals needs all of them`` () =
        let a = boolVar "a"
        let b = boolVar "b"
        let x = intVar "x" (0L, 10L)

        let enforced =
            cpModel {
                add (a .== 1L)
                add (b .== 1L)
                add (onlyEnforceIf [ a; b ] (x .>= 8L))
                minimize x
            }

        let relaxed =
            cpModel {
                add (a .== 1L)
                add (b .== 0L)
                add (onlyEnforceIf [ a; b ] (x .>= 8L))
                minimize x
            }

        Assert.Equal(8L, (values (solve enforced))["x"])
        Assert.Equal(0L, (values (solve relaxed))["x"])
