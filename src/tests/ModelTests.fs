#nowarn "3391"
namespace Tests

open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
open Tests.Helpers

module ModelTests =

    [<Fact>]
    let ``empty model has no constraints or objective`` () =
        let m = cpModel { () }
        Assert.Empty m.Constraints
        Assert.True m.Objective.IsNone

    [<Fact>]
    let ``add keeps constraints newest-first and addAll preserves order`` () =
        let x = intVar "x" (0L, 5L)
        let c1 = x .>= 1L
        let c2 = x .>= 2L
        let c3 = x .>= 3L

        let m =
            cpModel {
                add c1
                addAll [ c2; c3 ]
            }

        Assert.Equal<Constraint list>([ c3; c2; c1 ], m.Constraints)

    [<Fact>]
    let ``maximize and minimize set the objective, last one wins`` () =
        let x = intVar "x" (0L, 5L)

        let m =
            cpModel {
                maximize x
                minimize x
            }

        match m.Objective with
        | Some(Minimize _) -> ()
        | other -> failwith $"Unexpected objective {other}"

    [<Fact>]
    let ``maximize finds the upper bound of a constrained sum`` () =
        let x = intVar "x" (0L, 10L)
        let y = intVar "y" (0L, 10L)

        let m =
            cpModel {
                add (x + y .<= 8L)
                add (x .>= 2L)
                maximize (x + y)
            }

        let r = values (solve m)
        Assert.Equal(8L, r["x"] + r["y"])
        Assert.True(r["x"] >= 2L)

    [<Fact>]
    let ``minimize finds the lower bound`` () =
        let x = intVar "x" (0L, 10L)
        let y = intVar "y" (0L, 10L)

        let m =
            cpModel {
                add (x + y .>= 8L)
                minimize (3L * x + y)
            }

        let r = values (solve m)
        Assert.Equal(0L, r["x"])
        Assert.Equal(8L, r["y"])

    [<Fact>]
    let ``a model without an objective reports a solution`` () =
        let x = intVar "x" (0L, 3L)

        match solve (cpModel { add (x .>= 2L) }) with
        | Optimal _
        | Feasible _ -> ()
        | other -> failwith $"Unexpected {other}"

    [<Fact>]
    let ``contradictory constraints are infeasible`` () =
        let x = intVar "x" (0L, 10L)

        assertInfeasible (
            solve (
                cpModel {
                    add (x .>= 6L)
                    add (x .<= 4L)
                }
            )
        )

    [<Fact>]
    let ``solutions contain every referenced variable by name`` () =
        let x = intVar "x" (0L, 3L)
        let y = intVar "y" (0L, 3L)

        let r =
            values (
                solve (
                    cpModel {
                        add (x .== 1L)
                        add (y .== 2L)
                    }
                )
            )

        Assert.Equal<(string * int64) list>([ "x", 1L; "y", 2L ], Map.toList r)

    [<Fact>]
    let ``variables used only in the objective are discovered`` () =
        let x = intVar "x" (0L, 4L)
        let r = values (solve (cpModel { maximize x }))
        Assert.Equal(4L, r["x"])

    [<Fact>]
    let ``variables used only inside an interval are discovered`` () =
        let s = intVar "s" (0L, 4L)
        let i = fixedSizeIntervalVar "i" s 1L

        let r =
            values (
                solve (
                    cpModel {
                        add (NoOverlap [ i ])
                        maximize s
                    }
                )
            )

        Assert.Equal(4L, r["s"])

    [<Fact>]
    let ``a 4-queens-style model with boolean grid and ExactlyOne`` () =
        let q = boolVarMatrix "q" 4 4

        let m =
            cpModel {
                addAll
                    [
                        for i in 0..3 do
                            ExactlyOne [ for j in 0..3 -> q[i, j] ]
                            ExactlyOne [ for j in 0..3 -> q[j, i] ]
                    ]
                // no two queens on a diagonal
                addAll
                    [
                        for d in -3 .. 3 do
                            AtMostOne
                                [
                                    for i in 0..3 do
                                        let j = i + d

                                        if j >= 0 && j < 4 then
                                            q[i, j]
                                ]

                            AtMostOne
                                [
                                    for i in 0..3 do
                                        let j = 3 - i + d

                                        if j >= 0 && j < 4 then
                                            q[i, j]
                                ]
                    ]
            }

        let r = values (solve m)
        Assert.Equal(4L, r |> Map.toSeq |> Seq.sumBy snd)

    [<Fact>]
    let ``Expr equality is by reference`` () =
        let x = intVar "x" (0L, 1L)
        let y = intVar "x" (0L, 1L)
        Assert.False(x.Equals y)
        Assert.True(x.Equals x)

    // --- Model composition: extend / Model.* ---

    [<Fact>]
    let ``extend keeps the base constraints older than the new ones`` () =
        let x = intVar "x" (0L, 5L)
        let c1 = x .>= 1L
        let c2 = x .>= 2L
        let c3 = x .>= 3L

        let baseModel =
            cpModel {
                add c1
                add c2
            }

        let derived =
            cpModel {
                extend baseModel
                add c3
            }

        Assert.Equal<Constraint list>([ c3; c2; c1 ], derived.Constraints)

    [<Fact>]
    let ``extend does not change the base model`` () =
        let x = intVar "x" (0L, 5L)
        let baseModel = cpModel { add (x .>= 1L) }

        let _derived =
            cpModel {
                extend baseModel
                add (x .>= 2L)
                maximize x
            }

        Assert.Equal(1, baseModel.Constraints.Length)
        Assert.True baseModel.Objective.IsNone

    [<Fact>]
    let ``extend branches one base model into independent scenarios`` () =
        let x = intVar "x" (0L, 10L)
        let rules = cpModel { add (x .<= 10L) }

        let feasible =
            cpModel {
                extend rules
                add (x .>= 5L)
                minimize x
            }

        let infeasible =
            cpModel {
                extend rules
                add (x .>= 11L)
            }

        Assert.Equal(5L, (values (solve feasible))["x"])
        assertInfeasible (solve infeasible)
        // the base is still solvable after the branches were built and solved
        Assert.Equal(
            10L,
            (values (
                solve (
                    cpModel {
                        extend rules
                        maximize x
                    }
                )
            ))["x"]
        )

    [<Fact>]
    let ``extend keeps the base objective unless the block sets another`` () =
        let x = intVar "x" (0L, 10L)

        let baseModel =
            cpModel {
                add (x .<= 7L)
                maximize x
            }

        let inherited = cpModel { extend baseModel }

        let overridden =
            cpModel {
                extend baseModel
                minimize x
            }

        Assert.Equal(7L, (values (solve inherited))["x"])
        Assert.Equal(0L, (values (solve overridden))["x"])

    [<Fact>]
    let ``extend uses the extended model's objective over the base's`` () =
        let x = intVar "x" (0L, 10L)
        let baseModel = cpModel { maximize x }
        let other = cpModel { minimize x }

        Assert.Equal(
            0L,
            (values (
                solve (
                    cpModel {
                        extend baseModel
                        extend other
                    }
                )
            ))["x"]
        )

    [<Fact>]
    let ``extend can be chained and combined with addAll`` () =
        let x = intVar "x" (0L, 10L)
        let a = cpModel { add (x .>= 2L) }

        let b =
            cpModel {
                extend a
                add (x .<= 8L)
            }

        let c =
            cpModel {
                extend b
                addAll [ x .!= 2L; x .!= 3L ]
                minimize x
            }

        Assert.Equal(4L, (values (solve c))["x"])

    [<Fact>]
    let ``Model functions add constraints in order`` () =
        let x = intVar "x" (0L, 10L)
        let c1 = x .>= 1L
        let c2 = x .>= 2L
        let c3 = x .>= 3L
        let m = emptyModel |> Model.add c1 |> Model.addAll [ c2; c3 ]
        Assert.Equal<Constraint list>([ c3; c2; c1 ], m.Constraints)
        let merged = Model.merge (emptyModel |> Model.add c1) (emptyModel |> Model.add c2)
        Assert.Equal<Constraint list>([ c2; c1 ], merged.Constraints)
