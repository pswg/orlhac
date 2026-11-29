#nowarn "3391"
namespace Tests

open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
open Tests.Helpers

module IntervalTests =

    [<Fact>]
    let ``intervalVar keeps start and end`` () =
        let s = intVar "s" (0L, 10L)
        let i = intervalVar "i" s (s + 4L)
        Assert.Equal("i", i.Name)
        Assert.True(i.Presence.IsNone)

    [<Fact>]
    let ``fixedSizeIntervalVar derives its end from the size`` () =
        let s = intVar "s" (0L, 10L)
        let i = fixedSizeIntervalVar "i" s 3L

        match i.End with
        | Add(_, Const 3L) -> ()
        | other -> failwith $"Unexpected end expression {other}"

    [<Fact>]
    let ``optionalIntervalVar requires a boolean presence`` () =
        let s = intVar "s" (0L, 10L)
        let notBool = intVar "n" (0L, 3L)

        Assert.Throws<System.ArgumentException>(fun () -> optionalIntervalVar "i" s (s + 1L) notBool |> ignore)
        |> ignore

        Assert.True((optionalIntervalVar "i" s (s + 1L) (boolVar "p")).Presence.IsSome)

    [<Fact>]
    let ``NoOverlap separates two intervals`` () =
        let a = intVar "a" (0L, 10L)
        let b = intVar "b" (0L, 10L)
        let ia = fixedSizeIntervalVar "ia" a 3L
        let ib = fixedSizeIntervalVar "ib" b 3L

        let m =
            cpModel {
                add (NoOverlap [ ia; ib ])
                add (a .== 2L)
                minimize b
            }

        let r = values (solve m)
        // b must start at or after a's end (5) or finish by a's start (2), the latter impossible from 0
        Assert.True(r["b"] >= 5L || r["b"] + 3L <= 2L)
        Assert.Equal(5L, r["b"])

    [<Fact>]
    let ``NoOverlap is infeasible when the horizon is too short`` () =
        let a = intVar "a" (0L, 2L)
        let b = intVar "b" (0L, 2L)
        let ia = fixedSizeIntervalVar "ia" a 5L
        let ib = fixedSizeIntervalVar "ib" b 5L
        assertInfeasible (solve (cpModel { add (NoOverlap [ ia; ib ]) }))

    [<Fact>]
    let ``interval size is end minus start`` () =
        // two variable ends: needs an auxiliary size variable under the hood
        let s = intVar "s" (0L, 5L)
        let e = intVar "e" (7L, 20L)
        let i = intervalVar "i" s e
        let other = fixedSizeIntervalVar "other" (intVar "o" (0L, 20L)) 2L

        let m =
            cpModel {
                add (NoOverlap [ i; other ])
                add (s .== 1L)
                add (e .== 7L)
            }

        let r = values (solve m)
        Assert.Equal(1L, r["s"])
        Assert.Equal(7L, r["e"])

    [<Fact>]
    let ``an absent optional interval does not conflict`` () =
        let a = intVar "a" (0L, 5L)
        let p = boolVar "p"
        let fixedI = fixedSizeIntervalVar "fixed" (intVar "f" (0L, 0L)) 5L
        let opt = optionalIntervalVar "opt" a (a + 5L) p
        // both want to start in [0,5] and last 5, so they could only coexist if opt is absent
        let m =
            cpModel {
                add (NoOverlap [ fixedI; opt ])
                add (a .== 0L)
            }

        let r = values (solve m)
        Assert.Equal(0L, r["p"])

    [<Fact>]
    let ``a present optional interval is scheduled`` () =
        let a = intVar "a" (0L, 10L)
        let p = boolVar "p"
        let fixedI = fixedSizeIntervalVar "fixed" (intVar "f" (0L, 0L)) 5L
        let opt = optionalIntervalVar "opt" a (a + 3L) p

        let m =
            cpModel {
                add (NoOverlap [ fixedI; opt ])
                add (p .== 1L)
                minimize a
            }

        Assert.Equal(5L, (values (solve m))["a"])

    [<Fact>]
    let ``declaring two different intervals with one name is rejected`` () =
        let s = intVar "s" (0L, 10L)
        let i1 = fixedSizeIntervalVar "dup" s 2L
        let i2 = fixedSizeIntervalVar "dup" s 2L
        let m = cpModel { add (NoOverlap [ i1; i2 ]) }

        Assert.Throws<System.InvalidOperationException>(fun () -> solve m |> ignore)
        |> ignore

    [<Fact>]
    let ``reusing one interval value across constraints is allowed`` () =
        let s = intVar "s" (0L, 10L)
        let t = intVar "t" (0L, 10L)
        let i = fixedSizeIntervalVar "i" s 2L
        let j = fixedSizeIntervalVar "j" t 2L

        let m =
            cpModel {
                add (NoOverlap [ i; j ])
                add (NoOverlap [ i; j ])
                add (s .== 0L)
                minimize t
            }

        Assert.Equal(2L, (values (solve m))["t"])

    [<Fact>]
    let ``an interval with two variable ends keeps start before end`` () =
        let s = intVar "s" (0L, 10L)
        let e = intVar "e" (0L, 10L)
        let i = intervalVar "i" s e

        let m =
            cpModel {
                add (NoOverlap [ i ])
                add (s .>= 4L)
                minimize e
            }

        let r = values (solve m)
        Assert.True(r["s"] <= r["e"])
        Assert.Equal(4L, r["e"])

    [<Fact>]
    let ``two variable-ended intervals cannot overlap`` () =
        let s1 = intVar "s1" (0L, 10L)
        let e1 = intVar "e1" (0L, 10L)
        let s2 = intVar "s2" (0L, 20L)
        let e2 = intVar "e2" (0L, 20L)
        let i1 = intervalVar "i1" s1 e1
        let i2 = intervalVar "i2" s2 e2

        let m =
            cpModel {
                add (NoOverlap [ i1; i2 ])
                add (e1 - s1 .== 4L)
                add (e2 - s2 .== 4L)
                add (s1 .== 3L)
                minimize s2
            }

        let r = values (solve m)
        Assert.True(r["s2"] >= 7L || r["e2"] <= 3L)
        Assert.Equal(7L, r["s2"])
