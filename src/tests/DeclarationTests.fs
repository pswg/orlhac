#nowarn "3391"
namespace Tests

open Xunit
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
open Tests.Helpers

module DeclarationTests =

    let private varOf (e: Expr) =
        match e with
        | Ref v -> v
        | other -> failwith $"Expected Ref but got {other}"

    [<Fact>]
    let ``Var is identified by name and domain`` () =
        let a = varOf (var "x" (Range(0L, 5L)))
        let b = varOf (var "x" (Range(0L, 5L)))
        Assert.Equal(a, b)

    [<Fact>]
    let ``intVar accepts a range tuple`` () =
        Assert.Equal(Range(1L, 9L), (varOf (intVar "x" (1L, 9L))).Domain)

    [<Fact>]
    let ``intVar accepts a sparse list`` () =
        Assert.Equal(Values [ 1L; 3L ], (varOf (intVar "x" [ 1L; 3L ])).Domain)

    [<Fact>]
    let ``boolVar has a 0 to 1 domain`` () =
        let v = varOf (boolVar "b")
        Assert.Equal(Range(0L, 1L), v.Domain)
        Assert.True v.IsBool

    [<Fact>]
    let ``IsBool recognises a sparse zero-one domain in any order`` () =
        Assert.True (varOf (intVar "b" [ 1L; 0L; 1L ])).IsBool
        Assert.False (varOf (intVar "c" (0L, 2L))).IsBool
        Assert.False (varOf (intVar "d" [ 0L; 2L ])).IsBool

    [<Fact>]
    let ``array and matrix helpers name elements by index`` () =
        let arr = intVarArray "a" 3 (0L, 1L)
        let mat = intVarMatrix "m" 2 2 (0L, 1L)
        Assert.Equal<string list>([ "a[0]"; "a[1]"; "a[2]" ], [ for e in arr -> (varOf e).Name ])
        Assert.Equal("m[1,0]", (varOf mat[1, 0]).Name)
        Assert.Equal(4, mat.Length)

    [<Fact>]
    let ``not' negates and double negation restores`` () =
        let b = boolVar "b"

        match not' b with
        | Not v -> Assert.Equal("b", v.Name)
        | other -> failwith $"Expected Not but got {other}"

        match not' (not' b) with
        | Ref v -> Assert.Equal("b", v.Name)
        | other -> failwith $"Expected Ref but got {other}"

    [<Fact>]
    let ``not' rejects non-boolean variables`` () =
        Assert.Throws<System.ArgumentException>(fun () -> not' (intVar "x" (0L, 5L)) |> ignore)
        |> ignore

    [<Fact>]
    let ``unreferenced variables are not part of the solution`` () =
        let _unused = intVar "unused" (0L, 5L)
        let x = intVar "x" (0L, 5L)
        let m = cpModel { add (x .== 3L) }
        let r = values (solve m)
        Assert.False(r.ContainsKey "unused")
        Assert.Equal(3L, r["x"])

    [<Fact>]
    let ``same name with the same domain is the same variable`` () =
        let x1 = intVar "x" (0L, 5L)
        let x2 = intVar "x" (0L, 5L)

        let m =
            cpModel {
                add (x1 .== 2L)
                add (x2 .== 2L)
            }

        Assert.Equal(2L, (values (solve m))["x"])

    [<Fact>]
    let ``same name with different domains is rejected`` () =
        let x1 = intVar "x" (0L, 5L)
        let x2 = intVar "x" (0L, 9L)

        let m =
            cpModel {
                add (x1 .>= 0L)
                add (x2 .>= 0L)
            }

        Assert.Throws<System.InvalidOperationException>(fun () -> solve m |> ignore)
        |> ignore

    [<Fact>]
    let ``range domain bounds are respected`` () =
        let x = intVar "x" (3L, 7L)
        let lo = values (solve (cpModel { minimize x }))
        let hi = values (solve (cpModel { maximize x }))
        Assert.Equal(3L, lo["x"])
        Assert.Equal(7L, hi["x"])

    [<Fact>]
    let ``sparse domain only takes listed values`` () =
        let x = intVar "x" [ 2L; 5L; 11L ]

        let m =
            cpModel {
                add (x .<= 10L)
                maximize x
            }

        Assert.Equal(5L, (values (solve m))["x"])
        assertInfeasible (solve (cpModel { add (x .== 4L) }))
