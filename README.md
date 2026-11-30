# orlhac

Constraint programming library for F#. It wraps Google OR-Tools CP-SAT.

You write a model as plain F# data: variables, expressions, constraints. The model stays pure. `SolverEngine.solve` translates it to a native `CpModel` only when you solve.

## Requirements

- .NET 10 SDK
- Google.OrTools 9.15 (restored by NuGet)

## Build

```bash
dotnet build orlhac.slnx
```

```bash
dotnet test src/tests/tests.fsproj
```

## Quick Start

```fsharp
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine

let x = intVar "x" (0L, 10L)
let y = intVar "y" [ 1L; 3L; 5L; 7L ]
let p = boolVar "p"

let j = optionalIntervalVar "j" y (y + 2L) p

let model =
    cpModel {
        add (x + y .<= 8L)
        add (NoOverlap [ fixedSizeIntervalVar "i" x 3L; j ])
        add (onlyEnforceIf [ p ] (x .>= y))
        maximize (x + y)
    }

match solve model with
| Optimal vars -> printfn "x=%d y=%d" vars[x] vars[y]
| Feasible vars -> printfn "feasible x=%d y=%d" vars[x] vars[y]
| Infeasible -> printfn "infeasible"
| Unknown -> printfn "unknown"
```

There is no declaration step. The engine automatically finds variables and intervals from the expressions that use them.

## How it works

A CP-SAT model is composed of _variables_, _domains_, _constraints_, and optionally, an _objective_. In this library, variables do not need to be defined inside the model but are rather discovered automatically through the constraints. All work happens inside `solve`/`solveAll`:

```mermaid
flowchart TD
    M["Model<br/>(constraints + objective)"] --> D
    D["1. Discover<br/>walk constraints<br/>collect variables + domains"] --> V
    V{"Check domains"}
    V -- conflicting --> X["InvalidOperationException"]
    V -- ok --> B
    B["2. Build native CpModel<br/>Make vars and CP-SAT constraints"] --> S
    S["3. CpSolver.Solve"] --> R
    R["4. Collect results<br/>Map status and values to solution"]
```

`solveAll` runs the same build step, drops the objective, then streams each solution lazily.

## Documentation

- [API reference](docs/api.md): types, operators, helpers, model builder.
- [Solving](docs/solving.md): `solve`, `solveAll`, reading values, composing models.

## TBD

The following features are planned but have not been implemented or are still in development.

- More `Cmp` types:
  - `(x .== abs y)` &mdash; absolute-equality
  - `(x .== y / 3)` &mdash; division-equality
  - `(x .== y % 3)` &mdash; modulus-equality
  - `(x .== y * 3)` &mdash; multiplication-equality
  - `(x .== max y_arr)` &mdash; maximum-equality
  - `(x .== min y_arr)` &mdash; minimum-equality
- Vector operators:
  - `(x_arr .== y_arr)` &mdash; vector equality
  - `(x_arr .<= y_arr)` &mdash; vector comparison
  - `x_arr + y` &mdash; vector / scalar arithmetic
  - `x_arr + y_arr` &mdash vector / vector arithmetic
- More constraint types (syntax is TBD)
  - Allowed table constraints
  - Forbidden table constraints
  - Circuit constraints
- Retrieving model and solver statistics
- Setting solver limits
- Other types of problem solvers
  - Linear programming
  - Network flow
  - Assignment
  - Scheduling
  - Packing
  - Routing
