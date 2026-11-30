# Solving

## Flow

```mermaid
sequenceDiagram
    participant U as User code
    participant E as SolverEngine
    participant N as CpModel / CpSolver
    U->>E: solve model
    E->>E: discover vars and intervals
    E->>N: build CpModel
    E->>N: Solve
    N-->>E: status + values
    E-->>U: Solution
```

## `solve`

```fsharp
type Solution =
    | Optimal of SolutionValues
    | Feasible of SolutionValues
    | Infeasible
    | Unknown

solve : Model -> Solution
```

`Optimal` means the solver proved optimality (or the model has no objective and a solution exists). `Feasible` means a solution exists but the solver did not prove optimality. `Unknown` means no result in the time allowed.

## Read values

Index `SolutionValues` by `Var`, by `Expr`, or by name.

```fsharp
match solve model with
| Optimal v | Feasible v ->
    v[x]              // Var / Expr
    v[x + 2L * y]     // any expression over solved variables
    v["x"]            // name
    v[cells]          // Expr[] -> int64[], Expr[,] -> int64[,]
| _ -> ()
```

`v.AsMap` returns the raw name-to-value map. `v.ContainsKey name` tests for a name.

## `solveAll`

```fsharp
solveAll : Model -> seq<SolutionValues>
```

The sequence is lazy. The solver pauses between pulls. The objective is dropped. Dispose the enumerator early to stop the search.

```fsharp
solveAll model |> Seq.truncate 10 |> Seq.map (fun v -> v[x]) |> Seq.toList
```

## Statistics

`solveWithStats` returns the solution and the solver counters.

```fsharp
type SolverStats =
    { WallTime: TimeSpan
      Branches: int64
      Conflicts: int64
      ObjectiveValue: float option        // None without an objective or a solution
      BestObjectiveBound: float option }  // same condition

let solution, stats = solveWithStats model
printfn "%A branches=%d" stats.WallTime stats.Branches
```

`solveAllWithStats : Model -> seq<SolutionValues * SolverStats>` pairs each solution with the counters at the time the solver found it. The counters are cumulative since the search started, not per solution. The objective is dropped, so both objective fields are always `None`.

## Compose models

Models are immutable. Share a base model and extend it.

```fsharp
let baseModel = cpModel { add (x + y .<= 8L) }

let variant =
    cpModel {
        extend baseModel
        add (x .>= 2L)
        maximize (x + y)
    }
```

`Model.merge a b` does the same with two values. Constraints of `b` count as newer. The objective of `b` replaces the objective of `a` when `b` has one.

## Conditional constraints

```fsharp
let p = boolVar "p"
add (onlyEnforceIf [ p ] (x .>= y))
```

## Optional intervals

An optional interval takes part in `NoOverlap` only when its presence variable is true.

```fsharp
let a = fixedSizeIntervalVar "a" x 3L
let b = optionalIntervalVar "b" y (y + 2L) p

add (NoOverlap [ a; b ])
```

If an interval has `End - Start` that depends on two or more variables, the engine adds an auxiliary size variable. You do not need to handle it.

## Errors

| Cause | Result |
|---|---|
| Same variable name, different domains | `InvalidOperationException` |
| Same interval name, different `Interval` values | `InvalidOperationException` |
| `not'` on a non-boolean | `ArgumentException` |
| Presence or literal that is not a boolean variable | `ArgumentException` |
| Index by unknown name | `ArgumentException` |
