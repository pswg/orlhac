# API reference

All types are in `Orlhac.CpSat`.

```fsharp
open Orlhac.CpSat
open Orlhac.CpSat.Operators
open Orlhac.CpSat.CpSolverOps
open Orlhac.CpSat.SolverEngine
```

## Domains and variables

```fsharp
type IntDomain =
    | Range of lo: int64 * hi: int64
    | Values of int64 list

type Var = { Name: string; Domain: IntDomain }   // member IsBool
```

`IntDomain` converts implicitly from `int64 * int64` and `int64 list`. A `Var` is identified by name. Two declarations with the same name and different domains raise an error at solve time. `IsBool` is true when the domain is exactly {0, 1}.

## Expressions

```fsharp
type Expr =
    | Const of int64
    | Ref of Var
    | Not of Var            // 1 - b
    | Add of Expr * Expr
    | Scale of int64 * Expr
```

`Expr` supports `+`, `-`, unary `-`, and `*` with an `int64`. It converts implicitly from `bool`, `int64` and `Var`.

> `Expr` equality is by reference. Do not compare expressions with `=`.

## Intervals

```fsharp
type Interval =
    { Name: string; Start: Expr; End: Expr; Presence: Var option }
```

Size is `End - Start`. When `Presence` is set, the interval is optional. Use one `Interval` value everywhere you reference it. A second value with the same name raises an error.

## Constraints

| Case | Meaning |
|---|---|
| `Linear of Cmp * Expr * Expr` | Compare two expressions (`Lt Gt Le Ge Eq Ne`) |
| `AllDifferent of Expr list` | All values differ |
| `AtLeastOne of Expr list` | At least one literal is true |
| `AtMostOne of Expr list` | At most one literal is true |
| `ExactlyOne of Expr list` | Exactly one literal is true |
| `AllOf of Expr list` | All literals are true |
| `NoOverlap of Interval list` | No two present intervals overlap |
| `OnlyEnforceIf of Expr list * Constraint` | Enforce the inner constraint when all literals are true |

A literal is a boolean `Var` or its negation.

## Objective

```fsharp
type OptimizationGoal =
    | Maximize of Expr
    | Minimize of Expr
```

## Model

```fsharp
type Model = { Constraints: Constraint list; Objective: OptimizationGoal option }
```

Constraints are stored newest-first. `Model` is immutable.

```fsharp
let emptyModel : Model

Model.add    : Constraint -> Model -> Model
Model.addAll : Constraint seq -> Model -> Model
Model.merge  : Model -> Model -> Model   // second is newer; its objective wins if present
```

## Operators

Module `Operators`. F# `<=`, `=` return `bool`, so constraints use dotted forms.

```fsharp
x .<  y    x .>  y
x .<= y    x .>= y
x .== y    x .!= y
```

## Declaration helpers

Module `CpSolverOps`.

| Function | Result |
|---|---|
| `var name domain` | `Expr` with an `IntDomain` |
| `intVar name dom` | `Expr`. `dom` is `(lo, hi)` or `int64 list` |
| `varArray`, `intVarArray` | `Expr[]` named `name[i]` |
| `varMatrix`, `intVarMatrix` | `Expr[,]` named `name[r,c]` |
| `boolVar`, `boolVarArray`, `boolVarMatrix` | Boolean equivalents |
| `not' e` | Negation of a boolean variable |
| `intervalVar name start end'` | `Interval` |
| `fixedSizeIntervalVar name start size` | `Interval` with `end = start + size` |
| `optionalIntervalVar name start end' presence` | Optional `Interval` |
| `onlyEnforceIf literals c` | `OnlyEnforceIf` constraint |
| `allDifferent exprs` | `AllDifferent` constraint |

## Model builder

`cpModel { ... }` builds a `Model`. Each operation runs once per `for` item.

| Operation | Effect |
|---|---|
| `add c` | Add one constraint |
| `addAll cs` | Add a sequence of constraints |
| `extend m` | Start from model `m`. Later lines extend or override it |
| `maximize e` / `minimize e` | Set the objective |

```fsharp
let cells = intVarMatrix "cell" 4 4 (1L, 4L)

let model =
    cpModel {
        for r in 0..3 do
            add (allDifferent [ for c in 0..3 -> cells[r, c] ])
    }
```

## Statistics

Module `SolverEngine`.

```fsharp
type SolverStats =
    { WallTime: TimeSpan; Branches: int64; Conflicts: int64
      ObjectiveValue: float option; BestObjectiveBound: float option }

solveWithStats    : Model -> Solution * SolverStats
solveAllWithStats : Model -> seq<SolutionValues * SolverStats>
```

See [Solving](solving.md#statistics).
