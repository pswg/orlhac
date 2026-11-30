#nowarn "3391"
namespace Orlhac

open Google.OrTools.LinearSolver

/// A pure, declarative wrapper over the OR-Tools CP-SAT API.
/// Models are built as plain data (variables, expressions, constraints) and only translated
/// into a native CpModel by SolverEngine.solve.
module CpSat =

    // --- Domains ---

    /// The set of values an integer variable may take.
    type IntDomain =
        /// All integers in [lo, hi].
        | Range of lo: int64 * hi: int64
        /// An explicit (sparse) set of values.
        | Values of int64 list
        (* removed - causes confusion with Interval entities
        /// A union of closed intervals, e.g. [(0L, 5L); (10L, 20L)].
        | Intervals of (int64 * int64) list
        *)

        static member op_Implicit(range: int64 * int64) : IntDomain = Range range
        static member op_Implicit(values: int64 list) : IntDomain = Values values

    // --- Variables ---

    /// A decision variable, identified by its name. Declaring the same name twice is fine as long
    /// as the domain matches. Booleans are integer variables whose domain is {0, 1}; see Var.IsBool.
    type Var =
        {
            Name: string
            Domain: IntDomain
        }

        /// True when the domain is exactly {0, 1}, however it was written.
        member this.IsBool =
            match this.Domain with
            | Range(0L, 1L) -> true
            | Values vs -> List.sort (List.distinct vs) = [ 0L; 1L ]
            | _ -> false

    // --- Expressions ---

    /// A linear expression over variables. Booleans take part as 0/1 values.
    [<CustomEquality; NoComparison>]
    type Expr =
        | Const of int64
        | Ref of Var
        /// The negation (1 - b) of a boolean variable.
        | Not of Var
        | Add of Expr * Expr
        | Scale of int64 * Expr

        override this.Equals(o) = obj.ReferenceEquals(this, o)

        override this.GetHashCode() =
            System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode this

        static member Zero = Const 0L

        static member (+)(a: Expr, b: Expr) = Add(a, b)
        static member (+)(a: Expr, b: int64) = Add(a, Const b)
        static member (+)(a: int64, b: Expr) = Add(Const a, b)
        static member (-)(a: Expr, b: Expr) = Add(a, Scale(-1L, b))
        static member (-)(a: Expr, b: int64) = Add(a, Const(-b))
        static member (-)(a: int64, b: Expr) = Add(Const a, Scale(-1L, b))
        static member (*)(k: int64, a: Expr) = Scale(k, a)
        static member (*)(a: Expr, k: int64) = Scale(k, a)
        static member (~-)(a: Expr) = Scale(-1L, a)
        static member op_Implicit(b: bool) : Expr = Const(if b then 1L else 0L)
        static member op_Implicit(n: int64) : Expr = Const n
        static member op_Implicit(v: Var) : Expr = Ref v

    // --- Intervals ---

    /// An interval, a logical entity spanning from a start expression to an end expression
    /// (its size is End - Start). When Presence is set the interval is optional and only
    /// takes part in constraints while that boolean variable is true. Intervals are identified
    /// by name; use one Interval value everywhere an interval is referenced.
    type Interval =
        {
            Name: string
            Start: Expr
            End: Expr
            Presence: Var option
        }

    // --- Constraints & objective ---

    type Cmp =
        | Lt
        | Gt
        | Le
        | Ge
        | Eq
        | Ne

    type Constraint =
        /// Linear comparison
        | Linear of Cmp * Expr * Expr

        /// Each variable has a different value
        | AllDifferent of Expr list

        /// At least one of the boolean variables (or negations) is true.
        | AtLeastOne of Expr list

        /// At most one of the boolean variables (or negations) is true.
        | AtMostOne of Expr list

        /// Exactly one of the boolean variables (or negations) is true.
        | ExactlyOne of Expr list

        /// All of the boolean variables (or negations) are true.
        | AllOf of Expr list

        /// Intervals have no overlapping ranges
        | NoOverlap of Interval list

        /// Enforce the inner constraint only when all the given literals are true.
        | OnlyEnforceIf of Expr list * Constraint

    /// Alias that stays usable where Google.OrTools.Sat.Constraint is in scope.
    type ModelConstraint = Constraint

    type OptimizationGoal =
        | Maximize of Expr
        | Minimize of Expr

    // --- Model ---

    /// The declarative problem: just constraints and an objective. Variables and intervals are
    /// discovered from the expressions that mention them when the model is solved.
    /// Constraints are stored newest-first.
    type Model =
        {
            Constraints: Constraint list
            Objective: OptimizationGoal option
        }

    // --- Solution values ---

    /// The variable assignment of a solution. Values are read by variable, e.g. `values[x]`, and any
    /// expression over solved variables can be evaluated the same way, e.g. `values[x + 2L * y]`.
    /// Indexing by name is also supported.
    type SolutionValues(assignment: Map<string, int64>) =

        /// The raw name-to-value map.
        member _.AsMap: Map<string, int64> = assignment

        member _.ContainsKey(name: string) = assignment.ContainsKey name

        member _.Item
            with get (name: string): int64 =
                match assignment.TryFind name with
                | Some v -> v
                | None -> invalidArg "name" $"Variable '{name}' is not part of the solved model"

        member this.Item
            with get (v: Var): int64 = this[v.Name]

        member this.Item
            with get (e: Expr): int64 =
                match e with
                | Const n -> n
                | Ref v -> this[v.Name]
                | Not v -> 1L - this[v.Name]
                | Add(a, b) -> this[a] + this[b]
                | Scale(k, a) -> k * this[a]

        /// The values of a variable array, element by element.
        member this.Item
            with get (es: Expr array): int64 array = es |> Array.map (fun e -> this[e])

        /// The values of a variable matrix, cell by cell.
        member this.Item
            with get (es: Expr[,]): int64[,] = es |> Array2D.map (fun e -> this[e])

    let emptyModel = { Constraints = []; Objective = None }

    /// Functions for deriving new models from existing ones. Models are immutable, so a base model can
    /// be shared by any number of scenarios.
    module Model =

        /// Adds one constraint; it counts as the newest.
        let add (c: Constraint) (m: Model) : Model =
            { m with
                Constraints = c :: m.Constraints
            }

        /// Adds many constraints in order.
        let addAll (cs: Constraint seq) (m: Model) : Model =
            { m with
                Constraints = Seq.fold (fun acc c -> c :: acc) m.Constraints cs
            }

        /// The constraints of both models. The second model's constraints count as newer, and its
        /// objective replaces the first's when it has one.
        let merge (first: Model) (second: Model) : Model =
            {
                Constraints = second.Constraints @ first.Constraints
                Objective = Option.orElse first.Objective second.Objective
            }

    // --- Model builder ---
    // Variables are plain values declared outside the block. Operations are query-style: inside a
    // `for` loop they see the loop variables, and each runs once per loop item.

    /// Builder state: the loop items currently in scope plus the model built so far.
    type ModelStage<'a> = { Items: 'a list; Model: Model }

    type ModelBuilder() =

        member _.Yield(x: 'a) : ModelStage<'a> = { Items = [ x ]; Model = emptyModel }

        member _.Zero() : ModelStage<unit> = { Items = [ () ]; Model = emptyModel }

        /// Runs the body for each item; operations in the body see the loop variables.
        member _.For(items: seq<'a>, body: 'a -> ModelStage<'b>) : ModelStage<'b> =
            let parts = items |> Seq.map body |> Seq.toList

            {
                Items = parts |> List.collect (fun p -> p.Items)
                Model = parts |> List.fold (fun acc p -> Model.merge acc p.Model) emptyModel
            }

        /// Continues from an earlier stage (used by `let` after an operation inside a loop).
        member b.For(stage: ModelStage<'a>, body: 'a -> ModelStage<'b>) : ModelStage<'b> =
            let next = b.For(stage.Items, body)

            { next with
                Model = Model.merge stage.Model next.Model
            }

        member _.Run(stage: ModelStage<'a>) : Model = stage.Model

        [<CustomOperation("add", MaintainsVariableSpace = true)>]
        member _.Add(s: ModelStage<'a>, [<ProjectionParameter>] c: 'a -> Constraint) : ModelStage<'a> =
            { s with
                Model = s.Items |> List.fold (fun m x -> Model.add (c x) m) s.Model
            }

        /// Adds many constraints at once, e.g. from a list comprehension.
        [<CustomOperation("addAll", MaintainsVariableSpace = true)>]
        member _.AddAll(s: ModelStage<'a>, [<ProjectionParameter>] cs: 'a -> Constraint seq) : ModelStage<'a> =
            { s with
                Model = s.Items |> List.fold (fun m x -> Model.addAll (cs x) m) s.Model
            }

        /// Builds on an existing model: its constraints (and objective) come first, and anything
        /// written after it in the block extends or overrides it.
        [<CustomOperation("extend", MaintainsVariableSpace = true)>]
        member _.Extend(s: ModelStage<'a>, [<ProjectionParameter>] other: 'a -> Model) : ModelStage<'a> =
            { s with
                Model = s.Items |> List.fold (fun m x -> Model.merge m (other x)) s.Model
            }

        [<CustomOperation("maximize", MaintainsVariableSpace = true)>]
        member _.Maximize(s: ModelStage<'a>, [<ProjectionParameter>] e: 'a -> Expr) : ModelStage<'a> =
            match List.tryLast s.Items with
            | Some x ->
                { s with
                    Model =
                        { s.Model with
                            Objective = Some(Maximize(e x))
                        }
                }
            | None -> s

        [<CustomOperation("minimize", MaintainsVariableSpace = true)>]
        member _.Minimize(s: ModelStage<'a>, [<ProjectionParameter>] e: 'a -> Expr) : ModelStage<'a> =
            match List.tryLast s.Items with
            | Some x ->
                { s with
                    Model =
                        { s.Model with
                            Objective = Some(Minimize(e x))
                        }
                }
            | None -> s

    let cpModel = ModelBuilder()

    // --- Comparison operators ---
    // F#'s <=, >=, = are built-in generic comparison operators returning bool, so constraints use
    // their own operators. They share the precedence of the comparison operators.
    module Operators =

        let (.<) (a: Expr) (b: Expr) = Linear(Lt, a, b)
        let (.>) (a: Expr) (b: Expr) = Linear(Gt, a, b)
        let (.<=) (a: Expr) (b: Expr) = Linear(Le, a, b)
        let (.>=) (a: Expr) (b: Expr) = Linear(Ge, a, b)
        let (.==) (a: Expr) (b: Expr) = Linear(Eq, a, b)
        let (.!=) (a: Expr) (b: Expr) = Linear(Ne, a, b)

    // --- Variable and interval declarations ---
    module CpSolverOps =

        // Integer variables
        let var (name: string) (domain: IntDomain) : Expr = Ref { Name = name; Domain = domain }

        let inline intVar (name: string) (dom: ^D) : Expr =
            let domain = ((^D or IntDomain): (static member op_Implicit: ^D -> IntDomain) dom)
            var name domain

        let varArray (name: string) (len: int) (domain: IntDomain) : Expr[] =
            Array.init len (fun i -> var $"{name}[{i}]" domain)

        let inline intVarArray (name: string) (len: int) (dom: ^D) : Expr[] =
            let domain = ((^D or IntDomain): (static member op_Implicit: ^D -> IntDomain) dom)
            varArray name len domain

        let varMatrix (name: string) (rows: int) (cols: int) (domain: IntDomain) : Expr[,] =
            Array2D.init rows cols (fun r c -> var $"{name}[{r},{c}]" domain)

        let inline intVarMatrix (name: string) (rows: int) (cols: int) (dom: ^D) : Expr[,] =
            let domain = ((^D or IntDomain): (static member op_Implicit: ^D -> IntDomain) dom)
            varMatrix name rows cols domain

        // Boolean variables

        let boolVar (name: string) : Expr = var name (Range(0L, 1L))

        let boolVarArray (name: string) (len: int) : Expr[] =
            Array.init len (fun i -> boolVar $"{name}[{i}]")

        let boolVarMatrix (name: string) (rows: int) (cols: int) : Expr[,] =
            Array2D.init rows cols (fun r c -> boolVar $"{name}[{r},{c}]")

        /// The negation of a boolean variable. Fails when the expression is not a bare boolean variable.
        let not' (e: Expr) : Expr =
            match e with
            | Ref v when v.IsBool -> Not v
            | Not v -> Ref v
            | _ -> invalidArg "e" "not' applies only to boolean variables"

        // Interval variables

        /// An interval from `start` to `end'`; its size is end' - start.
        let intervalVar (name: string) (start: Expr) (end': Expr) : Interval =
            {
                Name = name
                Start = start
                End = end'
                Presence = None
            }

        /// An interval with a fixed size, so end = start + size.
        let fixedSizeIntervalVar (name: string) (start: Expr) (size: int64) : Interval =
            intervalVar name start (start + size)

        /// An interval that only participates in constraints while `presence` is true.
        let optionalIntervalVar (name: string) (start: Expr) (end': Expr) (presence: Expr) : Interval =
            match presence with
            | Ref v when v.IsBool ->
                {
                    Name = name
                    Start = start
                    End = end'
                    Presence = Some v
                }
            | _ -> invalidArg "presence" "presence must be a boolean variable"

        /// Enforces `c` only when every literal in `literals` is true.
        let onlyEnforceIf (literals: Expr list) (c: Constraint) : Constraint = OnlyEnforceIf(literals, c)

        /// Constraints
        let allDifferent (e: Expr seq) = AllDifferent(List.ofSeq e)

    // --- Engine Runner ---
    module SolverEngine =
        open System.Collections.Generic
        open Google.OrTools.Sat
        open Google.OrTools.Util

        type Solution =
            | Optimal of SolutionValues
            | Feasible of SolutionValues
            | Infeasible
            | Unknown

        /// Counters reported by the native solver.
        type SolverStats =
            {
                /// Wall-clock time spent searching.
                WallTime: System.TimeSpan
                /// Number of search branches.
                Branches: int64
                /// Number of conflicts.
                Conflicts: int64
                /// Objective value of the solution found; None without an objective or a solution.
                ObjectiveValue: float option
                /// Best proven bound on the objective; None without an objective or a solution.
                BestObjectiveBound: float option
            }

        let private toNativeDomain (d: IntDomain) : Domain =
            match d with
            | Range(lo, hi) -> new Domain(lo, hi)
            | Values vs -> Domain.FromValues(Array.ofList vs)

        /// Collects the variables and intervals the model mentions, in first-use order.
        let private discover (model: Model) =
            let vars = Dictionary<string, Var>()
            let varOrder = ResizeArray<Var>()
            let intervals = Dictionary<string, Interval>()
            let intervalOrder = ResizeArray<Interval>()

            let declare (v: Var) =
                match vars.TryGetValue v.Name with
                | true, existing when existing <> v ->
                    invalidOp $"Variable '{v.Name}' is declared with two different domains"
                | true, _ -> ()
                | _ ->
                    vars[v.Name] <- v
                    varOrder.Add v

            let rec expr (e: Expr) =
                match e with
                | Const _ -> ()
                | Ref v
                | Not v -> declare v
                | Add(a, b) ->
                    expr a
                    expr b
                | Scale(_, a) -> expr a

            let interval (i: Interval) =
                match intervals.TryGetValue i.Name with
                | true, existing when not (obj.ReferenceEquals(existing, i)) ->
                    invalidOp $"Interval '{i.Name}' is declared more than once; reuse one Interval value"
                | true, _ -> ()
                | _ ->
                    intervals[i.Name] <- i
                    intervalOrder.Add i
                    expr i.Start
                    expr i.End
                    Option.iter declare i.Presence

            let rec constr (c: ModelConstraint) =
                match c with
                | Linear(_, a, b) ->
                    expr a
                    expr b
                | AllDifferent es
                | AtLeastOne es
                | AtMostOne es
                | ExactlyOne es
                | AllOf es -> List.iter expr es
                | NoOverlap is -> List.iter interval is
                | OnlyEnforceIf(ls, inner) ->
                    List.iter expr ls
                    constr inner

            // Constraints are stored newest-first; walk them in the order they were written.
            let constraints = List.rev model.Constraints
            List.iter constr constraints

            match model.Objective with
            | Some(Maximize e)
            | Some(Minimize e) -> expr e
            | None -> ()

            constraints, List.ofSeq varOrder, List.ofSeq intervalOrder

        /// Translates the model into a native CpModel and returns the variable lookup used.
        let private build (model: Model) =
            let constraints, declaredVars, declaredIntervals = discover model

            let native = CpModel()
            let vars = Dictionary<string, IntVar>()

            for v in declaredVars do
                // Boolean-domain variables become native BoolVars so they can be used as literals.
                vars[v.Name] <-
                    if v.IsBool then
                        native.NewBoolVar v.Name :> IntVar
                    else
                        native.NewIntVarFromDomain(toNativeDomain v.Domain, v.Name)

            let varExpr (v: Var) : LinearExpr = vars[v.Name] :> LinearExpr

            let boolVar (v: Var) : BoolVar =
                if v.IsBool then
                    vars[v.Name] :?> BoolVar
                else
                    invalidArg "v" $"Variable '{v.Name}' does not have a {{0, 1}} domain"

            // deeply flatten addition expressions to a list of addends
            let rec addends (e: Expr) : Expr seq =
                match e with
                | Add(a, b) -> Seq.concat (Seq.map addends [ a; b ])
                | _ -> [ e ]

            let rec lin (e: Expr) : LinearExpr =
                match e with
                | Const n -> LinearExpr.Constant n
                | Ref v -> varExpr v
                | Not v -> LinearExpr.Affine(boolVar v, -1L, 1L)
                | Add _ -> LinearExpr.Sum(Seq.map lin (addends e))
                | Scale(k, a) -> LinearExpr.Term(lin a, k)

            let literal (e: Expr) : ILiteral =
                match e with
                | Ref v -> boolVar v :> ILiteral
                | Not v -> (boolVar v).Not()
                | _ -> invalidArg "e" "A literal must be a boolean variable or its negation"

            // Flattens an expression into per-variable coefficients and returns its constant term.
            let rec accumulate (k: int64) (e: Expr) (coeffs: Dictionary<string, int64>) : int64 =
                let bump (v: Var) (by: int64) =
                    coeffs[v.Name] <-
                        (match coeffs.TryGetValue v.Name with
                         | true, c -> c
                         | _ -> 0L)
                        + by

                match e with
                | Const n -> k * n
                | Ref v ->
                    bump v k
                    0L
                | Not v ->
                    bump v (-k)
                    k
                | Add(a, b) -> accumulate k a coeffs + accumulate k b coeffs
                | Scale(c, a) -> accumulate (k * c) a coeffs

            let varBounds (name: string) =
                match declaredVars |> List.find (fun v -> v.Name = name) with
                | { Domain = Range(lo, hi) } -> lo, hi
                | { Domain = Values vs } -> List.min vs, List.max vs

            // Native intervals take (start, size, end) and CP-SAT only accepts a size with at most one
            // variable. The size is end - start; when that involves two or more variables an auxiliary
            // size variable is introduced and tied to the ends by start + size = end.
            let intervals = Dictionary<string, Google.OrTools.Sat.IntervalVar>()

            for i in declaredIntervals do
                let start, finish = lin i.Start, lin i.End
                let coeffs = Dictionary<string, int64>()
                let offset = accumulate 1L (Add(i.End, Scale(-1L, i.Start))) coeffs
                let active = coeffs |> Seq.filter (fun kv -> kv.Value <> 0L) |> List.ofSeq

                let size: LinearExpr =
                    match active with
                    | [] -> LinearExpr.Constant offset
                    | [ kv ] -> LinearExpr.Affine(vars[kv.Key], kv.Value, offset)
                    | _ ->
                        let lo, hi =
                            active
                            |> List.fold
                                (fun (lo, hi) kv ->
                                    let vlo, vhi = varBounds kv.Key

                                    lo + min (kv.Value * vlo) (kv.Value * vhi),
                                    hi + max (kv.Value * vlo) (kv.Value * vhi))
                                (offset, offset)

                        let aux = native.NewIntVar(max 0L lo, max 0L hi, i.Name + "_size")

                        let tie =
                            native.Add(LinearExpr.op_Equality (LinearExpr.Sum [| start; aux :> LinearExpr |], finish))

                        i.Presence |> Option.iter (fun p -> tie.OnlyEnforceIf(boolVar p) |> ignore)
                        aux :> LinearExpr

                intervals[i.Name] <-
                    match i.Presence with
                    | None -> native.NewIntervalVar(start, size, finish, i.Name)
                    | Some p -> native.NewOptionalIntervalVar(start, size, finish, boolVar p, i.Name)

            let rec addConstraint (c: ModelConstraint) : Constraint =
                match c with
                | Linear(cmp, a, b) ->
                    let a, b = lin a, lin b

                    let bounded =
                        match cmp with
                        | Lt -> LinearExpr.op_LessThan (a, b)
                        | Gt -> LinearExpr.op_GreaterThan (a, b)
                        | Le -> LinearExpr.op_LessThanOrEqual (a, b)
                        | Ge -> LinearExpr.op_GreaterThanOrEqual (a, b)
                        | Eq -> LinearExpr.op_Equality (a, b)
                        | Ne -> LinearExpr.op_Inequality (a, b)

                    native.Add bounded
                | AllDifferent es -> native.AddAllDifferent(es |> List.map lin)
                | AtLeastOne ls -> native.AddBoolOr(ls |> List.map literal)
                | AtMostOne ls -> native.AddAtMostOne(ls |> List.map literal)
                | ExactlyOne ls -> native.AddExactlyOne(ls |> List.map literal)
                | AllOf ls -> native.AddBoolAnd(ls |> List.map literal)
                | NoOverlap is -> native.AddNoOverlap(is |> List.map (fun i -> intervals[i.Name]))
                | OnlyEnforceIf(ls, inner) ->
                    let c = addConstraint inner

                    for l in ls do
                        c.OnlyEnforceIf(literal l) |> ignore

                    c

            for c in constraints do
                addConstraint c |> ignore

            match model.Objective with
            | Some(Maximize e) -> native.Maximize(lin e)
            | Some(Minimize e) -> native.Minimize(lin e)
            | None -> ()

            native, vars

        let private run (model: Model) : Solution * SolverStats =
            let native, vars = build model
            let solver = new CpSolver()
            let status = solver.Solve native

            let results () =
                vars
                |> Seq.map (fun kv -> kv.Key, solver.Value kv.Value)
                |> Map.ofSeq
                |> SolutionValues

            let solution =
                match status with
                | CpSolverStatus.Optimal -> Optimal(results ())
                | CpSolverStatus.Feasible -> Feasible(results ())
                | CpSolverStatus.Infeasible -> Infeasible
                | _ -> Unknown

            let hasObjective =
                model.Objective.IsSome
                && (match solution with
                    | Optimal _
                    | Feasible _ -> true
                    | _ -> false)

            let stats =
                {
                    WallTime = System.TimeSpan.FromSeconds(solver.WallTime())
                    Branches = solver.NumBranches()
                    Conflicts = solver.NumConflicts()
                    ObjectiveValue = if hasObjective then Some solver.ObjectiveValue else None
                    BestObjectiveBound =
                        if hasObjective then
                            Some solver.BestObjectiveBound
                        else
                            None
                }

            solution, stats

        let solve (model: Model) : Solution = run model |> fst

        /// Like solve, and also returns the solver's statistics.
        let solveWithStats (model: Model) : Solution * SolverStats = run model

        /// Hands each solution to a bounded queue, blocking the solver until the consumer asks for more.
        type private SolutionCollector
            (
                vars: Dictionary<string, IntVar>,
                queue: System.Collections.Concurrent.BlockingCollection<SolutionValues * SolverStats>,
                token: System.Threading.CancellationToken
            ) =
            inherit CpSolverSolutionCallback()

            override this.OnSolutionCallback() =
                let values =
                    vars
                    |> Seq.map (fun kv -> kv.Key, this.Value kv.Value)
                    |> Map.ofSeq
                    |> SolutionValues

                // Cumulative counters at the moment this solution was found. The objective is dropped.
                let stats =
                    {
                        WallTime = System.TimeSpan.FromSeconds(this.WallTime())
                        Branches = this.NumBranches()
                        Conflicts = this.NumConflicts()
                        ObjectiveValue = None
                        BestObjectiveBound = None
                    }

                try
                    queue.Add((values, stats), token)
                with :? System.OperationCanceledException ->
                    this.StopSearch()

        let private enumerate (model: Model) : seq<SolutionValues * SolverStats> =
            seq {
                let native, vars = build { model with Objective = None }

                use queue =
                    new System.Collections.Concurrent.BlockingCollection<SolutionValues * SolverStats>(1)

                use cts = new System.Threading.CancellationTokenSource()
                use callback = new SolutionCollector(vars, queue, cts.Token)
                let solver = new CpSolver()
                solver.StringParameters <- "enumerate_all_solutions:true num_workers:1"

                let worker =
                    System.Threading.Tasks.Task.Run(fun () ->
                        try
                            solver.Solve(native, callback) |> ignore
                        finally
                            queue.CompleteAdding())

                try
                    yield! queue.GetConsumingEnumerable()
                finally
                    cts.Cancel()

                    try
                        worker.Wait()
                    with :? System.AggregateException as e ->
                        System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(e.InnerException).Throw()
            }

        /// Lazily enumerates every solution of the model; any objective is ignored.
        /// Each enumeration starts a fresh search, and the solver pauses between pulls, so an
        /// enumerator resumes where it left off. Abandoning or disposing it early stops the solver.
        let solveAll (model: Model) : seq<SolutionValues> = enumerate model |> Seq.map fst

        /// Like solveAll, and pairs each solution with the solver's statistics. The counters are
        /// cumulative since the search started, not per solution. The objective is ignored, so
        /// its fields are always None.
        let solveAllWithStats (model: Model) : seq<SolutionValues * SolverStats> = enumerate model
