#r "nuget: Google.OrTools"
#r "nuget: Spectre.Console"
#r "nuget: YamlDotNet, 16.3.0"
#r "bin/Debug/net10.0/examples.dll"
#r "bin/Debug/net10.0/orlhac.dll"

open System
open System.IO
open Orlhac.CpSat
open Orlhac.CpSat.SolverEngine
open Spectre.Console
open Spectre.Console.Rendering
open YamlDotNet.Serialization
open YamlDotNet.Serialization.NamingConventions
open Examples

// --- Pre-made puzzles (data/puzzles.yaml) ---

[<CLIMutable>]
type PuzzleEntry = { Name: string; Grid: string }

[<CLIMutable>]
type PuzzleFile = { Puzzles: ResizeArray<PuzzleEntry> }

/// Parses 9 lines of 9 characters. Digits 1-9 are givens, anything else is empty.
let parseGrid (name: string) (text: string) : int option[,] =
    let lines =
        text.Split('\n', StringSplitOptions.RemoveEmptyEntries ||| StringSplitOptions.TrimEntries)

    if lines.Length <> 9 || lines |> Array.exists (fun l -> l.Length <> 9) then
        failwith $"Puzzle '{name}' must have 9 lines of 9 characters"

    Array2D.init 9 9 (fun r c ->
        match lines[r][c] with
        | ch when ch >= '1' && ch <= '9' -> Some(int ch - int '0')
        | _ -> None)

let loadPuzzles () : (string * int option[,]) list =
    let path = Path.Combine(__SOURCE_DIRECTORY__, "data", "sudoku.yaml")

    let deserializer =
        DeserializerBuilder().WithNamingConvention(CamelCaseNamingConvention.Instance).Build()

    let file = deserializer.Deserialize<PuzzleFile>(File.ReadAllText path)
    [ for p in file.Puzzles -> p.Name, parseGrid p.Name p.Grid ]

// --- Solution enumeration ---

/// Pulls solutions from a lazy sequence on demand and remembers them, so a solution can be
/// revisited by index. Dispose it to stop the solver.
type SolutionStream(source: (SolutionValues * SolverStats) seq) =
    let enumerator = source.GetEnumerator()
    let cache = ResizeArray<SolutionValues * SolverStats>()
    let mutable finished = false

    /// The i-th solution with the solver counters at the moment it was found.
    member _.TryGet(i: int) : (SolutionValues * SolverStats) option =
        while not finished && cache.Count <= i do
            if enumerator.MoveNext() then
                cache.Add enumerator.Current
            else
                finished <- true

        if i < cache.Count then Some cache[i] else None

    interface IDisposable with
        member _.Dispose() = enumerator.Dispose()

type Status =
    | Unique
    | Multiple
    | NoSolution

type Mode =
    | Playing
    | Picking of selected: int

type GameState =
    {
        /// Name when loaded from a preset
        PuzzleName: string option
        Modified: bool
        /// User-entered cells only.
        Grid: int option[,]
        CursorRow: int
        CursorCol: int
        Mode: Mode
        Status: Status
        Stream: SolutionStream
        /// Index of the solution on display, if any.
        Shown: int option
    }

let newStream (grid: int option[,]) =
    let puzzle = grid |> Array2D.map (Option.map int64)
    new SolutionStream(solveAllWithStats (Sudoku.forPuzzle puzzle))

/// Replaces the grid, restarts solution enumeration and recomputes the status.
let withGrid (grid: int option[,]) (state: GameState) : GameState =
    (state.Stream :> IDisposable).Dispose()
    let stream = newStream grid

    let status =
        match stream.TryGet 0, stream.TryGet 1 with
        | None, _ -> NoSolution
        | Some _, None -> Unique
        | Some _, Some _ -> Multiple

    { state with
        Grid = grid
        Status = status
        Stream = stream
        Shown = None
    }

// --- Rendering ---

let renderBoard (state: GameState) (puzzles: (string * int option[,]) list) =
    let solved =
        state.Shown
        |> Option.bind state.Stream.TryGet
        |> Option.map (fun (values, _) -> values[Sudoku.cells])

    let outerTable = Table()
    outerTable.Border <- TableBorder.Heavy
    outerTable.ShowRowSeparators <- true
    outerTable.HideHeaders() |> ignore

    for _ in 0..2 do
        outerTable.AddColumn(TableColumn("").Padding(0, 0)) |> ignore

    for boxRow in 0..2 do
        let boxRowRenderables = ResizeArray<IRenderable>()

        for boxCol in 0..2 do
            let subGrid = Grid()
            subGrid.AddColumns(3) |> ignore

            for subR in 0..2 do
                let r = boxRow * 3 + subR
                let rowCells = ResizeArray<IRenderable>()

                for subC in 0..2 do
                    let c = boxCol * 3 + subC
                    let isCursor = (r = state.CursorRow && c = state.CursorCol)

                    let text, fgColor =
                        match state.Grid[r, c], solved with
                        | Some n, _ -> string n, "bold white"
                        | None, Some s -> string s[r, c], "green"
                        | None, None -> "·", "grey"

                    let markupStr =
                        if isCursor then
                            $"[black on yellow] {text} [/]"
                        else
                            $"[{fgColor}] {text} [/]"

                    rowCells.Add(Markup(markupStr))

                subGrid.AddRow(rowCells.ToArray()) |> ignore

            boxRowRenderables.Add(subGrid)

        outerTable.AddRow(boxRowRenderables.ToArray()) |> ignore

    let statusLabel =
        match state.Status with
        | Unique -> "[black on green] unique solution [/]"
        | Multiple -> "[black on yellow] multiple solutions [/]"
        | NoSolution -> "[white on red] no solutions [/]"

    let shownLabel =
        match state.Shown with
        | Some i -> $"[grey]showing solution {i + 1}[/]"
        | None -> ""

    // Counters are cumulative: they describe the search up to the displayed solution
    // (the first one when none is shown).
    let statsRows =
        let index = defaultArg state.Shown 0

        match state.Shown, state.Stream.TryGet index with
        | Some _, Some(_, s) ->
            [
                $"[bold]Solver statistics[/] [grey](cumulative)[/]"
                $"[grey]Wall time:[/] {s.WallTime.TotalMilliseconds:F1} ms"
                $"[grey]Branches:[/]  {s.Branches}"
                $"[grey]Conflicts:[/] {s.Conflicts}"
            ]
        | Some _, _ -> [ "[bold]Solver statistics[/]"; "[grey]n/a[/]" ]
        | _ -> [ "" ]

    let sidePanel = Grid()
    sidePanel.AddColumn() |> ignore
    sidePanel.AddRow(Markup(statusLabel)) |> ignore
    sidePanel.AddRow(Markup(shownLabel)) |> ignore
    sidePanel.AddRow(Markup("")) |> ignore

    for row in statsRows do
        sidePanel.AddRow(Markup(row)) |> ignore

    let layout = Grid()
    layout.AddColumn() |> ignore

    let title =
        "[bold yellow]Sudoku[/]"
        + match state.PuzzleName, state.Modified with
          | Some name, false -> $" - [white]{name}[/]"
          | Some name, _ -> $" - [bold white]{name} *[/]"
          | None, _ -> ""

    layout.AddRow(Markup(title)) |> ignore

    match state.Mode with
    | Playing ->
        // Board on the left, labels and statistics in a column on the right.
        let main = Grid()
        main.AddColumn() |> ignore
        main.AddColumn(GridColumn().PadLeft(3)) |> ignore
        main.AddRow(outerTable, sidePanel) |> ignore
        layout.AddRow(main) |> ignore

        layout.AddRow(
            Markup(
                "[grey]Arrows:[/] Move  [grey]1-9:[/] Fill  [grey]Space/Del/Bksp:[/] Clear Hint  "
                + "[grey]S:[/] Solve  [grey]C:[/] Clear  [grey]O:[/] Open  [grey]Q:[/] Exit"
            )
        )
        |> ignore
    | Picking selected ->
        let list = Grid()
        list.AddColumn() |> ignore

        puzzles
        |> List.iteri (fun i (name, _) ->
            let text = Markup.Escape name

            if i = selected then
                list.AddRow(Markup($"[black on yellow] > {text} [/]")) |> ignore
            else
                list.AddRow(Markup($"[white]   {text} [/]")) |> ignore)

        layout.AddRow(Panel(list).Header("Open puzzle")) |> ignore

        layout.AddRow(
            Markup(
                "[grey]Up/Down:[/] Select  [grey]Space/Enter:[/] Load  [grey]Esc:[/] Cancel  "
                + "[grey]Q:[/] Exit"
            )
        )
        |> ignore

    layout

// --- Main loop ---

let puzzles = loadPuzzles ()

let mutable state =
    withGrid
        (Array2D.create 9 9 None)
        {
            PuzzleName = None
            Modified = false
            Grid = Array2D.create 9 9 None
            CursorRow = 0
            CursorCol = 0
            Mode = Playing
            Status = Multiple
            Stream = newStream (Array2D.create 9 9 None)
            Shown = None
        }

/// Sets the cell under the cursor, then re-evaluates the puzzle.
let edit (value: int option) =
    let copy = Array2D.copy state.Grid
    copy[state.CursorRow, state.CursorCol] <- value
    state <- withGrid copy { state with Modified = true }

let nextSolution () =
    match state.Status, state.Shown with
    | NoSolution, _ -> ()
    | _, None -> state <- { state with Shown = Some 0 }
    | _, Some i ->
        // Wrap to the first solution after the last one.
        let next =
            match state.Stream.TryGet(i + 1) with
            | Some _ -> i + 1
            | None -> 0

        state <- { state with Shown = Some next }

Console.CursorVisible <- false
AnsiConsole.Clear()

AnsiConsole
    .Live(renderBoard state puzzles)
    .Start(fun ctx ->
        let mutable running = true

        while running do
            let keyInfo = Console.ReadKey(true)

            match state.Mode with
            | Picking selected ->
                let count = puzzles.Length

                match keyInfo.Key with
                | ConsoleKey.UpArrow ->
                    state <-
                        { state with
                            Mode = Picking((selected + count - 1) % count)
                        }
                | ConsoleKey.DownArrow ->
                    state <-
                        { state with
                            Mode = Picking((selected + 1) % count)
                        }
                | ConsoleKey.Spacebar
                | ConsoleKey.Enter ->
                    let name, grid = puzzles[selected]

                    state <-
                        { state with
                            PuzzleName = Some name
                            Modified = false
                            Mode = Playing
                            CursorRow = 0
                            CursorCol = 0
                        }
                        |> withGrid grid
                | ConsoleKey.Escape -> state <- { state with Mode = Playing }
                | ConsoleKey.Q -> running <- false
                | _ -> ()
            | Playing ->
                match keyInfo.Key with
                | ConsoleKey.UpArrow ->
                    state <-
                        { state with
                            CursorRow = (state.CursorRow + 8) % 9
                        }
                | ConsoleKey.DownArrow ->
                    state <-
                        { state with
                            CursorRow = (state.CursorRow + 1) % 9
                        }
                | ConsoleKey.LeftArrow ->
                    state <-
                        { state with
                            CursorCol = (state.CursorCol + 8) % 9
                        }
                | ConsoleKey.RightArrow ->
                    state <-
                        { state with
                            CursorCol = (state.CursorCol + 1) % 9
                        }
                | ConsoleKey.OemPeriod
                | ConsoleKey.Delete
                | ConsoleKey.Spacebar -> edit None
                | ConsoleKey.Backspace ->
                    edit None

                    let newRow, newCol =
                        match state.CursorRow, state.CursorCol with
                        | 0, 0 -> 0, 0
                        | 0, c -> 0, c - 1
                        | r, 0 -> r - 1, 8
                        | r, c -> r, c - 1

                    state <-
                        { state with
                            CursorRow = newRow
                            CursorCol = newCol
                        }
                | ConsoleKey.S -> nextSolution ()
                | ConsoleKey.C -> state <- { state with Shown = None }
                | ConsoleKey.O -> state <- { state with Mode = Picking 0 }
                | ConsoleKey.Q -> running <- false
                | _ ->
                    // Handle top-row (1-9) and numpad (1-9) keys
                    if keyInfo.KeyChar >= '1' && keyInfo.KeyChar <= '9' then
                        edit (Some(int keyInfo.KeyChar - int '0'))

            ctx.UpdateTarget(renderBoard state puzzles))

(state.Stream :> IDisposable).Dispose()
Console.CursorVisible <- true
0
