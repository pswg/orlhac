#r "nuget: Google.OrTools"
#r "nuget: Spectre.Console"
#r "bin/Debug/net10.0/examples.dll"
#r "bin/Debug/net10.0/orlhac.dll"

open System
open Orlhac.CpSat
open Orlhac.CpSat.SolverEngine
open Spectre.Console
open Spectre.Console.Rendering
open Examples

// Track who placed the number so we can color-code and protect initial clues
type CellState =
    | Empty
    | User of int
    | Solved of int

type GameState =
    {
        Grid: CellState[,]
        CursorRow: int
        CursorCol: int
        IsFeasible: bool
        IsUnique: bool
        Solutions: SolutionValues seq
    }

// Placeholder solver function to be replaced with your algorithm later
let solvePuzzle (cells: CellState[,]) : CellState[,] =
    let puzzle =
        Array2D.map
            (fun v ->
                match v with
                | User n -> Some(int64 n)
                | _ -> None)
            cells

    let solution = solve (Sudoku.forPuzzle puzzle)

    match solution with
    | Feasible values
    | Optimal values ->
        let merge i j c =
            match cells[i, j] with
            | User v -> User v
            | _ -> Solved(int c)

        Array2D.mapi merge values[Sudoku.cells]
    | _ -> cells

// Renders the 9x9 grid as a Spectre.Console Table with 3x3 subgrid borders
let renderBoard (state: GameState) =
    let outerTable = Table()
    outerTable.Border <- TableBorder.Heavy
    outerTable.ShowRowSeparators <- true
    outerTable.HideHeaders() |> ignore

    // 3 major columns for the 3x3 boxes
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

                    // Format text & color based on cell origin
                    let text, fgColor =
                        match state.Grid.[r, c] with
                        | Empty -> "·", "grey"
                        | User n -> string n, "bold white"
                        | Solved n -> string n, "green"

                    // Highlight the active cursor cell
                    let markupStr =
                        if isCursor then
                            $"[black on yellow] {text} [/]"
                        else
                            $"[{fgColor}] {text} [/]"

                    rowCells.Add(Markup(markupStr))

                subGrid.AddRow(rowCells.ToArray()) |> ignore

            boxRowRenderables.Add(subGrid)

        outerTable.AddRow(boxRowRenderables.ToArray()) |> ignore

    // Wrap board and controls into a layout grid
    let layout = Grid()
    layout.AddColumn() |> ignore
    layout.AddRow(Markup("[bold yellow]Sudoku[/]")) |> ignore
    layout.AddRow(outerTable) |> ignore

    layout.AddRow(
        Markup(
            "[grey]Arrows:[/] Move  [grey]1-9:[/] Fill  [grey]Space/Del/Bksp:[/] Clear  [grey]S:[/] Solve  [grey]Q:[/] Exit"
        )
    )
    |> ignore

    layout


Console.CursorVisible <- false

let mutable state =
    {
        Grid = Array2D.create 9 9 Empty
        CursorRow = 0
        CursorCol = 0
        IsFeasible = true
        IsUnique = false
        Solutions = []
    }

let resetSolutions () =
    let puzzle =
        Array2D.map
            (fun v ->
                match v with
                | User n -> Some(int64 n)
                | _ -> None)
            state.Grid

    let solutions = solveAll (Sudoku.forPuzzle puzzle) |> Seq.cache

    let isFeasible, isUnique =
        match Seq.truncate 2 solutions |> Seq.toList with
        | [ _; _ ] -> true, false
        | [ _ ] -> true, true
        | _ -> false, false

    state <-
        { state with
            Grid =
                Array2D.map
                    (fun v ->
                        match v with
                        | Solved _ -> Empty
                        | _ -> v)
                    state.Grid
            IsFeasible = isFeasible
            IsUnique = isUnique
            Solutions = solutions
        }

let updateCell (newVal: CellState) =
    let copy = Array2D.copy state.Grid
    copy[state.CursorRow, state.CursorCol] <- newVal
    state <- { state with Grid = copy }

AnsiConsole.Clear()

AnsiConsole
    .Live(renderBoard state)
    .Start(fun ctx ->
        let mutable running = true

        while running do
            let keyInfo = Console.ReadKey(true)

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
            | ConsoleKey.Delete
            | ConsoleKey.Spacebar ->
                resetSolutions ()
                updateCell Empty
            | ConsoleKey.Backspace ->
                resetSolutions ()
                updateCell Empty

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
            | ConsoleKey.S ->
                state <-
                    { state with
                        Grid = solvePuzzle state.Grid
                    }
            | ConsoleKey.C -> resetSolutions ()
            | ConsoleKey.Q -> running <- false
            | _ ->
                resetSolutions ()
                // Handle top-row (1-9) and numpad (1-9) keys
                if keyInfo.KeyChar >= '1' && keyInfo.KeyChar <= '9' then
                    let num = int keyInfo.KeyChar - int '0'
                    updateCell (User num)

            ctx.UpdateTarget(renderBoard state))

Console.CursorVisible <- true
0
