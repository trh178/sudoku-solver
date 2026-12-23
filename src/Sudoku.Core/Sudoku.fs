namespace Sudoku.Core

type RegionKind =
    | Row
    | Column
    | Box

type InputError =
    | InvalidLength of actual: int
    | InvalidCharacter of position: int * character: char
    | DuplicateGiven of region: RegionKind * index: int * digit: int

type SolveError =
    | InvalidInput of InputError
    | NoSolution
    | WorkLimitExceeded

type HintError =
    | HintSolveError of SolveError
    | PuzzleAlreadySolved
    | NoHintAvailable

type internal Cell =
    | Undecided of int list
    | Decided of int

type internal Region = Cell list
type internal Board = Cell list

type internal Contradiction =
    | EmptyCandidates
    | DuplicateDecidedDigit of int
    | MissingDigit of int
    | InsufficientCandidates

module internal ResultList =
    let rec traverse f = function
        | [] -> Ok []
        | head :: tail ->
            f head
            |> Result.bind (fun value ->
                traverse f tail |> Result.map (fun rest -> value :: rest))

module internal Board =
    let digits = [1 .. 9]

    let decided = function
        | Decided _ -> true
        | Undecided _ -> false

    let fromCell = function
        | Decided digit -> [digit]
        | Undecided candidates -> candidates

    let toCell = function
        | [] -> Error EmptyCandidates
        | [digit] -> Ok (Decided digit)
        | candidates -> Ok (Undecided candidates)

    let cellShow = function
        | Decided digit -> string digit
        | Undecided _ -> "0"

    let toString (board: Board) =
        board |> List.map cellShow |> String.concat ""

    let initBoard: Board = List.replicate 81 (Undecided digits)

    let populateBoard (board: Board) (puzzle: string): Board =
        List.map2 (fun cell digit ->
            if digit = '0' then cell else Decided (int digit - int '0'))
            board (Seq.toList puzzle)

    // Region indices retain the original one-based convention.
    let extractRow (board: Board) i: Region =
        board |> List.skip ((i - 1) * 9) |> List.take 9

    let extractCol (board: Board) i: Region =
        board |> List.chunkBySize 9 |> List.map (List.item (i - 1))

    let extractBox (board: Board) i: Region =
        let firstRow = ((i - 1) / 3) * 3 + 1
        let firstCol = ((i - 1) % 3) * 3

        [firstRow .. firstRow + 2]
        |> List.collect (fun row -> extractRow board row |> List.skip firstCol |> List.take 3)

    // Both transformations are their own inverses, so the row sweeps can
    // be applied to columns and boxes and then restore row-major ordering.
    let sTranspose board = digits |> List.collect (extractCol board)
    let sBtransform board = digits |> List.collect (extractBox board)

    let regions board =
        [ for kind, extract in [Row, extractRow; Column, extractCol; Box, extractBox] do
              for i in digits do
                  yield kind, i, extract board i ]

    let duplicateDigit region =
        region
        |> List.choose (function Decided digit -> Some digit | Undecided _ -> None)
        |> List.countBy id
        |> List.tryPick (fun (digit, count) -> if count > 1 then Some digit else None)

    let parse (puzzle: string) =
        if isNull puzzle then
            Error (InvalidLength 0)
        elif puzzle.Length <> 81 then
            Error (InvalidLength puzzle.Length)
        else
            match puzzle |> Seq.tryFindIndex (fun c -> c < '0' || c > '9') with
            | Some index -> Error (InvalidCharacter (index + 1, puzzle[index]))
            | None ->
                let board = populateBoard initBoard puzzle

                let duplicate =
                    regions board
                    |> List.tryPick (fun (kind, index, region) ->
                        duplicateDigit region
                        |> Option.map (fun digit -> DuplicateGiven (kind, index, digit)))

                match duplicate with
                | Some error -> Error error
                | None -> Ok board

    let finished (board: Board) =
        board.Length = 81 && List.forall decided board

    let preservesGivens (initial: Board) (solution: Board) =
        List.forall2 (fun given cell -> not (decided given) || given = cell) initial solution

module internal Rules =
    open Board

    let validateRegion (region: Region) =
        match duplicateDigit region with
        | Some digit -> Error (DuplicateDecidedDigit digit)
        | None ->
            if List.exists (fromCell >> List.isEmpty) region then
                Error EmptyCandidates
            else
                let available = region |> List.collect fromCell |> Set.ofList

                match digits |> List.tryFind (fun digit -> not (Set.contains digit available)) with
                | Some digit -> Error (MissingDigit digit)
                | None -> Ok ()

    let findContradiction board =
        regions board
        |> ResultList.traverse (fun (_, _, region) -> validateRegion region)
        |> Result.map ignore

    let prune singles = function
        | Decided digit -> Ok (Decided digit)
        | Undecided candidates ->
            candidates
            |> List.filter (fun candidate -> not (List.contains candidate singles))
            |> toCell

    // Remove decided values from every undecided cell (naked singles).
    let sweep region =
        validateRegion region
        |> Result.bind (fun () ->
            let singles = region |> List.filter decided |> List.collect fromCell
            ResultList.traverse (prune singles) region)
        |> Result.bind (fun next -> validateRegion next |> Result.map (fun () -> next))

    // A candidate that occurs in only one cell must belong to that cell.
    let usweep region =
        validateRegion region
        |> Result.bind (fun () ->
            let uniques =
                region
                |> List.collect fromCell
                |> List.countBy id
                |> List.choose (fun (digit, count) -> if count = 1 then Some digit else None)

            region
            |> ResultList.traverse (function
                | Decided digit -> Ok (Decided digit)
                | Undecided candidates as cell ->
                    match candidates |> List.filter (fun digit -> List.contains digit uniques) with
                    | [] -> Ok cell
                    | [digit] -> Ok (Decided digit)
                    | _ -> Error InsufficientCandidates))
        |> Result.bind (fun next -> validateRegion next |> Result.map (fun () -> next))

    let rec private combinations k items = seq {
        match k, items with
        | 0, _ -> yield []
        | _, [] -> ()
        | _, head :: tail ->
            for rest in combinations (k - 1) tail do
                yield head :: rest

            yield! combinations k tail
    }

    // A naked subset of k distinct cell positions reserves its k digits.
    // Only cells outside that subset may lose those candidates.
    let ecsweepk region k =
        let undecided = region |> List.indexed |> List.filter (snd >> decided >> not)

        combinations k undecided
        |> Seq.tryPick (fun group ->
            let reserved = group |> List.collect (snd >> fromCell) |> List.distinct

            if reserved.Length < k then
                Some (Error InsufficientCandidates)
            elif reserved.Length = k then
                let positions = group |> List.map fst |> Set.ofList

                let result =
                    region
                    |> List.indexed
                    |> ResultList.traverse (fun (index, cell) ->
                        if Set.contains index positions then Ok cell else prune reserved cell)
                    |> Result.bind (fun next -> validateRegion next |> Result.map (fun () -> next))

                match result with
                | Ok next when next = region -> None
                | _ -> Some result
            else
                None)
        |> Option.defaultValue (Ok region)

    let ecsweep region =
        validateRegion region
        |> Result.bind (fun () ->
            let count = region |> List.filter (decided >> not) |> List.length

            // Prefer the original descending subset sizes. Restart the
            // basic rules once a useful subset has been found.
            [count - 1 .. -1 .. 2]
            |> Seq.tryPick (fun k ->
                match ecsweepk region k with
                | Ok next when next = region -> None
                | result -> Some result)
            |> Option.defaultValue (Ok region))

    let private applyRows check board =
        board |> List.chunkBySize 9 |> ResultList.traverse check |> Result.map List.concat

    let private transformCheck transform check board =
        board |> transform |> check |> Result.map transform

    let checkRows = applyRows (sweep >> Result.bind usweep)
    let checkCols = transformCheck sTranspose checkRows
    let checkBoxes = transformCheck sBtransform checkRows

    let ecSweepRows = applyRows ecsweep
    let ecSweepCols = transformCheck sTranspose ecSweepRows
    let ecSweepBoxes = transformCheck sBtransform ecSweepRows

    let basicRound board =
        checkRows board |> Result.bind checkCols |> Result.bind checkBoxes

    let subsetRound board =
        ecSweepRows board |> Result.bind ecSweepCols |> Result.bind ecSweepBoxes

module internal Solver =
    open Board
    open Rules

    let private checkedRound sweep board =
        sweep board
        |> Result.bind (fun next -> findContradiction next |> Result.map (fun () -> next))
        |> Result.mapError (fun _ -> NoSolution)

    // A work unit is a complete basic or subset round, or one trial guess.
    // Every branch receives the remaining budget from the preceding branch.
    let rec deduceUntil stop remaining board =
        if finished board then
            let result =
                findContradiction board
                |> Result.map (fun () -> board)
                |> Result.mapError (fun _ -> NoSolution)

            result, remaining
        elif stop board then
            Ok board, remaining
        elif remaining <= 0 then
            Error WorkLimitExceeded, 0
        else
            let remaining = remaining - 1

            match checkedRound basicRound board with
            | Error error -> Error error, remaining
            | Ok next when next <> board -> deduceUntil stop remaining next
            | Ok _ when remaining = 0 -> Error WorkLimitExceeded, 0
            | Ok _ ->
                let remaining = remaining - 1

                match checkedRound subsetRound board with
                | Error error -> Error error, remaining
                | Ok next when next <> board -> deduceUntil stop remaining next
                | Ok _ -> Ok board, remaining

    let solveBoard remaining board = deduceUntil (fun _ -> false) remaining board

    let guess board index candidate =
        List.updateAt index (Decided candidate) board

    let rec bruteForce remaining board =
        let result, remaining = solveBoard remaining board

        match result with
        | Error error -> Error error, remaining
        | Ok solved when finished solved -> Ok solved, remaining
        | Ok stalled ->
            let index = stalled |> List.findIndex (decided >> not)
            let candidates = stalled |> List.item index |> fromCell

            let rec reduce remaining = function
                | [] -> Error NoSolution, remaining
                | _ when remaining = 0 -> Error WorkLimitExceeded, 0
                | candidate :: rest ->
                    match bruteForce (remaining - 1) (guess stalled index candidate) with
                    | Error NoSolution, remaining -> reduce remaining rest
                    | outcome -> outcome

            reduce remaining candidates

module Sudoku =
    open Board

    let defaultWorkLimit = 10_000

    let validate puzzle = Board.parse puzzle |> Result.map ignore

    let solveWithLimit workLimit puzzle =
        if workLimit < 0 then invalidArg (nameof workLimit) "Work limit must be nonnegative."

        Board.parse puzzle
        |> Result.mapError InvalidInput
        |> Result.bind (fun initial ->
            let result, _ = Solver.bruteForce workLimit initial

            result
            |> Result.bind (fun solution ->
                if finished solution && preservesGivens initial solution && Rules.findContradiction solution = Ok () then
                    Ok (toString solution)
                else
                    Error NoSolution))

    let solve puzzle = solveWithLimit defaultWorkLimit puzzle

    let hintWithLimit workLimit puzzle =
        if workLimit < 0 then invalidArg (nameof workLimit) "Work limit must be nonnegative."

        Board.parse puzzle
        |> Result.mapError (InvalidInput >> HintSolveError)
        |> Result.bind (fun initial ->
            if finished initial then
                Error PuzzleAlreadySolved
            else
                let newDigit board =
                    List.zip initial board
                    |> List.indexed
                    |> List.tryFind (fun (_, (before, after)) -> not (decided before) && decided after)

                let result, _ = Solver.deduceUntil (newDigit >> Option.isSome) workLimit initial

                result
                |> Result.mapError HintSolveError
                |> Result.bind (fun deduced ->
                    match newDigit deduced with
                    | Some (index, (_, cell)) -> Ok (initial |> List.updateAt index cell |> toString)
                    | None -> Error NoHintAvailable))

    let hint puzzle = hintWithLimit defaultWorkLimit puzzle
