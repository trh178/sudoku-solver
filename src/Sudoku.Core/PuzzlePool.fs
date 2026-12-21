namespace Sudoku.Core

type PoolError =
    | EmptyPool
    | InvalidPuzzleLine of line: int * error: InputError
    | InvalidPuzzleNumber of number: int

module PuzzlePool =
    let parse (lines: seq<string>) =
        lines
        |> Seq.mapi (fun index line -> index + 1, line.Trim())
        |> Seq.filter (snd >> System.String.IsNullOrEmpty >> not)
        |> Seq.toList
        |> ResultList.traverse (fun (line, puzzle) ->
            Sudoku.validate puzzle
            |> Result.map (fun () -> puzzle)
            |> Result.mapError (fun error -> InvalidPuzzleLine (line, error)))
        |> Result.bind (function [] -> Error EmptyPool | puzzles -> Ok puzzles)

    // CLI puzzle numbers are one-based, as in the Haskell implementation.
    let puzzleAt number puzzles =
        if number < 1 then
            Error (InvalidPuzzleNumber number)
        else
            match List.tryItem (number - 1) puzzles with
            | Some puzzle -> Ok puzzle
            | None -> Error (InvalidPuzzleNumber number)

    let generate (chooseIndex: int -> int) puzzles =
        match puzzles with
        | [] -> Error EmptyPool
        | _ ->
            let index = chooseIndex (List.length puzzles)
            puzzleAt (index + 1) puzzles
