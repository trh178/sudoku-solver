module Sudoku.Cli.Program

open System
open System.IO
open Sudoku.Core

let private usage =
    "Usage: sudoku [solve | solve <puzzle number> | hint [<puzzle>] | generate | help | version]\n"
    + "solve: read an 81-digit puzzle from standard input\n"
    + "solve <puzzle number>: solve a puzzle from the pool (1-based)\n"
    + "hint: read an 81-digit puzzle from standard input or an argument and fill one deducible digit\n"
    + "generate: select a random puzzle from the pool"

let readPool path =
    try
        File.ReadLines path
        |> PuzzlePool.parse
        |> Result.mapError ErrorMessages.pool
    with
    | :? IOException as ex -> Error $"Unable to read puzzle pool: {ex.Message}"
    | :? UnauthorizedAccessException as ex -> Error $"Unable to read puzzle pool: {ex.Message}"

// Inject I/O and random selection so the same command handling can be
// exercised through the real CLI and deterministic tests.
let run (input: TextReader) (output: TextWriter) (errors: TextWriter)
        (loadPool: unit -> Result<string list, string>) (chooseIndex: int -> int) args =
    let printResult = function
        | Ok (line: string) ->
            output.WriteLine line
            0
        | Error (message: string) ->
            errors.WriteLine message
            1

    let solve puzzle = Sudoku.solve puzzle |> Result.mapError ErrorMessages.solve
    let hint puzzle = Sudoku.hint puzzle |> Result.mapError ErrorMessages.hint

    match args with
    | [| "solve" |] -> input.ReadLine() |> solve |> printResult
    | [| "hint" |] -> input.ReadLine() |> hint |> printResult
    | [| "hint"; puzzle |] -> puzzle |> hint |> printResult
    | [| "solve"; number |] ->
        match Int32.TryParse number with
        | true, n ->
            loadPool ()
            |> Result.bind (PuzzlePool.puzzleAt n >> Result.mapError ErrorMessages.pool)
            |> Result.bind solve
            |> printResult
        | _ -> printResult (Error "Puzzle number must be an integer.")
    | [| "generate" |] ->
        loadPool ()
        |> Result.bind (PuzzlePool.generate chooseIndex >> Result.mapError ErrorMessages.pool)
        |> printResult
    | [||] | [| "help" |] | [| "--help" |] -> printResult (Ok usage)
    | [| "version" |] | [| "--version" |] ->
        printResult (Ok "Sudoku-Solver version 0.2.0")
    | _ -> printResult (Error usage)

[<EntryPoint>]
let main args =
    let path = Path.Combine(AppContext.BaseDirectory, "puzzles", "puzzle-pool")
    run Console.In Console.Out Console.Error (fun () -> readPool path) Random.Shared.Next args
