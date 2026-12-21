module Sudoku.Cli.Program

open System
open System.IO
open Sudoku.Core

let private usage =
    "Usage: sudoku [solve | solve <puzzle number> | generate | help | version]\n"
    + "solve: read an 81-digit puzzle from standard input\n"
    + "solve <puzzle number>: solve a puzzle from the pool (1-based)\n"
    + "generate: select a random puzzle from the pool"

let private inputErrorMessage = function
    | InvalidLength length -> $"Expected 81 digits, received {length}."
    | InvalidCharacter (position, character) -> $"Invalid character '{character}' at position {position}. Use digits 0–9."
    | DuplicateGiven (region, index, digit) -> $"Duplicate clue {digit} in {region} {index}."

let private solveErrorMessage = function
    | InvalidInput error -> inputErrorMessage error
    | NoSolution -> "The puzzle has no solution."
    | WorkLimitExceeded -> "The solver reached its work limit before finding a solution."

let private poolErrorMessage = function
    | EmptyPool -> "The puzzle pool is empty."
    | InvalidPuzzleLine (line, error) -> $"Invalid puzzle on pool line {line}. {inputErrorMessage error}"
    | InvalidPuzzleNumber number -> $"Puzzle number {number} is outside the puzzle pool."

let readPool path =
    try
        File.ReadLines path
        |> PuzzlePool.parse
        |> Result.mapError poolErrorMessage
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

    let solve puzzle = Sudoku.solve puzzle |> Result.mapError solveErrorMessage

    match args with
    | [| "solve" |] -> input.ReadLine() |> solve |> printResult
    | [| "solve"; number |] ->
        match Int32.TryParse number with
        | true, n ->
            loadPool ()
            |> Result.bind (PuzzlePool.puzzleAt n >> Result.mapError poolErrorMessage)
            |> Result.bind solve
            |> printResult
        | _ -> printResult (Error "Puzzle number must be an integer.")
    | [| "generate" |] ->
        loadPool ()
        |> Result.bind (PuzzlePool.generate chooseIndex >> Result.mapError poolErrorMessage)
        |> printResult
    | [||] | [| "help" |] | [| "--help" |] -> printResult (Ok usage)
    | [| "version" |] | [| "--version" |] ->
        printResult (Ok "Sudoku-Solver version 0.2.0")
    | _ -> printResult (Error usage)

[<EntryPoint>]
let main args =
    let path = Path.Combine(AppContext.BaseDirectory, "puzzles", "puzzle-pool")
    run Console.In Console.Out Console.Error (fun () -> readPool path) Random.Shared.Next args
