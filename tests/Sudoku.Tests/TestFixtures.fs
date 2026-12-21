module Sudoku.Tests.Fixtures

open System
open System.IO
open Sudoku.Core
open Xunit

let equal<'T> (expected: 'T) (actual: 'T) = Assert.Equal<'T>(expected, actual)

let puzzleDirectory = Path.Combine(AppContext.BaseDirectory, "puzzles")

let readSample folder name number =
    let text = File.ReadAllText(Path.Combine(puzzleDirectory, folder, $"{name}{number}"))
    text |> Seq.filter (Char.IsWhiteSpace >> not) |> Seq.toArray |> String

let samplePuzzle number = readSample "sample-puzzles" "puzzle" number
let sampleSolution number = readSample "sample-solutions" "solution" number

let poolLines () = File.ReadAllLines(Path.Combine(puzzleDirectory, "puzzle-pool"))

let unwrap = function
    | Ok value -> value
    | Error error -> failwithf "Unexpected error: %A" error

let boardWithClues entries =
    let cells = Array.create 81 '0'

    for index, digit in entries do
        cells[index] <- digit

    String cells

// Check solved strings independently of the core project's region helpers.
let assertValidSolution (puzzle: string) (solution: string) =
    equal 81 solution.Length
    Assert.All(solution, fun digit -> Assert.InRange(digit, '1', '9'))

    for index in 0 .. 80 do
        if puzzle[index] <> '0' then equal puzzle[index] solution[index]

    let expected = [ '1' .. '9' ]

    for i in 0 .. 8 do
        let row = [for j in 0 .. 8 -> solution[i * 9 + j]]
        let column = [for j in 0 .. 8 -> solution[j * 9 + i]]
        let box =
            [ for row in 0 .. 2 do
                  for col in 0 .. 2 do
                      yield solution[((i / 3) * 3 + row) * 9 + (i % 3) * 3 + col] ]

        equal expected (List.sort row)
        equal expected (List.sort column)
        equal expected (List.sort box)

let hardPuzzle = "100007090030020008009600500005300900010080002600004000300000010040000007007000300"
