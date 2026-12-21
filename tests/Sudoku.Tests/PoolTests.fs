module Sudoku.Tests.PoolTests

open Sudoku.Core
open Sudoku.Tests.Fixtures
open Xunit

[<Fact>]
let ``original pool retains all 244 distinct canonical puzzles`` () =
    let puzzles = poolLines () |> PuzzlePool.parse |> unwrap
    equal 244 puzzles.Length
    equal 244 (puzzles |> List.distinct |> List.length)
    Assert.All(puzzles, fun puzzle -> equal 81 puzzle.Length)

[<Fact>]
let ``pool trims puzzle lines and ignores empty lines`` () =
    let first, second = samplePuzzle 1, samplePuzzle 2
    equal (Ok [first; second]) (PuzzlePool.parse ["  " + first; ""; "\t"; second + "  "])
    equal (Error EmptyPool) (PuzzlePool.parse [""; "  "])

[<Fact>]
let ``malformed pool entry reports original line number`` () =
    equal (Error (InvalidPuzzleLine (3, InvalidLength 2))) (PuzzlePool.parse [samplePuzzle 1; ""; "12"])

[<Fact>]
let ``pool lookup uses one based numbers with explicit bounds`` () =
    let puzzles = poolLines () |> PuzzlePool.parse |> unwrap
    equal (Ok puzzles.Head) (PuzzlePool.puzzleAt 1 puzzles)
    equal (Ok (List.last puzzles)) (PuzzlePool.puzzleAt 244 puzzles)
    equal (Error (InvalidPuzzleNumber 0)) (PuzzlePool.puzzleAt 0 puzzles)
    equal (Error (InvalidPuzzleNumber 245)) (PuzzlePool.puzzleAt 245 puzzles)

[<Fact>]
let ``random generation allows both ends of actual pool`` () =
    let puzzles = poolLines () |> PuzzlePool.parse |> unwrap

    let chooseFirst count =
        equal 244 count
        0

    let chooseLast count =
        equal 244 count
        count - 1

    equal (Ok puzzles.Head) (PuzzlePool.generate chooseFirst puzzles)
    equal (Ok (List.last puzzles)) (PuzzlePool.generate chooseLast puzzles)
    equal (Error EmptyPool) (PuzzlePool.generate (fun _ -> failwith "Empty pool") [])
