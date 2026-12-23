module Sudoku.Tests.SolverTests

open System
open Sudoku.Core
open Sudoku.Tests.Fixtures
open Xunit

[<Theory>]
[<InlineData(1)>]
[<InlineData(2)>]
[<InlineData(3)>]
[<InlineData(4)>]
[<InlineData(5)>]
[<InlineData(6)>]
let ``original sample solution matches exactly`` number =
    let puzzle = samplePuzzle number
    let solution = Sudoku.solve puzzle |> unwrap
    equal (sampleSolution number) solution
    assertValidSolution puzzle solution

type PoolPuzzleCases =
    static member Cases: seq<obj array> =
        poolLines ()
        |> Seq.mapi (fun index puzzle -> [| box (index + 1); box (puzzle.Trim()) |])

[<Theory>]
[<MemberData("Cases", MemberType = typeof<PoolPuzzleCases>)>]
let ``original pool puzzle has a valid solution`` (number: int) (puzzle: string) =
    match Sudoku.solve puzzle with
    | Ok solution -> assertValidSolution puzzle solution
    | Error error -> failwithf "Pool puzzle %d: %A" number error

[<Theory>]
[<InlineData(0)>]
[<InlineData(80)>]
[<InlineData(82)>]
let ``invalid input length is rejected`` length =
    equal (Error (InvalidInput (InvalidLength length))) (Sudoku.solve (String.replicate length "0"))

[<Fact>]
let ``null input is rejected`` () =
    equal (Error (InvalidInput (InvalidLength 0))) (Sudoku.solve null)

[<Theory>]
[<InlineData('.')>]
[<InlineData('x')>]
[<InlineData(' ')>]
[<InlineData('１')>]
let ``only ASCII digits are accepted`` character =
    let puzzle = boardWithClues [35, character]
    equal (Error (InvalidInput (InvalidCharacter (36, character)))) (Sudoku.solve puzzle)

[<Fact>]
let ``duplicate givens are rejected in rows columns and boxes`` () =
    let cases =
        [ Row, 1, [0, '3'; 8, '3']
          Column, 1, [0, '3'; 72, '3']
          Box, 1, [0, '3'; 10, '3'] ]

    for kind, index, entries in cases do
        equal (Error (InvalidInput (DuplicateGiven (kind, index, 3)))) (entries |> boardWithClues |> Sudoku.solve)

[<Fact>]
let ``completed valid puzzle needs no work`` () =
    let solution = sampleSolution 1
    equal (Ok solution) (Sudoku.solveWithLimit 0 solution)

[<Fact>]
let ``consistent givens can still describe an unsolvable puzzle`` () =
    let puzzle = "123456780" + "000000009" + String.replicate 63 "0"
    equal (Ok ()) (Sudoku.validate puzzle)
    equal (Error NoSolution) (Sudoku.solve puzzle)

[<Fact>]
let ``logical rules solve an easy puzzle before guessing`` () =
    let initial = samplePuzzle 1 |> Board.parse |> unwrap
    let result, remaining = Solver.solveBoard Sudoku.defaultWorkLimit initial
    let solved = unwrap result
    Assert.True(Board.finished solved)
    Assert.InRange(remaining, 1, Sudoku.defaultWorkLimit - 1)
    equal (sampleSolution 1) (Board.toString solved)

[<Fact>]
let ``hard puzzle reaches a logical fixed point then uses fallback search`` () =
    let initial = Board.parse hardPuzzle |> unwrap
    let result, remaining = Solver.solveBoard Sudoku.defaultWorkLimit initial
    let stalled = unwrap result
    Assert.False(Board.finished stalled)
    equal (Ok stalled) (Rules.basicRound stalled)
    equal (Ok stalled) (Rules.subsetRound stalled)
    let solved, remainingAfterSearch = Solver.bruteForce remaining stalled
    Assert.True(remainingAfterSearch < remaining)
    assertValidSolution hardPuzzle (solved |> unwrap |> Board.toString)
    assertValidSolution hardPuzzle (Sudoku.solve hardPuzzle |> unwrap)

[<Fact>]
let ``failed guesses backtrack without resetting the work budget`` () =
    let initial = Board.parse hardPuzzle |> unwrap
    let result, remaining = Solver.solveBoard Sudoku.defaultWorkLimit initial
    let stalled = unwrap result
    let index = stalled |> List.findIndex (Board.decided >> not)
    let firstCandidate = stalled |> List.item index |> Board.fromCell |> List.head

    let failed, afterFailure = Solver.bruteForce remaining (Solver.guess stalled index firstCandidate)
    equal (Error NoSolution) failed
    Assert.True(afterFailure < remaining)

    // Two rounds establish the same fixed point and one unit tries the
    // first candidate. The failed branch must leave no budget to try others.
    let budget = remaining - afterFailure + 3
    let limited, left = Solver.bruteForce budget stalled
    equal (Error WorkLimitExceeded) limited
    equal 0 left

    let solution, _ = Solver.bruteForce remaining stalled
    assertValidSolution hardPuzzle (solution |> unwrap |> Board.toString)

[<Fact>]
let ``search has a deterministic first solution even for ambiguous puzzles`` () =
    let puzzle = String.replicate 81 "0"
    let solution = Sudoku.solve puzzle |> unwrap
    assertValidSolution puzzle solution
    equal (Ok solution) (Sudoku.solve puzzle)

[<Fact>]
let ``work limit distinguishes exhaustion from no solution`` () =
    equal (Error WorkLimitExceeded) (Sudoku.solveWithLimit 0 hardPuzzle)
    equal (Error WorkLimitExceeded) (Sudoku.solveWithLimit 1 hardPuzzle)
    let unsolved = String.replicate 81 "0"
    equal (Error WorkLimitExceeded) (Sudoku.solveWithLimit 2 unsolved)
    Assert.Throws<ArgumentException>(fun () -> Sudoku.solveWithLimit -1 hardPuzzle |> ignore) |> ignore

[<Fact>]
let ``repeated hints fill one correct digit at a time until an easy puzzle is solved`` () =
    let solution = sampleSolution 1
    let mutable puzzle = samplePuzzle 1
    let blanks = puzzle |> Seq.filter ((=) '0') |> Seq.length

    for _ in 1 .. blanks do
        let hint = Sudoku.hint puzzle |> unwrap
        equal 81 hint.Length
        let changes = [ for index in 0 .. 80 do if puzzle[index] <> hint[index] then yield index ]
        let index = Assert.Single(changes)
        equal '0' puzzle[index]
        equal solution[index] hint[index]
        equal (Ok hint) (Sudoku.hint puzzle)
        puzzle <- hint

    equal solution puzzle
    equal (Error PuzzleAlreadySolved) (Sudoku.hint puzzle)

[<Fact>]
let ``hint stops at a logical fixed point even when the solver could guess`` () =
    let initial = Board.parse hardPuzzle |> unwrap
    let result, _ = Solver.solveBoard Sudoku.defaultWorkLimit initial
    let stalled = result |> unwrap |> Board.toString
    equal (Error NoHintAvailable) (Sudoku.hint stalled)
    assertValidSolution stalled (Sudoku.solve stalled |> unwrap)
    equal (Error NoHintAvailable) (Sudoku.hint (String.replicate 81 "0"))

[<Fact>]
let ``hint reports invalid and contradictory input`` () =
    equal (Error (HintSolveError (InvalidInput (InvalidLength 2)))) (Sudoku.hint "12")
    let puzzle = "123456780" + "000000009" + String.replicate 63 "0"
    equal (Error (HintSolveError NoSolution)) (Sudoku.hint puzzle)

[<Fact>]
let ``hint work limit is enforced without changing the CLI default`` () =
    let puzzle = samplePuzzle 1
    equal (Error (HintSolveError WorkLimitExceeded)) (Sudoku.hintWithLimit 0 puzzle)
    equal (Sudoku.hint puzzle) (Sudoku.hintWithLimit 1 puzzle)
    equal (Error PuzzleAlreadySolved) (Sudoku.hintWithLimit 0 (sampleSolution 1))
    Assert.Throws<ArgumentException>(fun () -> Sudoku.hintWithLimit -1 puzzle |> ignore) |> ignore
