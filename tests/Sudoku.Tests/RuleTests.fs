module Sudoku.Tests.RuleTests

open Sudoku.Core
open Sudoku.Tests.Fixtures
open Xunit

[<Fact>]
let ``parsed board retains givens and candidate lists`` () =
    let puzzle = samplePuzzle 1
    let board = Board.parse puzzle |> unwrap
    equal 81 board.Length
    equal (Undecided [1 .. 9]) board[0]
    equal (Decided 2) board[3]
    equal puzzle (Board.toString board)
    equal false (Board.finished board)

[<Fact>]
let ``row column and box extraction and transformations preserve order`` () =
    let board = [1 .. 81] |> List.map Decided
    let decided values = List.map Decided values

    equal (decided [1 .. 9]) (Board.extractRow board 1)
    equal (decided [73 .. 81]) (Board.extractRow board 9)
    equal (decided [1; 10; 19; 28; 37; 46; 55; 64; 73]) (Board.extractCol board 1)
    equal (decided [9; 18; 27; 36; 45; 54; 63; 72; 81]) (Board.extractCol board 9)
    equal (decided [1; 2; 3; 10; 11; 12; 19; 20; 21]) (Board.extractBox board 1)
    equal (decided [61; 62; 63; 70; 71; 72; 79; 80; 81]) (Board.extractBox board 9)
    equal 27 (Board.regions board |> List.length)
    equal board (board |> Board.sTranspose |> Board.sTranspose)
    equal board (board |> Board.sBtransform |> Board.sBtransform)

[<Fact>]
let ``pruning decides singletons and reports empty candidates`` () =
    equal (Ok (Decided 2)) (Rules.prune [1; 3] (Undecided [1; 2; 3]))
    equal (Ok (Undecided [2; 3])) (Rules.prune [1] (Undecided [1; 2; 3]))
    equal (Ok (Decided 1)) (Rules.prune [1] (Decided 1))
    equal (Error EmptyCandidates) (Rules.prune [1; 2] (Undecided [1; 2]))

[<Fact>]
let ``sweep removes decided digits from the region`` () =
    let region =
        [Decided 1; Undecided [1; 2]; Undecided [1; 3; 4]; Decided 5; Decided 6;
         Decided 7; Decided 8; Decided 9; Undecided [3; 4]]

    let updated = Rules.sweep region |> unwrap
    equal (Decided 2) updated[1]
    equal (Undecided [3; 4]) updated[2]
    equal (Decided 1) updated[0]

[<Fact>]
let ``hidden single is decided even with multiple candidates`` () =
    let region = [Undecided [1; 2]; Undecided [2; 3]; Undecided [2; 3]] @ List.map Decided [4 .. 9]
    let updated = Rules.usweep region |> unwrap
    equal (Decided 1) updated[0]
    equal (Undecided [2; 3]) updated[1]

[<Fact>]
let ``two digits that can only share one cell are contradictory`` () =
    let region =
        [Undecided [1; 2; 3]; Undecided [3; 4]; Undecided [3; 4]; Undecided [3; 4]] @ List.map Decided [5 .. 9]

    equal (Error InsufficientCandidates) (Rules.usweep region)

[<Fact>]
let ``naked pair reserves candidates in its own two cells`` () =
    let region =
        [Undecided [1; 2]; Undecided [1; 2]; Undecided [1; 2; 3]; Undecided [3; 4]] @ List.map Decided [5 .. 9]

    let updated = Rules.ecsweepk region 2 |> unwrap
    equal (Undecided [1; 2]) updated[0]
    equal (Undecided [1; 2]) updated[1]
    equal (Decided 3) updated[2]
    equal (Undecided [3; 4]) updated[3]

[<Fact>]
let ``naked triple eliminates only candidates in other cells`` () =
    let region =
        [Undecided [1; 2]; Undecided [2; 3]; Undecided [1; 3]; Undecided [1; 3; 4]; Undecided [4; 5]]
        @ List.map Decided [6 .. 9]

    let updated = Rules.ecsweepk region 3 |> unwrap
    equal (List.take 3 region) (List.take 3 updated)
    equal (Decided 4) updated[3]
    equal (Undecided [4; 5]) updated[4]
    Assert.NotEqual<Region>(region, Rules.ecsweep region |> unwrap)

[<Fact>]
let ``three cells sharing only two digits are contradictory`` () =
    let region =
        [Undecided [1; 2]; Undecided [1; 2]; Undecided [1; 2]; Undecided [3; 4; 5]]
        @ [Undecided [3; 4; 5]] @ List.map Decided [6 .. 9]

    equal (Error InsufficientCandidates) (Rules.ecsweepk region 3)
    equal (Error EmptyCandidates) (Rules.ecsweepk region 2)

[<Fact>]
let ``contradiction detection catches duplicates missing digits and empty cells`` () =
    let duplicate = [Decided 1; Decided 1] @ List.replicate 7 (Undecided [2 .. 9])
    let missing = List.replicate 9 (Undecided [1 .. 8])
    let empty = Undecided [] :: List.replicate 8 (Undecided [1 .. 9])

    equal (Error (DuplicateDecidedDigit 1)) (Rules.validateRegion duplicate)
    equal (Error (MissingDigit 9)) (Rules.validateRegion missing)
    equal (Error EmptyCandidates) (Rules.validateRegion empty)

[<Fact>]
let ``row column and box checks use the same elimination rule`` () =
    let board = boardWithClues [0, '5'] |> Board.parse |> unwrap
    let without5 = Undecided [1; 2; 3; 4; 6; 7; 8; 9]
    let untouched = Undecided [1 .. 9]

    let rows = Rules.checkRows board |> unwrap
    equal without5 rows[1]
    equal untouched rows[9]

    let cols = Rules.checkCols board |> unwrap
    equal without5 cols[9]
    equal untouched cols[1]

    let boxes = Rules.checkBoxes board |> unwrap
    equal without5 boxes[10]
    equal untouched boxes[3]

    let round = Rules.basicRound board |> unwrap
    equal without5 round[1]
    equal without5 round[9]
    equal without5 round[10]
    equal untouched round[40]
