namespace Sudoku.Core

module ErrorMessages =
    let input = function
        | InvalidLength length -> $"Expected 81 digits, received {length}."
        | InvalidCharacter (position, character) -> $"Invalid character '{character}' at position {position}. Use digits 0–9."
        | DuplicateGiven (region, index, digit) -> $"Duplicate clue {digit} in {region} {index}."

    let solve = function
        | InvalidInput error -> input error
        | NoSolution -> "The puzzle has no solution."
        | WorkLimitExceeded -> "The solver reached its work limit before finding a solution."

    let hint = function
        | HintSolveError error -> solve error
        | PuzzleAlreadySolved -> "The puzzle is already solved."
        | NoHintAvailable -> "No deductive hint is available with the current solving rules."

    let pool = function
        | EmptyPool -> "The puzzle pool is empty."
        | InvalidPuzzleLine (line, error) -> $"Invalid puzzle on pool line {line}. {input error}"
        | InvalidPuzzleNumber number -> $"Puzzle number {number} is outside the puzzle pool."
