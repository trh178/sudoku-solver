module Sudoku.Tests.CliTests

open System
open System.Diagnostics
open System.IO
open Sudoku.Cli
open Sudoku.Core
open Sudoku.Tests.Fixtures
open Xunit

let private run input loadPool chooseIndex args =
    use reader = new StringReader(input)
    use output = new StringWriter()
    use errors = new StringWriter()
    let code = Program.run reader output errors loadPool chooseIndex args
    code, output.ToString().TrimEnd(), errors.ToString().TrimEnd()

let private pool () = Ok [samplePuzzle 1; samplePuzzle 2]
let private unusedPool () = failwith "This command should not read the puzzle pool."
let private unusedRandom _ = failwith "This command should not choose a random puzzle."

[<Fact>]
let ``solve reads canonical input from stdin and prints only the solution`` () =
    equal (0, sampleSolution 1, "") (run (samplePuzzle 1 + Environment.NewLine) unusedPool unusedRandom [| "solve" |])

[<Fact>]
let ``hint accepts stdin or a puzzle argument and prints one added digit`` () =
    let solution = sampleSolution 1
    let puzzle = "0" + solution.Substring(1)
    equal (0, solution, "") (run puzzle unusedPool unusedRandom [| "hint" |])
    equal (0, solution, "") (run "" unusedPool unusedRandom [| "hint"; puzzle |])

[<Fact>]
let ``hint reports when no placement is available`` () =
    equal (1, "", "The puzzle is already solved.") (run (sampleSolution 1) unusedPool unusedRandom [| "hint" |])
    equal (1, "", "No deductive hint is available with the current solving rules.")
        (run (String.replicate 81 "0") unusedPool unusedRandom [| "hint" |])

[<Fact>]
let ``solve pool number uses one-based lookup`` () =
    equal (0, sampleSolution 2, "") (run "" pool unusedRandom [| "solve"; "2" |])

[<Fact>]
let ``generate prints one random canonical pool line`` () =
    let chooseLast count =
        equal 2 count
        count - 1

    equal (0, samplePuzzle 2, "") (run "" pool chooseLast [| "generate" |])

[<Fact>]
let ``invalid input produces an error and nonzero exit code`` () =
    let code, output, error = run "12" unusedPool unusedRandom [| "solve" |]
    equal 1 code
    equal "" output
    Assert.Contains("Expected 81 digits", error)

[<Fact>]
let ``CLI reports the position of invalid characters and duplicate clues`` () =
    let puzzle = boardWithClues [35, '.']
    let code, output, error = run puzzle unusedPool unusedRandom [| "solve" |]
    equal 1 code
    equal "" output
    Assert.Contains("position 36", error)

    let puzzle = boardWithClues [0, '3'; 8, '3']
    let code, output, error = run puzzle unusedPool unusedRandom [| "solve" |]
    equal 1 code
    equal "" output
    Assert.Contains("Duplicate clue 3", error)

    let code, output, error = run "" unusedPool unusedRandom [| "solve" |]
    equal 1 code
    equal "" output
    Assert.Contains("Expected 81 digits", error)

[<Fact>]
let ``unsolvable puzzle reports failure instead of a partial board`` () =
    let puzzle = "123456780" + "000000009" + String.replicate 63 "0"
    equal (1, "", "The puzzle has no solution.") (run puzzle unusedPool unusedRandom [| "solve" |])

[<Theory>]
[<InlineData("0")>]
[<InlineData("3")>]
[<InlineData("abc")>]
let ``invalid pool number produces a clear error`` number =
    let code, output, error = run "" pool unusedRandom [| "solve"; number |]
    equal 1 code
    equal "" output
    Assert.Contains("Puzzle number", error)

[<Fact>]
let ``missing pool file returns an error`` () =
    let path = Path.Combine(puzzleDirectory, "this-pool-does-not-exist")
    match Program.readPool path with
    | Error message -> Assert.Contains("Unable to read puzzle pool", message)
    | Ok _ -> failwith "A missing file should be reported."

[<Fact>]
let ``CLI reads the packaged original pool`` () =
    let path = Path.Combine(puzzleDirectory, "puzzle-pool")
    let puzzles = Program.readPool path |> unwrap
    equal 244 puzzles.Length
    equal (poolLines () |> Array.head |> fun line -> line.Trim()) puzzles.Head

[<Fact>]
let ``empty or malformed pool files return meaningful errors`` () =
    let path = Path.GetTempFileName()

    try
        equal (Error "The puzzle pool is empty.") (Program.readPool path)
        File.WriteAllLines(path, [| samplePuzzle 1; "12" |])

        match Program.readPool path with
        | Error message -> Assert.Contains("Invalid puzzle on pool line 2", message)
        | Ok _ -> failwith "A malformed entry should be reported."
    finally
        File.Delete path

[<Fact>]
let ``pool load error is printed without choosing a puzzle`` () =
    equal (1, "", "Pool unavailable") (run "" (fun () -> Error "Pool unavailable") unusedRandom [| "generate" |])

[<Fact>]
let ``help and version commands succeed and unknown commands fail`` () =
    let code, output, error = run "" unusedPool unusedRandom [| "help" |]
    equal 0 code
    Assert.Contains("Usage: sudoku", output)
    equal "" error

    let code, output, error = run "" unusedPool unusedRandom [||]
    equal 0 code
    Assert.Contains("Usage: sudoku", output)
    equal "" error

    let code, output, error = run "" unusedPool unusedRandom [| "version" |]
    equal 0 code
    Assert.Contains("Sudoku-Solver version", output)
    equal "" error

    let code, output, error = run "" unusedPool unusedRandom [| "unknown" |]
    equal 1 code
    equal "" output
    Assert.Contains("Usage: sudoku", error)

[<Fact>]
let ``packaged CLI solves and generates from another working directory`` () =
    let executable = if OperatingSystem.IsWindows() then "Sudoku.Cli.exe" else "Sudoku.Cli"

    let invoke args =
        let info = ProcessStartInfo(Path.Combine(AppContext.BaseDirectory, executable))
        info.WorkingDirectory <- Path.GetTempPath()
        info.UseShellExecute <- false
        info.RedirectStandardOutput <- true
        info.RedirectStandardError <- true
        args |> List.iter info.ArgumentList.Add

        use child = Process.Start info
        let output = child.StandardOutput.ReadToEndAsync()
        let error = child.StandardError.ReadToEndAsync()

        if not (child.WaitForExit 10_000) then
            child.Kill()
            failwith "Packaged CLI did not exit in time."

        equal "" (error.GetAwaiter().GetResult().TrimEnd())
        equal 0 child.ExitCode
        output.GetAwaiter().GetResult().TrimEnd()

    let puzzles = poolLines () |> PuzzlePool.parse |> unwrap
    let solution = invoke ["solve"; "1"]
    assertValidSolution puzzles.Head solution
    let generated = invoke ["generate"]
    Assert.Contains(generated, puzzles)
