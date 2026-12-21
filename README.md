# Sudoku Solver

A revival of the original 2013 Haskell Sudoku solver, preserving its human-style constraint-based solving approach.

The revived solver and command-line interface use F# and .NET 10. Upcoming phases will add an AWS-hosted HTTP API and a mobile-friendly browser SPA that recognizes Sudoku puzzles using the phone's camera.

See [PLAN.md](PLAN.md) for the architecture, AWS cost estimates and implementation milestones.

## Run the solver

Install the [.NET 10 SDK](https://dotnet.microsoft.com/download/dotnet/10.0). From the repository root, build the solution and run the tests.

```powershell
dotnet build
dotnet test
```

Solve a puzzle from a file. The input is an 81-digit line in row-major order with `0` for empty cells. The output is one 81-digit solution line.

```powershell
Get-Content puzzles/sample-puzzles/puzzle1 | dotnet run --project src/Sudoku.Cli -- solve
```

Solve a puzzle by its one-based number in the 244-puzzle pool, or generate a random puzzle from the pool.

```powershell
dotnet run --project src/Sudoku.Cli -- solve 1
dotnet run --project src/Sudoku.Cli -- generate
dotnet run --project src/Sudoku.Cli -- help
```

Malformed, inconsistent and unsolvable puzzles produce an error and a nonzero exit code. The first valid solution is returned for a puzzle with multiple solutions. Exceptionally expensive puzzles report that the solver's work limit has been reached.

The reusable F# library exposes `Sudoku.solve`, `Sudoku.solveWithLimit` and `Sudoku.validate` in the `Sudoku.Core` namespace. Solving uses the original staged logic (candidate elimination, hidden singles and naked subsets), followed by bounded backtracking when necessary. The tests verify all original sample solutions and independently check the validity of solutions for the entire puzzle pool.

## Repository structure

| Directory | Purpose |
| --- | --- |
| [original/](original/) | Complete original Haskell project, including its [README](original/README.md). |
| [puzzles/](puzzles/) | Puzzle fixtures and the 244-puzzle pool for the revived solver. |
| [src/Sudoku.Core/](src/Sudoku.Core/) | Pure F# solver, puzzle validation and pool selection. |
| [src/Sudoku.Cli/](src/Sudoku.Cli/) | F# command-line interface. |
| [src/Sudoku.Api/](src/Sudoku.Api/) | Planned HTTP API. |
| [tests/Sudoku.Tests/](tests/Sudoku.Tests/) | Automated solver, rule, pool and CLI tests. |
| [web/](web/) | Planned browser SPA and camera recognition. |
| [infra/](infra/) | Planned AWS infrastructure and deployment. |

The original project and its usage instructions are preserved together.
