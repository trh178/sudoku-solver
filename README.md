# Sudoku Solver

A revival of the original 2013 Haskell Sudoku solver, preserving its human-style constraint-based solving approach.

The planned implementation uses F# and .NET for the solver, an AWS-hosted HTTP API, and a mobile-friendly browser SPA that recognizes Sudoku puzzles using the phone's camera.

Development is currently in the planning and repository setup phase. See [PLAN.md](PLAN.md) for the architecture, proposed technology choices, AWS cost estimates and milestones.

## Repository structure

| Directory | Purpose |
| --- | --- |
| [original/](original/) | Complete original Haskell project, including its [README](original/README.md). |
| [puzzles/](puzzles/) | Puzzle fixtures and the 244-puzzle pool for the revived solver. |
| [src/](src/) | Planned F# solver library, CLI and API. |
| [tests/](tests/) | Planned automated tests. |
| [web/](web/) | Planned browser SPA and camera recognition. |
| [infra/](infra/) | Planned AWS infrastructure and deployment. |

The original project and its usage instructions are preserved together. The revived implementation directories are prepared for development.
