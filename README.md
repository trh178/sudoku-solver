# Sudoku Solver

A revival of the original 2013 Haskell Sudoku solver, preserving its human-style constraint-based solving approach.

The revived solver, command-line interface and HTTP API use F# and .NET 10. Upcoming phases will add a mobile-friendly browser SPA that recognizes Sudoku puzzles using the phone's camera and deploy the system to AWS.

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

## Run the API locally

Start the same ASP.NET Core API that will run in AWS Lambda.

```powershell
dotnet run --project src/Sudoku.Api -- --urls http://127.0.0.1:5080
```

In another PowerShell window, solve an original sample puzzle or generate a random puzzle.

```powershell
$puzzle = (Get-Content -Raw puzzles/sample-puzzles/puzzle1).Trim()
Invoke-RestMethod -Method POST -Uri http://127.0.0.1:5080/solve `
  -ContentType application/json -Body (@{ puzzle = $puzzle } | ConvertTo-Json -Compress)

Invoke-RestMethod http://127.0.0.1:5080/generate
```

| Endpoint | Request | Success (`200`) |
| --- | --- | --- |
| `POST /solve` | JSON object `{"puzzle":"<81 digits>"}` | `{"solution":"<81 digits>"}` |
| `GET /generate` | No body | `{"puzzle":"<81 digits>"}` (selected from the bundled pool) |

The solve request accepts at most 2,048 bytes of JSON. Errors have the shape `{"error":{"code":"invalid_puzzle","message":"Expected 81 digits, received 12."}}`.

| HTTP status | Error code |
| --- | --- |
| `400` | `invalid_json`, `invalid_request` or `invalid_puzzle` |
| `413` | `payload_too_large` |
| `415` | `unsupported_media_type` |
| `422` | `no_solution` |
| `503` | `work_limit_exceeded` or `pool_unavailable` |

The API defaults to 1,000 solver work units per request, which the regression tests verify is enough for all 244 original pool puzzles. CORS permits the local Vite origins `http://localhost:5173` and `http://127.0.0.1:5173`. ASP.NET configuration keys `Sudoku:WorkLimit` and `Sudoku:WebOrigin` can be supplied on the command line or set through environment variables `Sudoku__WorkLimit` and `Sudoku__WebOrigin`.

## Package and test the AWS Lambda API

The API runs with the managed .NET 10 Lambda runtime and API Gateway HTTP API payload format 2.0 using the AWS ASP.NET Core hosting adapter. The Lambda handler is the executable assembly `Sudoku.Api`.

```powershell
dotnet publish src/Sudoku.Api --configuration Release --runtime linux-x64 --self-contained false -p:UseAppHost=false
```

The publish directory under `src/Sudoku.Api/bin/Release/net10.0/linux-x64/publish/` contains the deployment files and the original puzzle pool. To test those files in the official AWS runtime emulator with Docker Desktop running, use the following PowerShell script.

```powershell
./infra/Test-Lambda.ps1
```

The smoke test uses API Gateway HTTP API event fixtures to verify both endpoints, base64-encoded JSON, error responses and a hard puzzle requiring backtracking. It stops the local container on completion. Regular automated tests run with `dotnet test`, independently of Docker or an AWS account.

[infra/template.yaml](infra/template.yaml) describes the API's SAM deployment, including a 512 MB Lambda, five-second timeout, two reserved concurrent invocations, low HTTP API throttles and seven-day log retention. Set the `WebOrigin` parameter to the SPA's HTTPS origin when deploying the full system. To validate the template with the [AWS SAM CLI](https://docs.aws.amazon.com/serverless-application-model/latest/developerguide/install-sam-cli.html), publish the project first and run:

```powershell
sam validate --lint --template-file infra/template.yaml --region us-east-1
```

The published folder is the template's `CodeUri`. SAM can package that directory during deployment. The actual AWS deployment, credentials, budget alerts and SPA hosting are part of the release phase.

For a local ZIP copy of the Lambda package, run the following after publishing.

```powershell
$publish = 'src/Sudoku.Api/bin/Release/net10.0/linux-x64/publish'
Compress-Archive -Path "$publish/*" -DestinationPath 'src/Sudoku.Api/bin/Release/net10.0/linux-x64/Sudoku.Api.zip' -Force
```

## Repository structure

| Directory | Purpose |
| --- | --- |
| [original/](original/) | Complete original Haskell project, including its [README](original/README.md). |
| [puzzles/](puzzles/) | Puzzle fixtures and the 244-puzzle pool for the revived solver. |
| [src/Sudoku.Core/](src/Sudoku.Core/) | Pure F# solver, puzzle validation and pool selection. |
| [src/Sudoku.Cli/](src/Sudoku.Cli/) | F# command-line interface. |
| [src/Sudoku.Api/](src/Sudoku.Api/) | Local HTTP API and Lambda entry point. |
| [tests/Sudoku.Tests/](tests/Sudoku.Tests/) | Automated solver, rule, pool, CLI and HTTP integration tests. |
| [web/](web/) | Planned browser SPA and camera recognition. |
| [infra/](infra/) | AWS SAM API infrastructure, event fixtures and Lambda emulator smoke test. |

The original project and its usage instructions are preserved together.
