# Publishes the managed-runtime deployment files and invokes them using the
# AWS Lambda runtime interface emulator. Requires Docker Desktop and .NET 10.
$ErrorActionPreference = 'Stop'
$repository = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path
$project = Join-Path $repository 'src/Sudoku.Api/Sudoku.Api.fsproj'
$package = Join-Path $repository 'src/Sudoku.Api/bin/Release/net10.0/linux-x64/publish'

dotnet publish $project --configuration Release --runtime linux-x64 --self-contained false -p:UseAppHost=false
if ($LASTEXITCODE -ne 0) { throw 'Lambda publish failed.' }

$name = 'sudoku-api-test-' + [Guid]::NewGuid().ToString('N')
$image = 'public.ecr.aws/lambda/dotnet:10'
$container = docker run --rm --detach --name $name --platform linux/amd64 `
    --publish '127.0.0.1::8080' --memory 512m --cpus 0.30 `
    --mount "type=bind,source=$package,target=/var/task,readonly" `
    $image Sudoku.Api
if ($LASTEXITCODE -ne 0) { throw 'Could not start the Lambda emulator.' }

try {
    $address = docker port $container 8080/tcp
    if ($LASTEXITCODE -ne 0) { throw 'Could not determine the emulator port.' }
    $url = "http://$address/2015-03-31/functions/function/invocations"

    function Invoke-Lambda($event) {
        Invoke-RestMethod -Method Post -Uri $url -ContentType 'application/json' `
            -Body ($event | ConvertTo-Json -Depth 20 -Compress) -TimeoutSec 30
    }

    function Assert-Response($response, [int]$expectedStatus) {
        if ($response.statusCode -ne $expectedStatus) {
            throw "Expected API status $expectedStatus; got $($response | ConvertTo-Json -Compress -Depth 10)"
        }
        $response.body | ConvertFrom-Json
    }

    $solveEvent = Get-Content -Raw (Join-Path $PSScriptRoot 'events/solve.json') | ConvertFrom-Json
    $hintEvent = Get-Content -Raw (Join-Path $PSScriptRoot 'events/hint.json') | ConvertFrom-Json
    $generateEvent = Get-Content -Raw (Join-Path $PSScriptRoot 'events/generate.json') | ConvertFrom-Json
    $expectedSolution = (Get-Content (Join-Path $repository 'puzzles/sample-solutions/solution1')) -join ''

    # Wait for the published port without repeatedly invoking the function.
    $endpoint = [Uri]"http://$address"
    $ready = $false
    for ($attempt = 0; $attempt -lt 20; $attempt++) {
        $socket = [Net.Sockets.TcpClient]::new()
        try {
            $socket.Connect($endpoint.Host, $endpoint.Port)
            $ready = $true
            break
        } catch [Net.Sockets.SocketException] {
            Start-Sleep -Milliseconds 250
        } finally {
            $socket.Dispose()
        }
    }
    if (!$ready) { throw 'The Lambda emulator did not start listening.' }

    $timer = [Diagnostics.Stopwatch]::StartNew()
    $solved = Assert-Response (Invoke-Lambda $solveEvent) 200
    $timer.Stop()
    if ($solved.solution -ne $expectedSolution) { throw 'Lambda returned an incorrect sample solution.' }
    Write-Output "Lambda cold-start solve passed ($($timer.ElapsedMilliseconds) ms)."

    $hinted = Assert-Response (Invoke-Lambda $hintEvent) 200
    $expectedHint = '400260701680070090190004500820100040004602900050003028009300074040050036703018000'
    if ($hinted.puzzle -ne $expectedHint) { throw 'Lambda returned an incorrect next hint.' }
    $hintEvent.body = @{ puzzle = $hinted.puzzle } | ConvertTo-Json -Compress
    $nextHint = Assert-Response (Invoke-Lambda $hintEvent) 200
    if ($nextHint.puzzle -ne ('43' + $expectedHint.Substring(2))) { throw 'Lambda returned an incorrect successive hint.' }

    $hintEvent.body = @{ puzzle = ('0' * 81) } | ConvertTo-Json -Compress
    $noHint = Assert-Response (Invoke-Lambda $hintEvent) 422
    if ($noHint.error.code -ne 'no_hint_available') { throw 'Unexpected unavailable hint error.' }
    $hintEvent.body = @{ puzzle = $expectedSolution } | ConvertTo-Json -Compress
    $complete = Assert-Response (Invoke-Lambda $hintEvent) 422
    if ($complete.error.code -ne 'puzzle_already_solved') { throw 'Unexpected completed puzzle error.' }
    Write-Output 'Lambda hints and hint-specific errors passed.'

    $generated = Assert-Response (Invoke-Lambda $generateEvent) 200
    $puzzles = Get-Content (Join-Path $repository 'puzzles/puzzle-pool') | ForEach-Object { $_.Trim() }
    if ($generated.puzzle -notin $puzzles -or $generated.puzzle.Length -ne 81) {
        throw 'Lambda generated a puzzle outside the packaged pool.'
    }
    Write-Output 'Lambda generate passed.'

    $solveEvent.isBase64Encoded = $true
    $solveEvent.body = [Convert]::ToBase64String([Text.Encoding]::UTF8.GetBytes($solveEvent.body))
    $encoded = Assert-Response (Invoke-Lambda $solveEvent) 200
    if ($encoded.solution -ne $expectedSolution) { throw 'Lambda failed to decode a base64 request body.' }
    Write-Output 'Lambda base64 request passed.'

    $solveEvent.isBase64Encoded = $false
    $solveEvent.body = '{'
    $malformed = Assert-Response (Invoke-Lambda $solveEvent) 400
    if ($malformed.error.code -ne 'invalid_json') { throw 'Unexpected malformed JSON error.' }

    $solveEvent.body = @{ puzzle = ('123456780000000009' + ('0' * 63)) } | ConvertTo-Json -Compress
    $unsolvable = Assert-Response (Invoke-Lambda $solveEvent) 422
    if ($unsolvable.error.code -ne 'no_solution') { throw 'Unexpected unsolvable puzzle error.' }

    $solveEvent.body = (' ' * 2049)
    $large = Assert-Response (Invoke-Lambda $solveEvent) 413
    if ($large.error.code -ne 'payload_too_large') { throw 'Unexpected size limit error.' }
    Write-Output 'Lambda error responses passed.'

    $hardPuzzle = '100007090030020008009600500005300900010080002600004000300000010040000007007000300'
    $hardSolution = '162857493534129678789643521475312986913586742628794135356478219241935867897261354'
    $solveEvent.body = @{ puzzle = $hardPuzzle } | ConvertTo-Json -Compress
    $timer.Restart()
    $hard = Assert-Response (Invoke-Lambda $solveEvent) 200
    $timer.Stop()
    if ($hard.solution -ne $hardSolution) { throw 'Lambda failed to solve the hard search fixture.' }
    Write-Output "Lambda backtracking solve passed ($($timer.ElapsedMilliseconds) ms)."
} catch {
    docker logs $container
    throw
} finally {
    docker stop $container | Out-Null
}
