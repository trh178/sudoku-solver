param(
    [string]$Profile = 'th-main-profile',
    [string]$Region = 'us-east-2',
    [string]$StackName = 'sudoku-release'
)

$ErrorActionPreference = 'Stop'
Import-Module (Join-Path $PSScriptRoot 'Release.psm1') -Force
$repository = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path
$outputs = Get-ReleaseStackOutputs $Profile $Region $StackName
$apiUrl = $outputs.ApiUrl
if ($apiUrl -notmatch '^https://') { throw 'Expected an HTTPS API stack output.' }
$origin = $outputs.WebOrigin
Assert-WebOrigin $origin

function Assert-Status($response, [int]$expectedStatus) {
    if ($response.StatusCode -ne $expectedStatus) {
        throw "Expected HTTP $expectedStatus, received $($response.StatusCode)."
    }
}

foreach ($allowedOrigin in $origin, 'http://localhost:5173', 'http://127.0.0.1:5173') {
    $preflight = Invoke-WebRequest "$apiUrl/solve" -Method Options -Headers @{
        Origin = $allowedOrigin
        'Access-Control-Request-Method' = 'POST'
        'Access-Control-Request-Headers' = 'content-type'
    } -TimeoutSec 30 -SkipHttpErrorCheck
    if ($preflight.StatusCode -notin 200, 204 -or ($preflight.Headers['Access-Control-Allow-Origin'] -join ',') -ne $allowedOrigin) {
        throw "The CORS preflight did not allow $allowedOrigin."
    }
    Start-Sleep -Milliseconds 1100
}

$untrusted = Invoke-WebRequest "$apiUrl/solve" -Method Options -Headers @{
    Origin = 'https://example.invalid'
    'Access-Control-Request-Method' = 'POST'
    'Access-Control-Request-Headers' = 'content-type'
} -TimeoutSec 30 -SkipHttpErrorCheck
if ($untrusted.Headers['Access-Control-Allow-Origin']) {
    throw 'The API responded with a CORS allowance for an unconfigured origin.'
}

Start-Sleep -Milliseconds 1100
$headers = @{ Origin = $origin }
$puzzle = (Get-Content (Join-Path $repository 'puzzles/sample-puzzles/puzzle1')) -join ''
$expected = (Get-Content (Join-Path $repository 'puzzles/sample-solutions/solution1')) -join ''
$solved = Invoke-WebRequest "$apiUrl/solve" -Method Post -Headers $headers -ContentType 'application/json' `
    -Body (@{ puzzle = $puzzle } | ConvertTo-Json -Compress) -TimeoutSec 30 -SkipHttpErrorCheck
Assert-Status $solved 200
if (($solved.Content | ConvertFrom-Json).solution -ne $expected) { throw 'Deployed API returned an incorrect sample solution.' }
if (($solved.Headers['Access-Control-Allow-Origin'] -join ',') -ne $origin) { throw 'Expected the configured origin in the API CORS response.' }

Start-Sleep -Milliseconds 1100
$hinted = Invoke-WebRequest "$apiUrl/hint" -Method Post -Headers $headers -ContentType 'application/json' `
    -Body (@{ puzzle = $puzzle } | ConvertTo-Json -Compress) -TimeoutSec 30 -SkipHttpErrorCheck
Assert-Status $hinted 200
$expectedHint = '400260701680070090190004500820100040004602900050003028009300074040050036703018000'
if (($hinted.Content | ConvertFrom-Json).puzzle -ne $expectedHint) { throw 'Deployed API returned an incorrect hint.' }
if (($hinted.Headers['Access-Control-Allow-Origin'] -join ',') -ne $origin) { throw 'Expected the configured origin in the hint CORS response.' }

Start-Sleep -Milliseconds 1100
$generated = Invoke-WebRequest "$apiUrl/generate" -Headers $headers -TimeoutSec 30 -SkipHttpErrorCheck
Assert-Status $generated 200
$pool = Get-Content (Join-Path $repository 'puzzles/puzzle-pool') | ForEach-Object { $_.Trim() }
if (($generated.Content | ConvertFrom-Json).puzzle -notin $pool) { throw 'Generated puzzle does not match the bundled pool.' }

Start-Sleep -Milliseconds 1100
$invalid = Invoke-WebRequest "$apiUrl/solve" -Method Post -Headers $headers -ContentType 'application/json' `
    -Body '{' -TimeoutSec 30 -SkipHttpErrorCheck
Assert-Status $invalid 400
if (($invalid.Content | ConvertFrom-Json).error.code -ne 'invalid_json') { throw 'Incorrect invalid JSON error.' }

Write-Host 'Deployed API CORS (personal site and loopback origins; untrusted origin denied), known solution, deductive hint, random puzzle, and error response passed.'
