$ErrorActionPreference = 'Stop'
Import-Module (Join-Path $PSScriptRoot 'Release.psm1') -Force

function Assert-Equal($Actual, $Expected, $Description) {
    if ($Actual -ne $Expected) { throw "$Description expected '$Expected'; got '$Actual'." }
    Write-Host "PASS: $Description"
}

function Assert-Rejected($Plan, $Description) {
    try { Assert-FreeAccountPlan $Plan } catch { Write-Host "PASS: $Description"; return }
    throw "Expected rejection: $Description"
}

function New-TestPlan($Type = 'FREE', $Status = 'ACTIVE', $Credits = 100, $Days = 90) {
    return @{
        accountPlanType = $Type
        accountPlanStatus = $Status
        accountPlanRemainingCredits = @{ amount = $Credits; unit = 'USD' }
        accountPlanExpirationDate = [DateTimeOffset]::UtcNow.AddDays($Days).ToString('o')
    }
}

Assert-FreeAccountPlan (New-TestPlan)
Write-Host 'PASS: active Free account with credits is accepted'
Assert-Rejected (New-TestPlan -Type 'PAID') 'paid account is rejected before deployment'
Assert-Rejected (New-TestPlan -Status 'EXPIRED') 'inactive account is rejected'
Assert-Rejected (New-TestPlan -Credits 0) 'depleted credits are rejected'
Assert-Rejected (New-TestPlan -Days -1) 'expired plan is rejected'

Assert-Equal (Get-SudokuReservedConcurrency 10) -1 'new account concurrency quota uses unreserved pool'
Assert-Equal (Get-SudokuReservedConcurrency 101) -1 'insufficient unreserved quota avoids a reservation'
Assert-Equal (Get-SudokuReservedConcurrency 102) 2 'sufficient quota caps solver concurrency at two'
Assert-Equal (Get-SudokuReservedConcurrency 100 2) 2 'existing two-unit reservation can be retained'

Assert-WebOrigin 'https://toddhaldeman.com'
Write-Host 'PASS: personal site HTTPS origin is accepted'
Assert-WebOrigin 'https://example.com:8443'
Write-Host 'PASS: custom HTTPS origin with an explicit port is accepted'

foreach ($invalidOrigin in 'http://example.com', 'https://example.com/', 'https://example.com/apps/sudoku/',
    'https://example.com?foo=bar', 'https://example.com#fragment', 'https://user:password@example.com', '*') {
    $rejected = $false
    try { Assert-WebOrigin $invalidOrigin } catch { $rejected = $true }
    Assert-Equal $rejected $true "invalid CORS origin rejected ($invalidOrigin)"
}
