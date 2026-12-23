param(
    [string]$Profile = 'th-main-profile',
    [string]$Region = 'us-east-2',
    [ValidatePattern('^[a-z][a-z0-9-]{0,40}$')][string]$StackName = 'sudoku-release',
    [Parameter(Mandatory)][ValidatePattern('^[^@\s]+@[^@\s]+\.[^@\s]+$')][string]$BudgetEmail,
    [string]$WebOrigin = 'https://toddhaldeman.com'
)

$ErrorActionPreference = 'Stop'
Import-Module (Join-Path $PSScriptRoot 'Release.psm1') -Force
Assert-WebOrigin $WebOrigin
$repository = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path
$bootstrapStack = "$StackName-bootstrap"

# A paid account must be an intentional future change, not an automatic upgrade.
$identity = Invoke-ReleaseAws $Profile $Region @('sts', 'get-caller-identity') | ConvertFrom-Json
$plan = Invoke-ReleaseAws $Profile 'us-east-1' @('freetier', 'get-account-plan-state') | ConvertFrom-Json
Assert-FreeAccountPlan $plan
if ($plan.accountId -ne $identity.Account) { throw 'The AWS account and Free Tier plan do not match.' }
Write-Host "Active AWS Free plan. Remaining credits: USD $($plan.accountPlanRemainingCredits.amount); expires $($plan.accountPlanExpirationDate)."

# Protect any separately deployed website from an accidental stack update.
$stacks = Invoke-ReleaseAws $Profile $Region @(
    'cloudformation', 'list-stacks', '--query', "StackSummaries[?StackName=='$StackName' && StackStatus!='DELETE_COMPLETE'].StackName"
) | ConvertFrom-Json
if ($StackName -in $stacks) {
    $existingOutputs = Get-ReleaseStackOutputs $Profile $Region $StackName
    if ($existingOutputs.WebBucketName -or $existingOutputs.DistributionId) {
        throw 'This stack already hosts a website. Migrate its hosting resources before applying the solver-only template.'
    }
}

$limits = Invoke-ReleaseAws $Profile $Region @('lambda', 'get-account-settings') | ConvertFrom-Json
$functionName = "$StackName-api"
$existing = Invoke-ReleaseAws $Profile $Region @(
    'lambda', 'list-functions', '--query', "Functions[?FunctionName=='$functionName'].FunctionName"
) | ConvertFrom-Json
$currentReservation = 0
if ($functionName -in $existing) {
    $functionConcurrency = Invoke-ReleaseAws $Profile $Region @(
        'lambda', 'get-function-concurrency', '--function-name', $functionName
    ) | ConvertFrom-Json
    $currentReservation = [int]$functionConcurrency.ReservedConcurrentExecutions
}
$reserved = Get-SudokuReservedConcurrency $limits.AccountLimit.UnreservedConcurrentExecutions $currentReservation
Write-Host "Lambda regional concurrency quota: $($limits.AccountLimit.ConcurrentExecutions); requested reservation: $reserved (-1 means unreserved)."

$project = Join-Path $repository 'src/Sudoku.Api/Sudoku.Api.fsproj'
dotnet publish $project --configuration Release --runtime linux-x64 --self-contained false -p:UseAppHost=false
if ($LASTEXITCODE -ne 0) { throw 'Lambda publish failed.' }

# The bootstrap creates the budget before uploading any deployment packages.
Invoke-ReleaseAws $Profile $Region @(
    'cloudformation', 'deploy', '--template-file', (Join-Path $PSScriptRoot 'bootstrap.yaml'),
    '--stack-name', $bootstrapStack, '--parameter-overrides', "BudgetEmail=$BudgetEmail",
    '--tags', 'Project=Sudoku', '--no-fail-on-empty-changeset'
) | Write-Host
$bootstrap = Get-ReleaseStackOutputs $Profile $Region $bootstrapStack
if (-not $bootstrap.PackageBucketName -or -not $bootstrap.BudgetName) { throw 'Bootstrap stack outputs are missing.' }

$temp = Join-Path ([IO.Path]::GetTempPath()) ('sudoku-release-' + [Guid]::NewGuid().ToString('N'))
$null = New-Item -ItemType Directory -Path $temp
try {
    $packaged = Join-Path $temp 'packaged.yaml'
    Invoke-ReleaseAws $Profile $Region @(
        'cloudformation', 'package', '--template-file', (Join-Path $PSScriptRoot 'template.yaml'),
        '--s3-bucket', $bootstrap.PackageBucketName, '--s3-prefix', 'lambda', '--output-template-file', $packaged
    ) | Write-Host
    Invoke-ReleaseAws $Profile $Region @(
        'cloudformation', 'deploy', '--template-file', $packaged, '--stack-name', $StackName,
        '--parameter-overrides', "ReservedConcurrency=$reserved", "WebOrigin=$WebOrigin", '--capabilities', 'CAPABILITY_IAM',
        '--tags', 'Project=Sudoku', '--no-fail-on-empty-changeset'
    ) | Write-Host

    $outputs = Get-ReleaseStackOutputs $Profile $Region $StackName
    if (-not $outputs.ApiUrl -or $outputs.WebOrigin -ne $WebOrigin) {
        throw 'Missing API URL or unexpected web origin in stack outputs.'
    }
    Write-Host "API: $($outputs.ApiUrl)"
    Write-Host "Allowed website origin: $($outputs.WebOrigin)"
    Write-Host "Budget: $($bootstrap.BudgetName)"
    & (Join-Path $PSScriptRoot 'Test-Deployed.ps1') -Profile $Profile -Region $Region -StackName $StackName
} finally {
    # Only delete files generated in this run's explicitly named temporary directory.
    $file = Join-Path $temp 'packaged.yaml'
    if (Test-Path -LiteralPath $file) { Remove-Item -LiteralPath $file -Force }
    Remove-Item -LiteralPath $temp
}
