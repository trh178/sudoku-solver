$ErrorActionPreference = 'Stop'

function Get-AwsCliPath {
    $command = Get-Command aws.exe -ErrorAction SilentlyContinue
    if ($command) { return $command.Source }

    $installed = Join-Path $env:LOCALAPPDATA 'Programs/Amazon/AWSCLIV2/aws.exe'
    if (Test-Path -LiteralPath $installed) { return $installed }
    throw 'AWS CLI v2 was not found. Install it or open a new PowerShell window.'
}

function Invoke-ReleaseAws {
    param(
        [Parameter(Mandatory)][string]$Profile,
        [Parameter(Mandatory)][string]$Region,
        [Parameter(Mandatory)][string[]]$Arguments
    )

    $aws = Get-AwsCliPath
    $result = & $aws @Arguments --profile $Profile --region $Region --no-cli-pager --output json
    if ($LASTEXITCODE -ne 0) { throw "AWS CLI failed: $($Arguments[0]) $($Arguments[1]) (exit $LASTEXITCODE)." }
    return ($result -join "`n")
}

function Assert-FreeAccountPlan {
    param([Parameter(Mandatory)]$Plan)

    if ($Plan.accountPlanType -ne 'FREE' -or $Plan.accountPlanStatus -ne 'ACTIVE') {
        throw 'The account is not on an active AWS Free account plan. Deployment stopped before creating resources.'
    }
    if ($Plan.accountPlanRemainingCredits.unit -ne 'USD' -or $Plan.accountPlanRemainingCredits.amount -le 0) {
        throw 'The AWS Free account plan has no remaining USD credits.'
    }
    if ([DateTimeOffset]::Parse($Plan.accountPlanExpirationDate) -le [DateTimeOffset]::UtcNow) {
        throw 'The AWS Free account plan has expired.'
    }
}

function Get-SudokuReservedConcurrency {
    param([Parameter(Mandatory)][int]$Unreserved, [int]$ExistingReservation = 0)

    # Lambda keeps 100 units unreserved. New accounts can have a smaller
    # regional quota, in which case no positive reservation is possible.
    if ($Unreserved + $ExistingReservation -ge 102) { return 2 }
    return -1
}

function Get-ReleaseStackOutputs {
    param([string]$Profile, [string]$Region, [string]$StackName)

    $stack = Invoke-ReleaseAws -Profile $Profile -Region $Region -Arguments @(
        'cloudformation', 'describe-stacks', '--stack-name', $StackName
    ) | ConvertFrom-Json
    $outputs = @{}
    foreach ($output in $stack.Stacks[0].Outputs) { $outputs[$output.OutputKey] = $output.OutputValue }
    return $outputs
}

function Assert-WebOrigin {
    param([Parameter(Mandatory)][string]$Origin)

    $uri = $null
    if (-not [Uri]::TryCreate($Origin, [UriKind]::Absolute, [ref]$uri) -or
        $uri.Scheme -ne 'https' -or $uri.UserInfo -or $uri.Query -or $uri.Fragment -or
        $Origin -cne $uri.GetLeftPart([UriPartial]::Authority)) {
        throw 'WebOrigin must be an HTTPS origin without a path, credentials, query, fragment, or trailing slash.'
    }
}

Export-ModuleMember -Function Get-AwsCliPath, Invoke-ReleaseAws, Assert-FreeAccountPlan, Get-SudokuReservedConcurrency, Get-ReleaseStackOutputs, Assert-WebOrigin
