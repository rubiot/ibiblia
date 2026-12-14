#requires -Version 7.0
<#
.SYNOPSIS
Preview or repeat the provider/model pairs in a previously reviewed iBiblia catalog.
.EXAMPLE
.\Refresh-Catalog.ps1 -SourceCatalog .\iBiblia.evaluations.json -OutputFile .\new.json -Provider OpenAI
#>
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$SourceCatalog,
    [Parameter(Mandatory)][string]$OutputFile,
    [ValidateSet('OpenAI','Google','DeepSeek','ChatGPT')][string]$Provider,
    [string]$Model,
    [ValidateRange(1,1000)][int]$Rounds = 3,
    [ValidateSet('new','complete','both')][string]$Mode = 'both',
    [ValidateSet('fast','medium','maximum')][string]$Effort = 'medium',
    [ValidateRange(0,3)][int]$Retries = 0,
    [ValidateRange(0,60000)][int]$IntervalMS = 0,
    [ValidateRange(1,300)][int]$TimeoutSeconds = 60,
    [ValidateRange(0,2147483647)][int]$MaxCalls = 0,
    [switch]$Execute
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
$tool = Join-Path $PSScriptRoot 'catalog_tool.exe'
if (-not (Test-Path -LiteralPath $tool -PathType Leaf)) {
    $tool = Join-Path $PSScriptRoot '..\..\outputs\catalog-tool\catalog_tool.exe'
}
$source = (Resolve-Path -LiteralPath $SourceCatalog).ProviderPath
$target = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($OutputFile)
if ($target -eq $source) { throw 'Choose a separate output file for a new measurement series.' }
if (-not (Test-Path -LiteralPath (Split-Path -Parent $target) -PathType Container)) {
    throw 'Create the output directory first.'
}
& $tool check $source | Out-Null
if ($LASTEXITCODE -ne 0) { throw 'Invalid source catalog.' }

# Use the old catalog only to select targets. The output holds its own rounds.
$pairs = [Collections.Generic.HashSet[string]]::new([StringComparer]::Ordinal)
$jobs = [Collections.Generic.List[object]]::new()
$total = 0L
$catalog = Get-Content -LiteralPath $source -Raw | ConvertFrom-Json
foreach ($row in $catalog.runs) {
    if ($Provider -and $Provider -ne $row.provider) { continue }
    if ($Model -and $Model -cne $row.model) { continue }
    if (-not $pairs.Add("$($row.provider) $($row.model)")) { continue }
    $jobArgs = @('run', $row.provider, $row.model, $target, "--rounds=$Rounds",
        "--mode=$($Mode.ToLowerInvariant())", "--effort=$($Effort.ToLowerInvariant())",
        "--retries=$Retries", "--interval-ms=$IntervalMS", "--timeout-seconds=$TimeoutSeconds")
    $plan = @(& $tool @jobArgs)
    if ($LASTEXITCODE -ne 0) { throw 'Cannot prepare the comparison.' }
    $plan
    $limits = [regex]::Match($plan[-1], '^planned_max_calls=(\d+) with_retries_limit=(\d+)')
    if (-not $limits.Success) { throw 'Unexpected tool version.' }
    $cap = [int]$limits.Groups[2].Value
    if ($cap -eq 0) { continue }
    $total += $cap
    $jobs.Add(@{ Arguments=$jobArgs; Limit=$cap })
}
if ($pairs.Count -eq 0) { throw 'No matching models in the source catalog.' }
Write-Output "models=$($pairs.Count) pending=$($jobs.Count) max_generation_calls=$total"
if (-not $Execute) { return }
if ($total -gt $MaxCalls) { throw 'Preview the plan and supply -MaxCalls covering the run before executing.' }
foreach ($job in $jobs) {
    $jobArgs = $job.Arguments
    & $tool @jobArgs --execute "--max-calls=$($job.Limit)"
    if ($LASTEXITCODE -ne 0) { throw 'Comparison stopped. Re-run with the same settings to resume.' }
}
& $tool profiles $target
if ($LASTEXITCODE -ne 0) { throw 'Cannot read recommendations.' }
