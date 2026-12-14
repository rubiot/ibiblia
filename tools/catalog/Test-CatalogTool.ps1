#requires -Version 7.0
# Offline smoke tests only. Never pass --execute or call provider discovery here.
[CmdletBinding()]
param(
    [string]$ToolDirectory = (Join-Path $PSScriptRoot '..\..\outputs\catalog-tool')
)
Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
$tool = Join-Path $ToolDirectory 'catalog_tool.exe'
$refresh = Join-Path $ToolDirectory 'Refresh-Catalog.ps1'
$fixtureDir = Join-Path $ToolDirectory ('test-' + [guid]::NewGuid().ToString('N'))
$null = New-Item -ItemType Directory -Path $fixtureDir
$source = Join-Path $fixtureDir 'synthetic.json'
$merged = Join-Path $fixtureDir 'copy.json'
$preview = Join-Path $fixtureDir 'preview.json'

function Assert-CatalogTest([bool]$Condition, [string]$Reason) {
    if (-not $Condition) { throw $Reason }
    Write-Output "PASS $Reason"
}
try {
    $row = [ordered]@{
        provider='OpenAI'; access='api'; model='gpt-6-luna'; mode='new'; effort='none'
        benchmark_version=1; prompt_version=1; evaluated_utc='2026-01-01T00:00:00.001Z'
        state='rejected'; points=0; calls=1; duration_ms=1001; median_ms=1001
        input_tokens=15; output_tokens=2; total_tokens=17; cached_tokens=0; cache_write_tokens=0
    }
    $catalog = @{schema=1; runs=@($row)}
    $catalog | ConvertTo-Json -Depth 5 | Set-Content -LiteralPath $source -Encoding utf8NoBOM
    $lines = @(& $tool merge $merged $source $source)
    Assert-CatalogTest ($LASTEXITCODE -eq 0 -and $lines -contains 'runs=1') 'Duplicate runs count once'
    $digest = (Get-FileHash -LiteralPath $merged).Hash
    $lines = @(& $tool run OpenAI gpt-6-luna $merged --rounds=1 --mode=new)
    Assert-CatalogTest ($LASTEXITCODE -eq 0 -and $lines[-1] -match '^planned_max_calls=0 ') 'Resume skips finished rounds'
    $lines = @(& $tool run OpenAI gpt-6-luna $merged --rounds=1 --mode=complete --effort=fast --retries=2)
    Assert-CatalogTest ($LASTEXITCODE -eq 0 -and $lines[-1] -match '^planned_max_calls=7 with_retries_limit=21 ') 'Other modes still run and retries count toward the limit'
    $lines = @(& $refresh -SourceCatalog $source -OutputFile $preview -Provider OpenAI -Rounds 1 -Effort fast)
    Assert-CatalogTest ($lines[-1] -match 'pending=1 max_generation_calls=17$' -and -not (Test-Path -LiteralPath $preview)) 'Batch preview stays offline and does not create a file'
    $lines = @(& $tool profiles $merged)
    Assert-CatalogTest ($LASTEXITCODE -eq 0 -and $lines -contains 'OpenAI new no_recommendation') 'Rejected models are not recommended'
    $row.input_tokens=16
    $row.total_tokens=18
    $catalog | ConvertTo-Json -Depth 5 | Set-Content -LiteralPath $source -Encoding utf8NoBOM
    $PSNativeCommandUseErrorActionPreference = $false
    & $tool merge $merged $source 2>$null
    Assert-CatalogTest ($LASTEXITCODE -ne 0 -and (Get-FileHash -LiteralPath $merged).Hash -eq $digest) 'Conflicts preserve the destination'
    & $tool run OpenAI gpt-6-luna $merged --max-calls=1 2>$null | Out-Null
    Assert-CatalogTest ($LASTEXITCODE -ne 0) 'Reject insufficient call budget'
    & $tool run OpenAI 'https://example.invalid' $merged 2>$null | Out-Null
    Assert-CatalogTest ($LASTEXITCODE -ne 0) 'Reject URLs as model identifiers'
} finally {
    foreach ($file in @($source, $merged, $preview)) {
        if (Test-Path -LiteralPath $file) { Remove-Item -LiteralPath $file }
    }
    [IO.Directory]::Delete($fixtureDir)
}
