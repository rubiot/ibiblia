#requires -Version 7.0
<#
.SYNOPSIS
Build the Win64 catalog utility with the runtime files from a local iBiblia release.
.EXAMPLE
.\tools\catalog\Build-CatalogTool.ps1 -RuntimeDirectory .\outputs\menu-ia\win64
#>
[CmdletBinding()]
param(
    [string]$RuntimeDirectory,
    [string]$LazarusDir = 'C:\Apps\lazarus'
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
$repository = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '..\..'))
. (Join-Path $repository 'scripts\Release-Helpers.ps1')
if (-not $RuntimeDirectory) { $RuntimeDirectory = $repository }
$runtime = (Resolve-Path -LiteralPath $RuntimeDirectory).ProviderPath
$compiler = Join-Path $LazarusDir 'lazbuild.exe'
$project = Join-Path $PSScriptRoot 'catalog_tool.lpi'
$destination = Join-Path $repository 'outputs\catalog-tool'
$exe = Join-Path $destination 'catalog_tool.exe'

# Check all runtime pins before replacing any files from an earlier build.
$lock = Get-Content -LiteralPath (Join-Path $repository 'release\dependencies.lock.json') -Raw |
    ConvertFrom-Json
$pins = @{}
foreach ($dependency in $lock.dependencies) {
    foreach ($file in $dependency.files) { $pins[$file.destination] = $file.sha256 }
}
$runtimeFiles = $lock.payload | Where-Object { $_.destination -match '\.(dll|pem)$' }
foreach ($file in $runtimeFiles) {
    $path = Join-ReleasePath $runtime $file.destination
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) {
        throw "Missing $path. Set -RuntimeDirectory to an extracted Windows x64 release."
    }
    Assert-ReleaseHash $path $pins[$file.destination]
}

New-Item -ItemType Directory -Path $destination -Force | Out-Null
& $compiler "--lazarusdir=$LazarusDir" --os=win64 --cpu=x86_64 $project
if ($LASTEXITCODE -ne 0) { throw "Catalog tool build failed ($LASTEXITCODE)." }
Assert-ReleaseX64PE $exe

foreach ($file in $runtimeFiles) {
    $path = Join-ReleasePath $runtime $file.destination
    $target = Join-ReleasePath $destination $file.destination
    if (-not (Test-Path -LiteralPath $target -PathType Leaf) -or
        (Get-FileHash -LiteralPath $target -Algorithm SHA256).Hash -ne $pins[$file.destination]) {
        Copy-Item -LiteralPath $path -Destination $target
    }
    Assert-ReleaseHash $target $pins[$file.destination]
}
# Keep the repository metadata current without overwriting any evaluation runs.
foreach ($file in $lock.payload) {
    if ($file.destination -notin @('lemmas.dat', 'iBiblia.overrides.json') -and
        $file.destination -notlike 'modelsdev/*') { continue }
    $path = Join-ReleasePath $repository $file.source
    $target = Join-ReleasePath $destination $file.destination
    New-Item -ItemType Directory -Path (Split-Path -Parent $target) -Force | Out-Null
    Copy-Item -LiteralPath $path -Destination $target
}
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'Refresh-Catalog.ps1') -Destination $destination
Write-Output $exe
