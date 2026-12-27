#requires -Version 5.1
<#
.SYNOPSIS
Reports the versions of the project-local Windows build tools.
.DESCRIPTION
Run after the distribution and w64devkit -CheckOnly steps have verified
the installed files. This script works offline and never searches PATH.
#>
[CmdletBinding()]
param()

Set-StrictMode -Version 3.0
$ErrorActionPreference = 'Stop'
$repo = Split-Path -Parent $PSScriptRoot

function Test-ToolVersion {
    param(
        [string]$Path,
        [string]$Argument,
        [string]$Pattern,
        [string]$Expected
    )

    if (!(Test-Path -LiteralPath $Path -PathType Leaf)) {
        throw "Missing build tool at $Path."
    }
    $output = & $Path $Argument
    if ($LASTEXITCODE -ne 0) {
        throw "$Path $Argument failed with exit code $LASTEXITCODE."
    }
    $line = [string]($output | Select-Object -First 1)
    if ($line.Trim() -notmatch $Pattern) {
        throw "Unexpected version output from $Path. Received '$line'."
    }
    $version = $Matches[1]
    if ($Expected -and $version -ne $Expected) {
        throw "Expected $Path version $Expected but found $version."
    }
    [pscustomobject]@{ Name = Split-Path -Leaf $Path; Version = $version }
}

if ($env:OS -ne 'Windows_NT') {
    throw 'The w64devkit and NSIS executables require Windows.'
}

Import-Module (Join-Path $PSScriptRoot 'DistributionYaml.psm1') -Scope Local -Force
$parser = Import-DistributionYamlParser -CheckOnly
$distribution = Read-DistributionYaml -Path (Join-Path $repo 'installer/dependencies.yaml') -Offline
$toolchains = Read-DistributionYaml -Path (Join-Path $repo 'installer/toolchains.yaml') -Offline
$nsis = $distribution.dependencies.nsis
$kit = $toolchains.toolchains.w64devkit
if (!$kit.enabled -or 'x64' -notin $kit.packages.host) {
    throw 'Expected an enabled w64devkit package for the x64 host.'
}

$bin = Join-Path $repo "build/toolchains/w64devkit/$($kit.version)/x64/bin"
$makensis = Join-Path $repo "build/dependencies/nsis/$($nsis.version)/$($nsis.executable)"

[pscustomobject]@{ Name = $parser.Name; Version = $parser.Version.ToString() }
[pscustomobject]@{ Name = $kit.name; Version = $kit.version }

# GCC reports the compiler version. The other GNU tools have independent versions.
foreach ($name in 'gcc.exe', 'g++.exe', 'cpp.exe') {
    Test-ToolVersion (Join-Path $bin $name) '-dumpfullversion' '^(\d+(?:\.\d+)+)$' $kit.compilerVersion
}
Test-ToolVersion (Join-Path $bin 'gdb.exe') '--version' '^GNU gdb .*?(\d+(?:\.\d+)+)$'
Test-ToolVersion (Join-Path $bin 'windres.exe') '--version' '^GNU windres .*?(\d+(?:\.\d+)+)$'
Test-ToolVersion (Join-Path $bin 'mingw32-make.exe') '--version' '^GNU Make (\d+(?:\.\d+)+)$'
Test-ToolVersion (Join-Path $bin 'gprof.exe') '--version' '^GNU gprof .*?(\d+(?:\.\d+)+)$'
Test-ToolVersion $makensis '/VERSION' '^v(\d+(?:\.\d+)+)$' $nsis.version
