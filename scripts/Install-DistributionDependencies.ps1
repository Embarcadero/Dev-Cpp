#requires -Version 5.1
<#
.SYNOPSIS
Prepares the project-local YAML parser used by distribution scripts.
.PARAMETER CheckOnly
Verify the cached parser without downloading anything or creating directories.
#>
[CmdletBinding()]
param([switch]$CheckOnly)

$ErrorActionPreference = 'Stop'
try {
    Import-Module (Join-Path $PSScriptRoot 'DistributionYaml.psm1') -Scope Local
    $module = Import-DistributionYamlParser -CheckOnly:$CheckOnly
    $convert = $module.ExportedCommands['ConvertFrom-Yaml']
    $probe = & $convert -Yaml 'executables: [gcc.exe, g++.exe]'
    if ($probe.executables[1] -ne 'g++.exe') { throw 'YAML parser self-test failed.' }
    Write-Host "[OK] $($module.Name) $($module.Version) in $($module.ModuleBase)"
} catch {
    Write-Warning $_.Exception.Message
    exit 1
}
exit 0
