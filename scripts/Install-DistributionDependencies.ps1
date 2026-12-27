#requires -Version 5.1
<#
.SYNOPSIS
Prepares the project-local YAML parser and, on Windows, the portable NSIS compiler.
.PARAMETER CheckOnly
Verify installed dependencies without downloading anything or creating directories.
.PARAMETER Offline
Use only the local parser and verified cached archives.
#>
[CmdletBinding()]
param([switch]$CheckOnly, [switch]$Offline)

Set-StrictMode -Version 3.0
$ErrorActionPreference = 'Stop'
$repo = Split-Path -Parent $PSScriptRoot
$build = Join-Path $repo 'build'
$receiptName = '.devcpp-install.json'

function Get-NsisInventory($Spec, [string]$Directory) {
    $files = @{}
    foreach ($relative in @($Spec.executable) + $Spec.requiredFiles) {
        $path = Join-Path $Directory $relative
        if (!(Test-Path -LiteralPath $path -PathType Leaf) -or (Get-Item -LiteralPath $path).Length -eq 0) {
            throw "Missing or empty NSIS file: $relative."
        }
        $files[$relative] = (Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash
    }
    return $files
}

function Install-Nsis($Spec, [string]$Destination) {
    $cache = Join-Path $build 'downloads/nsis'
    $archive = Get-ReleaseArchive $Spec $cache -Offline:$Offline
    $parent = Split-Path -Parent $Destination
    $work = Join-Path $parent ('.stage-' + [IO.Path]::GetRandomFileName())
    $candidate = Join-Path $work "nsis-$($Spec.version)"
    $previous = Join-Path $work 'previous'
    $installed = $false
    [IO.Directory]::CreateDirectory($work) | Out-Null
    try {
        Add-Type -AssemblyName System.IO.Compression.FileSystem
        [IO.Compression.ZipFile]::ExtractToDirectory($archive, $work)
        $receipt = @{ sha256 = $Spec.sha256; files = Get-NsisInventory $Spec $candidate }
        $receipt | ConvertTo-Json | Set-Content -LiteralPath (Join-Path $candidate $receiptName) -Encoding UTF8

        # Replace only a managed installation, after verifying the complete candidate.
        if (Test-Path -LiteralPath $Destination) {
            if (!(Test-Path -LiteralPath (Join-Path $Destination $receiptName) -PathType Leaf)) {
                throw "Refusing to replace an unmanaged directory at $Destination."
            }
            [IO.Directory]::Move($Destination, $previous)
        }
        try {
            [IO.Directory]::Move($candidate, $Destination)
            $installed = $true
        } catch {
            if (Test-Path -LiteralPath $previous) { [IO.Directory]::Move($previous, $Destination) }
            throw
        }
    } finally {
        $resolved = (Resolve-Path -LiteralPath $work).ProviderPath
        if ((Split-Path -Parent $resolved) -eq $parent -and
            (Split-Path -Leaf $resolved) -match '^\.stage-[a-z0-9]{8}\.[a-z0-9]{3}$' -and
            ($installed -or !(Test-Path -LiteralPath $previous))) {
            Remove-Item -LiteralPath $resolved -Recurse -Force
        } else {
            Write-Warning "Preserved staging directory for recovery at $work."
        }
    }
}

try {
    # A long-running shell can retain the helper from an earlier checkout.
    Import-Module (Join-Path $PSScriptRoot 'DistributionYaml.psm1') -Scope Local -Force
    $module = Import-DistributionYamlParser -CheckOnly:($CheckOnly -or $Offline)
    $convert = $module.ExportedCommands['ConvertFrom-Yaml']
    $probe = & $convert -Yaml 'executables: [gcc.exe, g++.exe]'
    if ($probe.executables[1] -ne 'g++.exe') { throw 'YAML parser self-test failed.' }
    Write-Host "[OK] $($module.Name) $($module.Version) in $($module.ModuleBase)"

    if ($env:OS -ne 'Windows_NT') {
        Write-Host '[SKIP] The portable NSIS compiler requires Windows.'
        exit 0
    }

    Import-Module (Join-Path $PSScriptRoot 'ToolchainArchives.psm1') -Scope Local
    $manifest = Join-Path $repo 'installer/dependencies.yaml'
    $config = Read-DistributionYaml -Path $manifest -Offline
    $spec = $config.dependencies.nsis
    if ($config.schemaVersion -ne 1 -or $spec.hostOS -cne 'windows' -or $spec.format -cne 'zip' -or
        $spec.version -isnot [string] -or $spec.version -notmatch '^\d+\.\d+(\.\d+)?$' -or
        $spec.executable -cne 'makensis.exe' -or
        $spec.requiredFiles -isnot [System.Collections.IList] -or !$spec.requiredFiles.Count) {
        throw "Invalid NSIS definition in $manifest."
    }
    Assert-ReleaseAsset $spec
    foreach ($file in $spec.requiredFiles) {
        if ($file -isnot [string] -or $file -notmatch '^[a-z0-9_-][a-z0-9_. -]*(/[a-z0-9_-][a-z0-9_. -]*)*$') {
            throw "Invalid NSIS file path '$file'."
        }
    }

    $dest = Join-Path $build "dependencies/nsis/$($spec.version)"
    try {
        $record = Join-Path $dest $receiptName
        if (!(Test-Path -LiteralPath $record -PathType Leaf)) {
            throw "Missing NSIS installation record at $record. Run scripts\Install-DistributionDependencies.ps1."
        }
        $receipt = Get-Content -LiteralPath $record -Raw | ConvertFrom-Json
        if ($receipt.sha256 -ne $spec.sha256) { throw 'NSIS archive pin has changed.' }
        $files = Get-NsisInventory $spec $dest
        foreach ($file in $files.Keys) {
            if ($receipt.files.$file -ne $files[$file]) { throw "Changed NSIS file: $file." }
        }
        Write-Host "[OK] NSIS $($spec.version) in $dest"
    } catch {
        if ($CheckOnly) { throw }
        Write-Verbose $_.Exception.Message
        Install-Nsis $spec $dest
        Write-Host "[Installed] NSIS $($spec.version) in $dest"
    }
} catch {
    Write-Warning $_.Exception.Message
    exit 1
}
exit 0
