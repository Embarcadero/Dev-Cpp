#requires -Version 5.1
<#
.SYNOPSIS
Install versioned compiler distributions under build/toolchains without running them.
.EXAMPLE
.\scripts\Install-Toolchains.ps1 -Toolchain w64devkit,winlibs
.EXAMPLE
.\scripts\Install-Toolchains.ps1 -All -Offline
.EXAMPLE
.\scripts\Install-Toolchains.ps1 -All -CheckOnly
#>
[CmdletBinding(SupportsShouldProcess, DefaultParameterSetName='List')]
param(
    [Parameter(ParameterSetName='List')][switch]$List,
    [Parameter(Mandatory, ParameterSetName='Selected')][string[]]$Toolchain,
    [Parameter(Mandatory, ParameterSetName='All')][switch]$All,
    [Parameter(ParameterSetName='Selected')][Parameter(ParameterSetName='All')][switch]$CheckOnly,
    [Parameter(ParameterSetName='Selected')][Parameter(ParameterSetName='All')][switch]$Force,
    [switch]$Offline
)

Set-StrictMode -Version 3.0
$ErrorActionPreference = 'Stop'
$repo = Split-Path -Parent $PSScriptRoot
$build = Join-Path $repo 'build'
$downloads = Join-Path $build 'downloads'
$installs = Join-Path $build 'toolchains'
$receiptName = '.devcpp-install.json'
$work = $null
$reader = $null

function Assert-Toolchain([string]$Id, $Spec) {
    if ($Id -cnotmatch '^[a-z0-9][a-z0-9-]*$' -or $Spec.version -cnotmatch '^[0-9][a-zA-Z0-9._-]*$' -or
        $Spec.enabled -isnot [bool] -or !$Spec.name -or !$Spec.compilerVersion -or
        !$Spec.hostOS -or !$Spec.targetOS -or !$Spec.packages.Count) {
        throw "Invalid toolchain definition for '$Id'."
    }
    if (!$config.requiredTools[$Spec.hostOS]) { throw "No required tools for $($Spec.hostOS)." }
    $hosts = @()
    foreach ($pkg in $Spec.packages) {
        Assert-ReleaseAsset $pkg
        if ($pkg.host -cnotmatch '^[a-z0-9_-]+$' -or $pkg.host -in $hosts -or !$pkg.targets.Count -or
            $pkg.format -notin 'zip','7z','7z-sfx','nsis-tar' -or
            ($pkg.format -ne 'nsis-tar' -and $pkg.root -cnotmatch '^[a-zA-Z0-9][a-zA-Z0-9._-]*$')) {
            throw "Invalid or duplicate package for '$Id'."
        }
        foreach ($file in (Get-RequiredFiles $Spec $pkg)) {
            if ($file -notmatch '^[a-z0-9_+.-]+(/[a-z0-9_+.-]+)*$' -or $file -match '(^|/)\.\.?(/|$)') {
                throw "Invalid required file '$file' for '$Id'."
            }
        }
        $hosts += $pkg.host
    }
}

function Get-RequiredFiles($Spec, $Package) {
    $config.requiredTools[$Spec.hostOS]
    $Package.requiredFiles
}

function Get-FileInventory($Spec, [string]$Directory) {
    $files = @{}
    foreach ($pkg in $Spec.packages) {
        foreach ($path in (Get-RequiredFiles $Spec $pkg)) {
            $relative = "$($pkg.host)/$path"
            $file = Join-Path $Directory $relative
            if (!(Test-Path -LiteralPath $file -PathType Leaf) -or (Get-Item -LiteralPath $file).Length -eq 0) {
                throw "Missing or empty $relative."
            }
            $files[$relative] = (Get-FileHash -LiteralPath $file -Algorithm SHA256).Hash
        }
    }
    return $files
}

function Get-InstallProblem($Spec, [string]$Directory) {
    if (!(Test-Path -LiteralPath $Directory -PathType Container)) { return 'Missing installation.' }
    try {
        $receipt = Get-Content -LiteralPath (Join-Path $Directory $receiptName) -Raw | ConvertFrom-Json
        foreach ($pkg in $Spec.packages) {
            if ($receipt.archives.($pkg.host) -ne $pkg.sha256) { return "Changed archive for $($pkg.host)." }
        }
        $files = Get-FileInventory $Spec $Directory
        foreach ($path in $files.Keys) {
            if ($receipt.files.$path -ne $files[$path]) { return "Changed $path." }
        }
    } catch {
        return $_.Exception.Message
    }
}

function Install-Distribution([string]$Id, $Spec, [string]$Destination) {
    $candidate = Join-Path $work "$Id-new"
    $previous = Join-Path $work "$Id-old"
    $cache = Join-Path $downloads $Id
    $archives = @{}
    [IO.Directory]::CreateDirectory($candidate) | Out-Null
    foreach ($pkg in $Spec.packages) {
        $archive = Get-ReleaseArchive $pkg $cache -Offline:$Offline
        $stage = Join-Path $work "$Id-$($pkg.host)"
        Write-Host "  Extracting $Id $($pkg.host) for $($pkg.targets -join ', ')"
        $payload = Expand-ToolchainArchive $reader $archive $pkg $stage
        [IO.Directory]::Move($payload, (Join-Path $candidate $pkg.host))
        $archives[$pkg.host] = $pkg.sha256
    }

    # Check both architectures before replacing any part of the current version.
    $receipt = @{ archives = $archives; files = Get-FileInventory $Spec $candidate }
    $receipt | ConvertTo-Json | Set-Content -LiteralPath (Join-Path $candidate $receiptName) -Encoding UTF8
    [IO.Directory]::CreateDirectory((Split-Path -Parent $Destination)) | Out-Null
    if (Test-Path -LiteralPath $Destination) {
        if (!(Test-Path -LiteralPath (Join-Path $Destination $receiptName) -PathType Leaf)) {
            throw "Refusing to replace an unmanaged directory at $Destination."
        }
        [IO.Directory]::Move($Destination, $previous)
    }
    try {
        [IO.Directory]::Move($candidate, $Destination)
    } catch {
        if (Test-Path -LiteralPath $previous) {
            [IO.Directory]::Move($previous, $Destination)
        }
        throw
    }
    if (Test-Path -LiteralPath $previous) {
        [IO.Directory]::Move($previous, (Join-Path $work "$Id-replaced"))
    }
}

$failed = 0
try {
    if ($Force -and $CheckOnly) { throw '-Force cannot be used with -CheckOnly.' }
    # A long-running shell can retain the helper from an earlier checkout.
    Import-Module (Join-Path $PSScriptRoot 'DistributionYaml.psm1') -Scope Local -Force
    Import-Module (Join-Path $PSScriptRoot 'ToolchainArchives.psm1') -Scope Local
    $manifest = Join-Path $repo 'installer/toolchains.yaml'
    # The YAML parser defines module-local aliases. Keep these out of the
    # preview and never bootstrap a missing module during a dry run.
    $preview = $WhatIfPreference
    try {
        $WhatIfPreference = $false
        $config = Read-DistributionYaml -Path $manifest -Offline:($Offline -or $CheckOnly -or $preview)
    } finally {
        $WhatIfPreference = $preview
    }
    $specs = $config.toolchains
    if ($config.schemaVersion -ne 1 -or !$specs.Count) { throw "Invalid or unsupported $manifest." }
    $names = @($specs.Keys | Sort-Object)
    foreach ($id in $names) { Assert-Toolchain $id $specs[$id] }

    if ($PSCmdlet.ParameterSetName -eq 'List') {
        foreach ($id in $names) {
            $spec = $specs[$id]
            $targets = ($spec.packages.targets | Sort-Object -Unique) -join ','
            $state = if ($spec.enabled) { 'enabled' } else { 'disabled' }
            Write-Host "$id $($spec.version)  $($spec.compiler) $($spec.compilerVersion)  $($spec.targetOS) $targets  $state"
        }
        Write-Host 'Select -Toolchain <name>[,<name>] or -All. Add -CheckOnly, -Offline, -Force or -WhatIf.'
        exit 0
    }

    $enabled = @($names | Where-Object { $specs[$_].enabled })
    if ($Toolchain) { $Toolchain = $Toolchain -split ',' }
    foreach ($requested in $Toolchain) {
        if ($requested -notin $enabled) { throw "Unknown or disabled toolchain '$requested'. Use -List." }
    }
    $selected = @($enabled | Where-Object { $All -or $_ -in $Toolchain })
    if (!$selected.Count) { throw 'No toolchains selected.' }

    foreach ($id in $selected) {
        $spec = $specs[$id]
        $dest = Join-Path $installs "$id/$($spec.version)"
        try {
            $problem = Get-InstallProblem $spec $dest
            if (!$problem -and !$Force) {
                Write-Host "[OK] $id $($spec.version) in $dest"
                continue
            }
            if ($CheckOnly) { throw $problem }
            if (!$PSCmdlet.ShouldProcess($dest, "Install $id $($spec.version)")) { continue }
            if (!$work) {
                $work = Join-Path $installs ('.stage-' + [IO.Path]::GetRandomFileName())
                [IO.Directory]::CreateDirectory($work) | Out-Null
            }
            if (!$reader) {
                $reader = Get-ArchiveReader $config.sevenZip $downloads $work -Offline:$Offline
            }
            Install-Distribution $id $spec $dest
            Write-Host "[Installed] $id $($spec.version) in $dest"
        } catch {
            Write-Warning "[$id] $($_.Exception.Message)"
            $failed++
        }
    }
    Write-Host "Selected $($selected.Count), failed $failed"
} catch {
    Write-Warning $_.Exception.Message
    $failed++
} finally {
    if ($work -and (Test-Path -LiteralPath $work)) {
        # Keep backups recoverable even if both replacement and rollback failed.
        $resolved = (Resolve-Path -LiteralPath $work).ProviderPath
        if ((Split-Path -Parent $resolved) -eq $installs -and
            (Split-Path -Leaf $resolved) -match '^\.stage-[a-z0-9]{8}\.[a-z0-9]{3}$' -and
            !(Get-ChildItem -LiteralPath $resolved -Directory -Filter '*-old')) {
            Remove-Item -LiteralPath $resolved -Recurse -Force
        } else {
            Write-Warning "Preserved staging directory for recovery at $work."
        }
    }
}
if ($failed) { exit 1 }
exit 0
