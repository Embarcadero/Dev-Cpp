#requires -Version 5.1
<#
.SYNOPSIS
Checks or prepares VCL styles and compiled resources for Source\devcpp.dproj.
.PARAMETER CheckOnly
Report missing styles and missing or stale resources without changing anything.
.PARAMETER AcceptLicenses
Accept the GetIt licenses for the missing packages listed below and install them.
Without this switch only local resources are compiled.
.PARAMETER BdsRoot
RAD Studio installation directory containing bin. Defaults to BDS or the newest
registered Delphi installation with the Win32 compiler.
.PARAMETER BdsCommonDir
Shared RAD Studio directory containing Styles. Defaults to the selected
installation's BDSCOMMONDIR.
#>
[CmdletBinding()]
param(
    [switch]$CheckOnly,
    [switch]$AcceptLicenses,
    [string]$BdsRoot,
    [string]$BdsCommonDir
)

Set-StrictMode -Version 3.0
$ErrorActionPreference = 'Stop'
$source = Join-Path (Split-Path -Parent $PSScriptRoot) 'Source'

# Only these VCL packages may be installed. Other styles ship with Delphi.
$packages = @{
    'Calypso.vsf'             = 'VCLStyle-Calypso'
    'FlatUILight.vsf'         = 'VCLStyle-FlatUILight'
    'Windows10BlackPearl.vsf' = 'VCLStyle-Windows10BlackPearl'
    'Windows10BlueWhale.vsf'  = 'VCLStyle-Windows10BlueWhale'
}

function Find-DelphiRoot {
    if ($env:BDS -and (Test-Path -LiteralPath "$env:BDS\bin\dcc32.exe" -PathType Leaf)) {
        return $env:BDS
    }

    $keys = 'HKLM:\SOFTWARE\WOW6432Node\Embarcadero\BDS', 'HKLM:\SOFTWARE\Embarcadero\BDS'
    $versions = Get-ChildItem -Path $keys -ErrorAction SilentlyContinue |
        Where-Object { $_.PSChildName -match '^\d+\.\d+$' } |
        Sort-Object { [version]$_.PSChildName } -Descending
    foreach ($key in $versions) {
        $root = $key.GetValue('RootDir')
        if ($root -and (Test-Path -LiteralPath "$root\bin\dcc32.exe" -PathType Leaf)) {
            return $root
        }
    }
    throw 'Delphi was not found. Specify -BdsRoot or start a RAD Studio command prompt.'
}

function Get-ProjectStyles {
    [xml]$project = Get-Content -LiteralPath "$source\devcpp.dproj" -Raw
    $nodes = $project.SelectNodes("//*[local-name()='Custom_Styles']")
    if (!$nodes.Count) { throw 'Missing Custom_Styles in devcpp.dproj.' }

    foreach ($node in $nodes) {
        foreach ($entry in $node.InnerText.Split(';')) {
            if (!$entry.Trim()) { continue }
            $fields = $entry.Trim().Trim('"').Split('|')
            if ($fields.Count -ne 3 -or $fields[1] -ne 'VCLSTYLE' -or
                $fields[2] -notmatch '^\$\(BDSCOMMONDIR\)\\Styles\\([^\\/:]+\.vsf)$') {
                throw "Unexpected Custom_Styles entry '$entry'."
            }
            $Matches[1]
        }
    }
}

function Test-VclStyle([string]$Path) {
    if (!(Test-Path -LiteralPath $Path -PathType Leaf)) { return $false }
    $stream = [IO.File]::OpenRead($Path)
    try {
        $header = New-Object byte[] 10
        return $stream.Length -gt 13 -and
            $stream.Read($header, 0, $header.Length) -eq $header.Length -and
            [Text.Encoding]::ASCII.GetString($header) -ceq 'VCL_STYLE '
    } finally {
        $stream.Dispose()
    }
}

function Install-VclStyle([string]$Package) {
    # GetIt 7 can crash when its output is piped. Inherit the console and
    # configure only the child process, without changing the user's shell.
    $start = New-Object System.Diagnostics.ProcessStartInfo
    $start.FileName = "$BdsRoot\bin\GetItCmd.exe"
    if (!(Test-Path -LiteralPath $start.FileName -PathType Leaf)) {
        throw "GetItCmd.exe is missing. Install $Package in Delphi's GetIt Package Manager."
    }
    $start.WorkingDirectory = "$BdsRoot\bin"
    $start.Arguments = "-i=$Package -ae"
    $start.UseShellExecute = $false
    $start.EnvironmentVariables['BDS'] = $BdsRoot
    $start.EnvironmentVariables['BDSCOMMONDIR'] = $BdsCommonDir
    $process = [Diagnostics.Process]::Start($start)
    try {
        $process.WaitForExit()
        if ($process.ExitCode -ne 0) { throw "GetIt failed for $Package (exit $($process.ExitCode))." }
    } finally {
        $process.Dispose()
    }
}

function Update-Resource([string]$RelativePath) {
    $rc = Get-Item -LiteralPath "$source\$RelativePath"
    $output = [IO.Path]::ChangeExtension($rc.FullName, '.res')
    $latest = $rc.LastWriteTimeUtc
    # Include external assets referenced by these three resource scripts.
    foreach ($line in Get-Content -LiteralPath $rc.FullName) {
        if ($line -match '^\s*\S+\s+(?:ICON|RT_MANIFEST|lng|RCDATA)\s+(.+?)\s*$') {
            $asset = Get-Item -LiteralPath (Join-Path $rc.DirectoryName $Matches[1].Trim('"'))
            if ($asset.LastWriteTimeUtc -gt $latest) { $latest = $asset.LastWriteTimeUtc }
        }
    }
    if (Test-Path -LiteralPath $output -PathType Leaf) {
        $existing = Get-Item -LiteralPath $output
        if ($existing.Length -gt 32 -and $existing.LastWriteTimeUtc -ge $latest) {
            Write-Host "[OK] $output"
            return
        }
    }
    if ($CheckOnly) { throw "Missing, empty or outdated resource $output" }

    # BRCC32 expects paths relative to the RC file. A successful exit can
    # still leave a 32-byte empty resource, especially under long paths.
    $tempName = [IO.Path]::ChangeExtension([IO.Path]::GetRandomFileName(), '.res')
    $tempFile = Join-Path $rc.DirectoryName $tempName
    Push-Location -LiteralPath $rc.DirectoryName
    try {
        & "$BdsRoot\bin\brcc32.exe" "-fo$tempName" $rc.Name
        if ($LASTEXITCODE -ne 0) { throw "brcc32 failed for $RelativePath (exit $LASTEXITCODE)." }
        if (!(Test-Path -LiteralPath $tempFile -PathType Leaf) -or
            (Get-Item -LiteralPath $tempFile).Length -le 32) {
            throw "Empty output for $RelativePath. Try a shorter checkout path."
        }
        Copy-Item -LiteralPath $tempFile -Destination $output -Force
        Write-Host "[BUILT] $output"
    } finally {
        Pop-Location
        if (Test-Path -LiteralPath $tempFile) { Remove-Item -LiteralPath $tempFile }
    }
}

try {
    if (!$BdsRoot) { $BdsRoot = Find-DelphiRoot }
    $BdsRoot = (Get-Item -LiteralPath $BdsRoot).FullName.TrimEnd('\')
    if (!(Test-Path -LiteralPath "$BdsRoot\bin\dcc32.exe" -PathType Leaf)) {
        throw "Win32 Delphi compiler not found under $BdsRoot."
    }
    if (!$BdsCommonDir -and $env:BDS -and $env:BDS.TrimEnd('\') -eq $BdsRoot) {
        $BdsCommonDir = $env:BDSCOMMONDIR
    }
    if (!$BdsCommonDir) {
        $vars = Get-Content -LiteralPath "$BdsRoot\bin\rsvars.bat" -Raw
        if ($vars -notmatch '(?im)^\s*@?SET\s+BDSCOMMONDIR=([^\r\n]+)') {
            throw 'Cannot locate shared Delphi files. Specify -BdsCommonDir.'
        }
        $BdsCommonDir = [Environment]::ExpandEnvironmentVariables($Matches[1].Trim().Trim('"'))
    }
    $BdsCommonDir = (Get-Item -LiteralPath $BdsCommonDir).FullName
    $styles = @(Get-ProjectStyles | Sort-Object -Unique)
    if (!$styles.Count) { throw 'No VCL styles found in devcpp.dproj.' }
    $ide = Get-Item -LiteralPath "$BdsRoot\bin\bds.exe" -ErrorAction SilentlyContinue
    if ($ide) { Write-Host "RAD Studio version   $($ide.VersionInfo.ProductVersion)" }
    Write-Host "Delphi installation  $BdsRoot"
    Write-Host "VCL styles           $BdsCommonDir\Styles"
} catch {
    Write-Warning $_.Exception.Message
    exit 2
}

$failures = 0
foreach ($file in $styles) {
    try {
        $path = Join-Path $BdsCommonDir "Styles\$file"
        if (Test-VclStyle $path) {
            Write-Host "[OK] $file"
            continue
        }
        $package = $packages[$file]
        if (!$package) { throw "Missing or invalid $file. Check your Delphi installation." }
        if ($CheckOnly -or !$AcceptLicenses) {
            throw "Missing or invalid $file. Install $package in GetIt or run with -AcceptLicenses."
        }
        Write-Host "[INSTALL] $package"
        Install-VclStyle $package
        if (!(Test-VclStyle $path)) { throw "GetIt finished but $path is missing or invalid." }
        Write-Host "[INSTALLED] $file"
    } catch {
        Write-Warning $_.Exception.Message
        $failures++
    }
}

foreach ($rcFile in 'DefaultFiles.rc', 'Icons.rc', 'VCL\vcl-styles-utils\Common\AwesomeFont.RC') {
    try {
        Update-Resource $rcFile
    } catch {
        Write-Warning $_.Exception.Message
        $failures++
    }
}

if ($failures) {
    Write-Warning "Unresolved dependencies: $failures"
    exit 1
}
Write-Host "Ready: $($styles.Count) VCL styles and 3 resources."
exit 0
