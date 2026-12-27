#requires -Version 5.1

Set-StrictMode -Version 3.0

function Import-DistributionYamlParser {
    [CmdletBinding()]
    param([switch]$CheckOnly)

    $ErrorActionPreference = 'Stop'
    $version = '0.4.12'
    $cache = Join-Path (Split-Path -Parent $PSScriptRoot) 'build/dependencies'
    $moduleDir = Join-Path $cache "powershell-yaml/$version"
    $manifest = Join-Path $moduleDir 'powershell-yaml.psd1'

    if (!(Test-Path -LiteralPath $manifest -PathType Leaf)) {
        if ($CheckOnly) {
            throw "Missing $manifest. Run scripts\Install-DistributionDependencies.ps1."
        }

        [IO.Directory]::CreateDirectory($cache) | Out-Null
        Write-Verbose "Saving powershell-yaml $version from PSGallery to $cache"
        Save-Module -Name powershell-yaml -RequiredVersion $version -Repository PSGallery -LiteralPath $cache
    }

    # Import by absolute path so a user-installed module cannot override the pin.
    $module = Import-Module -Name $manifest -RequiredVersion $version -Scope Local -PassThru
    if ($module.ModuleBase -ne $moduleDir -or !$module.ExportedCommands.ContainsKey('ConvertFrom-Yaml')) {
        throw "Expected ConvertFrom-Yaml in $manifest."
    }
    return $module
}

function Read-DistributionYaml {
    <#
    .SYNOPSIS
    Reads a single UTF-8 YAML configuration, preparing the local parser on first use.
    #>
    [CmdletBinding()]
    param(
        [Parameter(Mandatory)][string]$Path,
        [switch]$Offline
    )

    $ErrorActionPreference = 'Stop'
    $yaml = Get-Content -LiteralPath $Path -Raw -Encoding UTF8
    $module = Import-DistributionYamlParser -CheckOnly:$Offline
    $convert = $module.ExportedCommands['ConvertFrom-Yaml']
    try {
        $config = & $convert -Yaml $yaml -AllDocuments
    } catch {
        throw "Cannot parse '$Path'. $($_.Exception.Message)"
    }
    if ($config -isnot [System.Collections.IDictionary]) {
        throw "Expected one YAML mapping in '$Path'."
    }
    return $config
}

Export-ModuleMember -Function Import-DistributionYamlParser, Read-DistributionYaml
