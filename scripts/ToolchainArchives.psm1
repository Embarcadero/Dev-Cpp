#requires -Version 5.1
# Download and unpack pinned release assets. Never launch a toolchain installer.
Set-StrictMode -Version 3.0
$ErrorActionPreference = 'Stop'

function Assert-ReleaseAsset($Asset) {
    if ($Asset.url -cnotmatch '^https://[^/?#\s]+/(?:[^?#\s]+/)?[a-zA-Z0-9][a-zA-Z0-9_.+-]*$' -or
        $Asset.sha256 -notmatch '^[0-9a-f]{64}$') {
        throw "Invalid HTTPS release URL or SHA-256 for '$($Asset.url)'."
    }
}

function Get-ReleaseArchive($Asset, [string]$Cache, [switch]$Offline) {
    Assert-ReleaseAsset $Asset
    $name = $Asset.url.Split('/')[-1]
    $path = Join-Path $Cache $name
    if (Test-Path -LiteralPath $path -PathType Leaf) {
        if ((Get-FileHash -LiteralPath $path -Algorithm SHA256).Hash -eq $Asset.sha256) {
            Write-Verbose "Verified cached $name"
            return $path
        }
        if ($Offline) { throw "SHA-256 mismatch for cached $path." }
        Write-Warning "Invalid cached $name. Downloading a replacement."
    }
    if ($Offline) { throw "Missing offline archive $path." }

    [IO.Directory]::CreateDirectory($Cache) | Out-Null
    $partial = Join-Path $Cache ([IO.Path]::GetRandomFileName())
    try {
        Write-Host "  Downloading $name"
        $ProgressPreference = 'SilentlyContinue'
        Invoke-WebRequest -UseBasicParsing -Uri $Asset.url -OutFile $partial
        if ((Get-FileHash -LiteralPath $partial -Algorithm SHA256).Hash -ne $Asset.sha256) {
            throw "SHA-256 mismatch for downloaded $name."
        }
        Move-Item -LiteralPath $partial -Destination $path -Force
    } finally {
        if (Test-Path -LiteralPath $partial) { Remove-Item -LiteralPath $partial -Force }
    }
    return $path
}

function Get-ArchiveReader($Config, [string]$Downloads, [string]$Workspace, [switch]$Offline) {
    $arch = [Runtime.InteropServices.RuntimeInformation]::OSArchitecture.ToString().ToLowerInvariant()
    if ($env:OS -eq 'Windows_NT') { $os = 'windows' }
    elseif ($IsLinux) { $os = 'linux' }
    elseif ($IsMacOS) { $os = 'macos' }
    else { throw 'Unsupported extraction platform.' }
    $platform = "$os-$arch"
    $asset = $Config.packages[$platform]
    if (!$asset) { throw "No 7-Zip release configured for $platform." }
    $archive = Get-ReleaseArchive $asset (Join-Path $Downloads '7zip') -Offline:$Offline

    # Extract a fresh reader from the verified cache. Windows ships bsdtar,
    # which can read the embedded 7z archive without running the .exe.
    $dir = Join-Path $Workspace '7zip'
    [IO.Directory]::CreateDirectory($dir) | Out-Null
    if ($os -eq 'windows') {
        $reader = Join-Path $dir '7z.exe'
        & tar -xf $archive -C $dir 7z.exe 7z.dll
    } else {
        $reader = Join-Path $dir '7zz'
        & tar -xf $archive -C $dir
    }
    if ($LASTEXITCODE -ne 0 -or !(Test-Path -LiteralPath $reader -PathType Leaf)) {
        throw "Could not unpack 7-Zip $($Config.version) with tar on $platform."
    }
    return $reader
}

function Assert-ArchivePaths([string[]]$Names) {
    # Treat both separators as significant, including when staging on Unix.
    $bad = $Names -match '(^[/\\]|:|(^|[/\\])\.\.([/\\]|$))'
    if ($bad) { throw "Unsafe archive path '$($bad[0])'." }
}

function Expand-TdmArchive([string]$Reader, [string]$Archive, $Package, [string]$Stage) {
    # The NSIS payload includes the ordered component manifest and all of
    # its tarballs. Ignore the download URLs and NSIS plugins completely.
    $parts = Join-Path $Stage 'components'
    & $Reader e -tNsis -y -bso0 "-o$parts" $Archive '-ir!*.tar.*' '-ir!inner-manifest-tdm64.txt'
    if ($LASTEXITCODE -ne 0) { throw "Failed to unpack the NSIS payload of $Archive." }
    [xml]$manifest = Get-Content -LiteralPath (Join-Path $parts 'inner-manifest-tdm64.txt') -Raw
    $root = Join-Path $Stage 'payload'
    [IO.Directory]::CreateDirectory($root) | Out-Null
    foreach ($component in $manifest.SelectNodes('//Archive')) {
        $name = ([uri]$component.path).Segments[-1]
        if ($name -notmatch '^[a-z0-9_+.-]+\.tar\.(xz|lzma)$') { throw "Invalid TDM component $name." }
        $file = Join-Path $parts $name
        if ($Package.Contains('componentHashes') -and $Package.componentHashes.Contains($name)) {
            if ((Get-FileHash -LiteralPath $file -Algorithm SHA256).Hash -ne $Package.componentHashes[$name]) {
                throw "SHA-256 mismatch for embedded $name."
            }
        } elseif ((Get-Item -LiteralPath $file).Length -ne [long]$component.arcsize) {
            throw "Unexpected size of $name."
        }
        $paths = & tar -tf $file
        if ($LASTEXITCODE -ne 0) { throw "Cannot read $name." }
        Assert-ArchivePaths $paths
        $details = & tar -tvf $file
        if ($LASTEXITCODE -ne 0 -or ($details -match '^[^-d]')) { throw "Unexpected entry type in $name." }
        & tar -xf $file -C $root
        if ($LASTEXITCODE -ne 0) { throw "Failed to extract $name." }
    }
    return $root
}

function Expand-ToolchainArchive([string]$Reader, [string]$Archive, $Package, [string]$Stage) {
    if ($Package.format -eq 'nsis-tar') { return Expand-TdmArchive $Reader $Archive $Package $Stage }

    $type = if ($Package.format -eq 'zip') { '-tzip' } else { '-t7z' }
    $listing = & $Reader l $type -ba -slt $Archive
    if ($LASTEXITCODE -ne 0) { throw "Cannot read $Archive." }
    if ($listing -match '^(Symbolic Link|Hard Link) = .|^Attributes = .* l[rwx-]') {
        throw "Link entries are not allowed in $Archive."
    }
    $paths = ($listing -cmatch '^Path = ') -creplace '^Path = ', ''
    Assert-ArchivePaths $paths
    & $Reader x $type -y -bso0 "-o$Stage" $Archive
    if ($LASTEXITCODE -ne 0) { throw "Failed to extract $Archive." }
    return Join-Path $Stage $Package.root
}

Export-ModuleMember -Function Assert-ReleaseAsset, Get-ReleaseArchive, Get-ArchiveReader, Expand-ToolchainArchive
