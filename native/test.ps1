param([string]$Compiler = 'clang++')
$ErrorActionPreference = 'Stop'
$PSNativeCommandUseErrorActionPreference = $false # The live probe must fail compilation.
$compilerPath = (Get-Command $Compiler -CommandType Application -ErrorAction Stop).Source
$build = Join-Path ([IO.Path]::GetTempPath()) ('devcpp-' + [guid]::NewGuid())
$exe = Join-Path $build 'diagnostic_test.exe'
$probe = Join-Path $build 'broken file.cpp'
New-Item -ItemType Directory -Path $build | Out-Null
try {
    & $compilerPath -std=c++20 -Wall -Wextra -static "-I$PSScriptRoot/core" "$PSScriptRoot/core/diagnostic.cpp" "$PSScriptRoot/tests/diagnostic_test.cpp" -o $exe
    if ($LASTEXITCODE) { throw 'Test build failed' }
    & $exe
    if ($LASTEXITCODE) { throw 'Diagnostic tests failed' }
    Set-Content -LiteralPath $probe -Encoding Ascii -Value @('// Intentional failure', '#error migration_probe')
    $output = & $compilerPath -fsyntax-only -fno-color-diagnostics $probe 2>&1
    if (!$LASTEXITCODE) { throw 'Expected the probe to fail compilation' }
    $output | ForEach-Object { $_.ToString() } | & $exe $probe
    if ($LASTEXITCODE) { throw 'Live compiler check failed' }
} finally {
    Remove-Item -LiteralPath $exe,$probe -Force -ErrorAction SilentlyContinue
    Remove-Item -LiteralPath $build -ErrorAction SilentlyContinue
}
