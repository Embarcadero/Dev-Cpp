param(
    [string]$Compiler = $env:DEVCPP_CXX,
    [string]$OutputDir = (Join-Path $PSScriptRoot 'build')
)
$ErrorActionPreference = 'Stop'
if (!$Compiler) {
    $Compiler = Join-Path $env:LOCALAPPDATA 'DevCppOpen/tools/llvm-mingw-20261215-ucrt-x86_64/bin/clang++.exe'
    if (!(Test-Path -LiteralPath $Compiler)) { $Compiler = 'clang++' }
}
$cxx = (Get-Command $Compiler -CommandType Application -ErrorAction Stop).Source
$target = Join-Path $OutputDir 'devcpp.exe'
[IO.Directory]::CreateDirectory($OutputDir) | Out-Null
& $cxx -std=c++20 -O2 -Wall -Wextra -Werror -static -municode -mwindows -s -DNOMINMAX `
    "$PSScriptRoot/app.cpp" "$PSScriptRoot/runner.cpp" "$PSScriptRoot/core/diagnostic.cpp" -o $target -lcomdlg32 -lgdi32 -lole32
if ($LASTEXITCODE) { throw 'Dev-C++ build failed' }
Write-Host "Built $target"
$previous = $env:DEVCPP_CXX
try {
    $env:DEVCPP_CXX = $cxx
    $check = Start-Process -FilePath $target -ArgumentList '--smoke-test' -Wait -PassThru -WindowStyle Hidden
    if ($check.ExitCode) { throw "Smoke test failed ($($check.ExitCode))" }
    Write-Host 'Sample build, execution and error navigation passed.'
} finally {
    $env:DEVCPP_CXX = $previous
}
