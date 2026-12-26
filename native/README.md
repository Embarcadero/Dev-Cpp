# Dev-C++ for Windows x64

This first C++20 desktop build edits one UTF-8 C++ file at a time. It uses
Windows controls and LLVM-MinGW. The executable starts without a compiler.
It has no project manager, debugger or interactive console yet.

## Run

Launch native/build/devcpp.exe. The initial document contains a small example.
Save it as a .cpp file, then use F7 to compile or F5 to compile and run.
The output pane shows compiler messages, program output and exit codes.
The editor selects the first recognized error line in the current file.

Use Ctrl+N, Ctrl+O and Ctrl+S for New, Open and Save. Saving uses UTF-8 and
Windows line endings. Open files up to 4 MiB. Build and Run save edits to disk.
Programs execute with your account permissions in the source directory.
Only run trusted code. Input is closed, output is shown after completion
(up to 256 KiB per process), and each process has a 60-second timeout.
The sample binary is temporary.

## Compiler

Download [LLVM-MinGW for Windows x64](https://github.com/mstorsjo/llvm-mingw/releases/tag/20261215)
and extract the llvm-mingw-20261215-ucrt-x86_64 archive into
%LOCALAPPDATA%\DevCppOpen\tools. For other locations, set DEVCPP_CXX to
the absolute path of bin\clang++.exe before starting the editor.

## Build from source

From the repository root in PowerShell 7 run

    ./native/build.ps1
    ./native/test.ps1 -Compiler "$env:LOCALAPPDATA\DevCppOpen\tools\llvm-mingw-20261215-ucrt-x86_64\bin\clang++.exe"

Both scripts accept -Compiler with the full path to clang++.exe.
The build script creates native/build/devcpp.exe and starts it with
--smoke-test. The hidden editor saves, builds and runs the sample, then
checks error selection on invalid source. The separate parser suite checks
diagnostic fixtures and live Clang output. GitHub Actions runs both before
publishing devcpp-windows-x64.
