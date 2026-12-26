# Dev-C++ native core

This is the first standalone C++20 component of the migration. It has no Delphi,
VCL or GUI dependency. The existing IDE still uses its Pascal implementation.

## Test on Windows

Use PowerShell 7 and LLVM-MinGW with clang++ on PATH, or pass the path to
clang++.exe with `-Compiler`. From the repository root run

```powershell
./native/test.ps1
```

The script builds in a temporary directory and runs the fixtures. It then
compiles an intentionally broken file and checks that the parser recognizes
the compiler's actual error, including its location. No IDE installation is required.

## Compiler output

[parse_diagnostic](core/diagnostic.hpp) extracts file, line, column, severity
and message from one plain-text line. It covers common GCC and Clang messages,
include traces and the windres.exe prefix handled by
[TCompiler.ProcessOutput](../Source/Compiler.pas). Disable color in compiler output.
Keep the original build log, including lines that return no diagnostic.
Error counts, localization and UI formatting belong to the caller.

The tests cover a subset of legacy behavior. They do not establish parity
with a running Delphi build. The next integration point is a build runner
that captures stdout and stderr and feeds complete lines to the parser.
