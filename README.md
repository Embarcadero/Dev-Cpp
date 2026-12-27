# Embarcadero Dev-C++
A fast, portable, simple, and free C/C++ IDE. Dev C++ has been downloaded over 67,796,885 times since 2000.

Embarcadero Dev-C++ is a new and improved fork (sponsored by Embarcadero) of Bloodshed Dev-C++ and Orwell Dev-C++. It is a full-featured Integrated Development Environment (IDE) and code editor for the C/C++ programming language. It uses Mingw port of GCC (GNU Compiler Collection) as its compiler. Embarcadero Dev-C++ can also be used in combination with Cygwin or any other GCC based compiler. Embarcadero Dev-C++ is built using the latest version of Embarcadero Delphi. Embarcadero Dev-C++ has a low memory footprint because it is a native Windows application and does not use Electron.

Dev-C++ 7.x is in development. [Earlier releases are available from Embarcadero](https://github.com/Embarcadero/Dev-Cpp/releases).

Keystone Features:
 - C++17/C++20 (partial) support.
 - Unicode support.
 - Parallel Compilation support.
 - Windows 7/8/10 support.

Main Features include:

- TDM-GCC 9.2.0 32/64bit
- Support GCC-based compilers
- Integrated debugging (using GDB)
- GPROF profiling
- Project Manager
- Customizable syntax highlighting editor
- Class Browser
- Code Completion
- Code Insight
- Function listing
- AStyle code formatting support
- GPROF Profiling support
- Quickly create Windows, console, static libraries and DLLs
- Support of templates for creating your own project types
- Makefile creation
- Edit and compile Resource files
- Tool Manager
- Devpak IDE extensions
- Print support
- Find and replace facilities
- CVS support

Supported Operating System:

- Windows 7
- Windows 8.1
- Windows 10

## Building from source

To build the Dev-C++ IDE, use Delphi 10.4 or later with Win32 support. From the repository root, run these commands in Windows PowerShell 5.1 or PowerShell 7.

```powershell
# Check dependencies without changing any files.
.\scripts\Install-Dependencies.ps1 -CheckOnly

# Compile missing or outdated resources locally.
.\scripts\Install-Dependencies.ps1
```

If the script reports missing VCL styles, install them in Delphi's GetIt Package Manager. To let the script install the missing packages and accept their licenses on your behalf, review the licenses first, then run this command in a console.

```powershell
.\scripts\Install-Dependencies.ps1 -AcceptLicenses
```

Run the script again with `-CheckOnly`. Once it reports that all dependencies are ready, open [Source/devcpp.dproj](Source/devcpp.dproj) in Delphi, select **Win32** and **Release**, and build the project. See the [build guide](Source/README.txt) for the package list, form designer setup, and GetIt troubleshooting.

## Distribution tooling

Run [Install-DistributionDependencies.ps1](scripts/Install-DistributionDependencies.ps1)
from the repository root to prepare the local YAML parser and, on Windows, the portable
NSIS compiler. Neither dependency is needed to build the IDE in Delphi.

```powershell
# Install missing dependencies or repair a managed NSIS installation.
.\scripts\Install-DistributionDependencies.ps1

# Check installed files without downloading or writing anything.
.\scripts\Install-DistributionDependencies.ps1 -CheckOnly

# Install from the cached ZIP with the local YAML parser already available.
.\scripts\Install-DistributionDependencies.ps1 -Offline
```

On Windows, [dependencies.yaml](installer/dependencies.yaml) pins NSIS 3.13 and its
SHA-256. The script verifies the ZIP under `build/downloads/nsis/` before extracting
it to `build/dependencies/nsis/3.13/`. It checks the compiler, required includes,
Unicode plugins and installer stub against an installation record. A failed check
or installation returns exit code 1. The script leaves the system PATH unchanged.

To check the local compiler version on Windows, run
`.\build\dependencies\nsis\3.13\makensis.exe /VERSION`.

Scripts that only need YAML can import [DistributionYaml.psm1](scripts/DistributionYaml.psm1)
and call `Read-DistributionYaml -Path <file>` with a UTF-8 file containing one YAML mapping.
On first use, PowerShellGet saves the pinned version of `powershell-yaml` from PSGallery
under `build/dependencies/`. If Windows PowerShell 5.1 prompts for a NuGet provider,
you can prepare the cache with PowerShell 7 and use it from either shell.

### Installing compiler toolchains

The optional [toolchain installer](scripts/Install-Toolchains.ps1) prepares local compiler
distributions for packaging. Building the IDE in Delphi does not require this step.
Run the following commands from the repository root.

```powershell
# List the pinned versions or preview an installation.
./scripts/Install-Toolchains.ps1 -List
./scripts/Install-Toolchains.ps1 -All -WhatIf

# Install a selection, or install all enabled distributions.
./scripts/Install-Toolchains.ps1 -Toolchain w64devkit,winlibs
./scripts/Install-Toolchains.ps1 -All

# Verify installed files without downloading or modifying anything.
./scripts/Install-Toolchains.ps1 -All -CheckOnly
```

[toolchains.yaml](installer/toolchains.yaml) pins w64devkit, WinLibs, MinGW-Builds and TDM-GCC.
The installer checks SHA-256 before extraction and stages each distribution under
`build/toolchains/<id>/<version>/<host>/`. The host identifies the architecture of the
compiler executable. Both w64devkit and TDM-GCC can target x86 and x64 from one installation.
WinLibs and MinGW-Builds have a separate installation for each architecture.

Use `-Offline` to reuse the YAML parser and archives cached under `build/`. Add `-Force` to
reinstall an existing version. The installer replaces a managed version only after checking
all its packages. It leaves the system PATH unchanged. A failed check or installation returns
exit code 1. Verification checks installation records and hashes of required files without
running the compilers.

For cross-platform packaging, the script selects 7-Zip for the machine unpacking the files.
Use Windows PowerShell 5.1 or PowerShell 7 on Windows with the system `tar.exe` (bsdtar).
PowerShell 7 on Linux and macOS has extraction packages configured for x64 and ARM64 and
requires `tar` with XZ and LZMA support. All compiler packages currently target Windows.

# Dev C++ Release Notes

## Version 7.x (unreleased)

### Added

- The [PowerShell dependency script](scripts/Install-Dependencies.ps1) detects Delphi, checks the project's VCL styles, and compiles resources with the Borland Resource Compiler (`brcc32.exe`). Use `-CheckOnly` for a read-only check.

### Changed

- **Light** replaces **Material Patterns Blue**. Existing users who selected the old style automatically get Light. All other saved style selections keep their original indexes.
- The first-run wizard and the Appearance tab both show the new Light preview.
- Dev-C++ falls back to **Windows Classic** when the saved style is unavailable or its index is invalid.

### Removed

- The build no longer requires the Material Patterns Blue package from GetIt. Delphi includes `Light.vsf`.

## Previous releases

Version 6.3 - 30 January 2021

 - Added: Parallel compilation enabled by default for release builds through MAKE Jobs.
 - Added: 3 Buttons for setting up custom shell command line tabs.
 - Updated: Code completion and menues for dark themes.
 - Updated: CTRL-TAB editor tab selection wrapping.
 - Fixed: Make clean file deletion issue.
 - Fixed: Status bar not showing all text.
 - Fixed: Debug/CPU Window hex column issue.
 - Fixed: Closing tabs in editor side by side view.

Version 6.2 - 13 November 2020

 - Added: 5 new UI styles. Windows 10 Black Pearl, Glossy, Calypso, Flat UI Light, Material Patterns Blue
 - Added: Default encoding for new documents option.
 - Added: New setting to enable and disable font ligature support.
 - Updated: Welcome screen hotkey backgrounds.
 - Updated: Allow multiple instances of Dev-C++ to run simaltaniously.
 - Fixed: Error on AStyle Formatting Config Form
 - Fixed: Double clicking text now selects the current line.
 - Fixed: Auto Indent to {} and : now works correctly.
 - Fixed: CTRL-Y will not delete the current line if there is nothing left to redo.
 - Fixed: Buggy behaviour when highlighting matching braces.

Version 6.1 - 2 November 2020

 - Updated: C++ keyword highlighting. Added some C++20 keywords.
 - Updated: Font ligature support.
 - Updated: SVGIconImageList dependency
 - Updated: SynEdit dependency.
 - Updated: Text file loading and saving dialogs with Encodings.
 - Added: Visual Studio Dark theme.
 - Fixed: Automatic Tab widths.
 - Fixed: Launching help from directory with spaces.
 - Fixed: Welcome screen issue when canceling closing.
 - Fixed: Shortcuts Form dark styling.
 - Fixed: Crash in Issue #26.

# Screenshot:

![Dev C++ Screenshot](https://raw.githubusercontent.com/Embarcadero/Dev-Cpp/master/Source/Images/screenshot800x600.png)

# Bundled Compiler

tdm-gcc: GCC compiler, Windows-friendly.
<https://jmeubank.github.io/tdm-gcc/>

# Third Party Libraries

"Artistic Style is a source code indenter, formatter, and beautifier for the C, C++, C++/CLI, Objective‑C, C# and Java programming languages."
<http://astyle.sourceforge.net/>

"SynEdit is a syntax highlighting edit control, not based on the Windows common controls. SynEdit is compatible with both Delphi and C++ Builder."
<https://github.com/TurboPack/SynEdit>

"FastMM is a fast replacement memory manager for Embarcadero Delphi applications that scales well across multiple threads and CPU cores."
<https://github.com/pleriche/FastMM5>

"VCL Styles Utils is a Delphi library which extend the RAD Studio VCL Styles."
<https://github.com/RRUZ/vcl-styles-utils>

"DDetours is a library allowing you to hook Delphi and Windows API functions."
<https://github.com/MahdiSafsafi/DDetours>

"Components to simplify use of SVG images (resize, fixedcolor, grayscale...). "
<https://github.com/EtheaDev/SVGIconImageList>

"Abbrevia is a compression toolkit for Delphi and C++Builder."
https://github.com/TurboPack/Abbrevia

"Monokai Theme"
<https://github.com/rbardini/devcpp-monokai>

"Monokai Fresh Theme"
<https://github.com/sspathare97/devcpp-monokai_fresh>

# Original Dev-C++ Developers

Find out more about the original developers of Bloodshed Dev-C++:

<https://www.bloodshed.net/devcpp.html>

# Built In Delphi

Find out more information about Embarcadero Delphi:

<https://www.embarcadero.com/products/delphi>
