# Windows x86 build and packaging

LuaNESPlus is distributed as a **32-bit x86 process** on both 32-bit and
64-bit Windows. On 64-bit Windows it runs under WoW64. Do not mix x64 DLLs
with this package. The 32-bit address space is limited and Windows may reserve
part of it; the emulator should still be comfortably within that budget.

## What this build produces

The current pipeline stages a portable folder containing the 32-bit LuaJIT
interpreter/runtime, SDL3, SDL_ttf, Lua modules, app assets and a launcher.
The GUI is still an early shell: ROM launching and emulator video/audio
integration are not complete. This is a runtime bundle, **not yet a native
single-file Lua-to-EXE compiler or an installer**.

## Toolchain and dependencies

Recommended build machine: Windows 10/11 x64.

Install:

1. **Visual Studio 2022 Build Tools** (or Visual Studio Community) with
   *Desktop development with C++*, the Windows 10/11 SDK, and the **x86**
   MSVC toolchain. The x86 Native Tools prompt is required for the LuaJIT
   build.
2. **Git** to obtain the LuaJIT 2.1 source.
3. **PowerShell 5.1 or later**.
4. **32-bit SDL3 runtime** and **32-bit SDL_ttf 3.x runtime** from official
   SDL releases. Use a matching SDL3/SDL_ttf release pair.
5. Font files listed in assets/fonts/README.md. At minimum,
   NotoSans-Regular.ttf is required by the current UI. Add the CJK and Arabic
   fallback files for full language coverage.

No separate Lua 5.1/5.4 installation is required. Do not use stock Lua:
the emulator uses LuaJIT FFI and the built-in bit module.

## Build LuaJIT x86

Clone the LuaJIT 2.1 source:

    git clone https://github.com/LuaJIT/LuaJIT.git C:\src\LuaJIT

Open **x86 Native Tools Command Prompt for VS 2022**, then:

    set LUAJIT_SRC=C:\src\LuaJIT
    build\windows-x86\build-luajit.bat

The script invokes LuaJIT's own src/msvcbuild.bat and stages luajit.exe,
lua51.dll, and the jit support scripts into vendor\win32. Keep the LuaJIT
DLL named exactly lua51.dll; Windows Lua/C modules are linked against that
DLL name.

## Stage SDL3 and SDL_ttf

Create vendor\win32 if it does not exist and copy in the **x86** runtime
files from the matching SDL3 and SDL_ttf release packages:

    vendor\win32\SDL3.dll
    vendor\win32\SDL3_ttf.dll

Also copy every non-Windows DLL required by that particular SDL_ttf build into
the same directory. The exact transitive set depends on how that release was
built; do not guess it from another package. Inspect the binaries with:

    dumpbin /dependents vendor\win32\SDL3_ttf.dll
    dumpbin /dependents vendor\win32\SDL3.dll

Typical optional dependencies in dynamically linked SDL_ttf builds may include
FreeType, HarfBuzz, Graphite2, PNG/zlib, Brotli, BZip2, or gettext/iconv
libraries. Include only the DLLs actually required by the chosen release, and
make sure each is x86. Windows system DLLs (kernel32.dll, user32.dll, gdi32.dll,
advapi32.dll, shell32.dll, ole32.dll, ucrtbase.dll, etc.) are supplied by
Windows and must not be copied from random DLL sites.

If your MSVC-built LuaJIT or SDL binaries depend on the Microsoft Visual C++
runtime, install the official **x86 Visual C++ Redistributable** or deploy
permitted app-local runtime files from Microsoft's redistributable package.
Do not download individual runtime DLLs from third-party DLL sites.

## Package

From the repository root, run PowerShell:

    .\build\windows-x86\package.ps1

The script creates dist\LuaNESPlus-win32. It copies all DLLs from
vendor\win32, so SDL_ttf's additional runtime dependencies travel with the
app. If dumpbin.exe is available, the script rejects binaries identified as
x64. Otherwise, architecture verification must be done manually.

Launch the staged package:

    dist\LuaNESPlus-win32\run.bat

The launcher checks that LuaJIT reports jit.arch == "x86" and that pointers
are four bytes before opening standalone.lua.

## Runtime DLL checklist

Required baseline:

| DLL | Purpose |
| --- | --- |
| lua51.dll | LuaJIT 2.1 runtime; keep this exact filename |
| SDL3.dll | Window, renderer and event runtime |
| SDL3_ttf.dll | Text/font rendering runtime |

Conditional, depending on the exact prebuilt packages:

- SDL_ttf dependencies such as freetype.dll, harfbuzz.dll, graphite2.dll,
  libpng*.dll, zlib*.dll, brotli*.dll, bz2*.dll, intl*.dll, or iconv*.dll.
- Microsoft x86 VC runtime DLLs, if the binaries were not built/deployed with
  a static or app-local CRT.

Do **not** add SDL2.dll, lua54.dll, x64 variants, or SDL_image/OpenAL unless
a future implementation actually links them. The current shell loads SDL3
and SDL_ttf only.

## Validation checklist before publishing

- Build LuaJIT from an x86-targeted tool prompt.
- Confirm luajit.exe, lua51.dll, SDL3.dll, SDL3_ttf.dll, and every transitive
  dependency are PE machine 14C (x86).
- Run run.bat on a clean Windows machine without development tools installed.
- Test first-run language selection, Unicode folder selection, AppData
  persistence, scanning, keyboard remapping and clean shutdown.
- Test on 32-bit Windows and 64-bit Windows/WoW64 if both are release targets.
- Do not call this a finished emulator release until a ROM can be launched and
  rendered through the SDL frontend.

## Notes on native EXE compilation

LuaJIT's luajit.exe is the runtime executable. Bytecode compilation with
luajit -b does not turn the application into a standalone native executable
and does not remove the LuaJIT DLL or SDL dependencies. A future branded
LuaNESPlus.exe can be made with a small native x86 launcher linked to lua51.dll,
but that launcher must initialize LuaJIT, set module paths, and load the app.
It should be done after frontend integration stabilizes. app.ico can be
embedded in that native launcher; app.png remains an in-app asset.
