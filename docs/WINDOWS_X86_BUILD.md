# Windows x86 build and packaging

LuaNESPlus is distributed as a **32-bit x86 process** on both 32-bit and
64-bit Windows. On 64-bit Windows it runs under WoW64. Do not mix x64 DLLs
with this package. The 32-bit address space is limited and Windows may reserve
part of it; the emulator should still be comfortably within that budget.

## What this build produces

The pipeline builds a small native Windows GUI-subsystem launcher,
LuaNESPlus.exe, linked to the 32-bit LuaJIT import library. The LuaJIT runtime,
SDL3, SDL_ttf, Lua modules and assets remain separate files beside it. It is
therefore a real native .exe entry point, but **not a self-contained single-file
application** and not an installer. The GUI has a Dolphin-inspired library table and SDL gamepad discovery, but ROM
launching and emulator video/audio integration are not complete.

## Toolchain and dependencies

Recommended build machine: Windows 10/11 x64.

Install:

1. **Visual Studio 2022 Build Tools** (or Visual Studio Community) with
   *Desktop development with C++*, the Windows 10/11 SDK, and the **x86**
   MSVC toolchain. The x86 Native Tools prompt is required for both native
   builds.
2. **Git** to obtain the LuaJIT 2.1 source.
3. **Windows Resource Compiler (rc.exe)** from the Windows SDK; needed only
   when embedding the optional app icon.
4. **PowerShell 5.1 or later**.
5. **32-bit SDL3 runtime** and **32-bit SDL_ttf 3.x runtime** from official
   SDL releases. Use a matching SDL3/SDL_ttf release pair.
6. Font files listed in assets/fonts/README.md. At minimum,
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
lua51.dll, and the jit support scripts into vendor\win32. The LuaJIT build
also creates lua51.lib in its source src directory; the native launcher links
against that import library. Keep the runtime DLL named exactly lua51.dll.

## Build the native launcher

Still in the x86 Native Tools prompt, from the repository root:

    build\windows-x86\build-launcher.bat

This compiles launcher.c against LuaJIT's headers and lua51.lib, producing
vendor\win32\LuaNESPlus.exe. The launcher sets its working directory to its
own folder, initializes LuaJIT, opens standard libraries, and runs
standalone.lua. If assets/app.ico exists, the Windows resource compiler embeds
it into the executable. The 256x256 PNG can be loaded by the app as an asset
once its in-app artwork is wired up.

The launcher uses the x86 MSVC toolchain and statically links its own CRT
with /MT. LuaJIT and SDL binaries may still have their own runtime dependency;
inspect those separately.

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

If LuaJIT or SDL binaries depend on the Microsoft Visual C++ runtime, install
the official **x86 Visual C++ Redistributable** or deploy permitted app-local
runtime files from Microsoft's redistributable package. Do not download
individual runtime DLLs from third-party DLL sites.

## Package

From the repository root, run PowerShell:

    .\build\windows-x86\package.ps1

The script creates dist\LuaNESPlus-win32. It copies all DLLs from
vendor\win32, so SDL_ttf's additional runtime dependencies travel with the
app. If dumpbin.exe is available, the script rejects binaries identified as
x64. Otherwise, architecture verification must be done manually.

Launch:

    dist\LuaNESPlus-win32\LuaNESPlus.exe

Or use run.bat for a diagnostic fallback to luajit.exe.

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

- Build LuaJIT and the native launcher from an x86-targeted tool prompt.
- Confirm LuaNESPlus.exe, luajit.exe, lua51.dll, SDL3.dll, SDL3_ttf.dll, and
  every transitive dependency are PE machine 14C (x86).
- Run the package on a clean Windows machine without development tools.
- Test first-run language selection, Unicode folder selection, AppData
  persistence, scanning, keyboard remapping and clean shutdown.
- Test on 32-bit Windows and 64-bit Windows/WoW64 if both are release targets.
- Do not call this a finished emulator release until a ROM can be launched and
  rendered through the SDL frontend.

## About bytecode compilers

LuaJIT bytecode compilation with luajit -b does not produce a standalone
native executable and does not remove LuaJIT or SDL dependencies. This repo
uses a tiny native launcher linked against lua51.dll instead. That gives the
application a branded .exe entry point while keeping the Lua modules separate
and debuggable.


## Game library identification

The library calculates CRC32 from the ROM contents and looks up canonical names
in a user-supplied `assets/dat/nes-roms.dat` file. The format is documented in
`assets/dat/README.md`. Without a matching DAT record, the UI falls back to the
filename. NES region is read from iNES/NES 2.0 header timing fields where
available. Archive-member inspection and archive ROM metadata are not yet
wired to a decompressor.

## Input status

The SDL3 Gamepad API enumerates connected gamepads and exposes standardized
buttons and axes. SDL's platform drivers provide broad compatibility with
supported Xbox, Switch Pro, USB and Bluetooth controllers. This is the active
controller discovery path. The XInput and DirectInput dropdown entries are
not yet independent native adapters and should not be interpreted as verified
backend switching. Keyboard/mouse remains available. Do not advertise
independent XInput/DirectInput backend support until those adapters are added
and tested on Windows.


## Graphics backend development status

The SDL frontend exposes an indexed software-frame upload contract:
`platform:present_indexed_frame(pixel_bytes, width, height, palette, destination)`.
The input is exactly one byte per pixel, containing a palette index; palette
entries are `{r,g,b}` triples. The software backend caches a 256-entry RGBA
lookup table, reuses its input/output FFI buffers between frames, converts the
indexed frame without per-pixel Lua string/table operations, and uploads it to
a streaming SDL texture. Texture scaling uses nearest-neighbour sampling to
preserve crisp pixel-art edges. With no explicit destination rectangle, the
frame is centered and scaled to fit the window while preserving its aspect
ratio. The conversion helper is covered by `tests/test_video_software.lua`.

The SDL renderer/backend and frame conversion are implemented, but the current
standalone main loop still has no connected ROM execution/PPU frame producer.
The NES core must call `platform:present_indexed_frame(...)` with its
completed frame before the frontend can display gameplay. No Windows x86
runtime benchmark or visual test has been run as part of this change.

Initial GLSL 330 vertex and fragment shader sources are in
`assets/shaders/`. They are source assets only: the runtime does not yet
create an OpenGL context, compile/link shaders, create VAO/VBO objects, upload
the frame texture through GL, or present an OpenGL frame. OpenGL 4.6 can use
the GLSL 330 core shaders; OpenGL 2.1 requires a separate GLSL 120 compatibility
path and an explicit user warning/confirmation. Vulkan and Direct3D remain
unimplemented. Do not select or advertise OpenGL as a working game renderer
until that pipeline is completed and tested.
