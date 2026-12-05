# Running the standalone GUI (development)

This is an early SDL3 shell, not a packaged release. It deliberately leaves
main.lua and the LÖVE frontend untouched.

## Required runtime (all x86 / 32-bit)

- LuaJIT 2.1 x86 (run its luajit.exe)
- SDL3 x86 shared runtime (SDL3.dll)
- SDL_ttf 3.x x86 shared runtime (SDL3_ttf.dll and its matching dependencies)
- Font files listed in assets/fonts/README.md

Put the DLLs beside luajit.exe or in a directory on PATH. Keep all native
libraries the same architecture: 32-bit only. The resulting process runs on
32-bit Windows and on 64-bit Windows through WoW64.

## Launch

From the repository root:

    luajit.exe standalone.lua

The app creates its settings directory at
%APPDATA%\LuaNESPlus\settings.ini. On first launch it shows language
selection, then a Windows folder picker for the ROM directory. Later launches
skip setup and scan the saved folder.

## Current shell capabilities

- SDL3 software-rendered window and SDL_ttf text
- first-run language picker and saved games-folder choice
- direct ROM-file discovery for .nes, .fds, .nez, .unf and .unif
- horizontal Games / Settings / Controllers tabs
- persisted interpreter/JIT choice, SDL/OpenAL choice, 44.1/48 kHz choice,
  volume, video backend choice, input backend choice and eight keyboard bindings

## Explicitly incomplete

- ROM launch and emulator video/audio integration
- ZIP/RAR/7z member enumeration/extraction
- controller polling and XInput/DirectInput adapters
- OpenAL audio backend
- OpenGL, Vulkan, D3D11 and Null renderer adapters
- fully localized menu strings, RTL shaping, and packaged font assets
- production installer, executable icon, and 32-bit release build

The settings UI stores future backend choices, but selecting a placeholder does
not imply that backend exists or is active. Software SDL rendering and LuaJIT
are the only implemented execution/rendering choices in this shell. Keyboard
mapping capture is functional for the supported key names; physical controller
mapping is not yet wired.

Do not merge this branch as a finished replacement for the LÖVE frontend until
the SDL3 shell is built and tested on Windows x86.
