# LuaNESPlus

LuaNESPlus is a Lua-based NES emulator with a standalone Windows frontend in
development. The target desktop runtime is **32-bit LuaJIT 2.1 + SDL3**.
The same x86 package is intended to run on 32-bit Windows and on 64-bit Windows
through WoW64.

The emulator core remains Lua modules (CPU, PPU, APU, ROM/mappers, palette and
controller logic). The standalone UI is built with SDL3 and SDL_ttf through
LuaJIT FFI. LÖVE is no longer a runtime dependency of the standalone target.

## Current status

The SDL3 application currently provides a first-run language and games-folder
setup flow, a tabbed GUI, settings persistence, keyboard remapping UI and
loose-ROM discovery. It is still an early shell: selecting a ROM does not yet
start emulation, and the audio, controller and alternative graphics backends
are not fully integrated.

## Build for Windows

See [Windows x86 build and packaging](docs/WINDOWS_X86_BUILD.md) for the
compiler, LuaJIT build, DLL checklist, dependencies and packaging instructions.

The development entry point is:

    luajit.exe standalone.lua

A staged package is launched with run.bat.

## Emulator background

The project was originally based on LuaJIT and LÖVE. The emulator core is
still pure Lua/LuaJIT and keeps its LuaJIT FFI/bit dependencies. Do not replace
LuaJIT with stock Lua without first porting those parts.
