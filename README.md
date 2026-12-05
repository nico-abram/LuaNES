# LuaNESPlus

LuaNESPlus is a Lua-based NES emulator with a standalone Windows frontend in
development. The target desktop runtime is **32-bit LuaJIT 2.1 + SDL3**.
The same x86 package is intended to run on 32-bit Windows and on 64-bit Windows
through WoW64.

The emulator core remains Lua modules (CPU, PPU, APU, ROM/mappers, palette and
controller logic). The standalone UI is built with SDL3 and SDL_ttf through
LuaJIT FFI. LÖVE is no longer a runtime dependency of the standalone target.

## Current status

The SDL3 application now has a Dolphin-inspired library table, flat controls,
real dropdown menus, a draggable volume slider, Noto font fallback loading,
SDL3 Gamepad discovery, keyboard remapping, and NES header metadata. Canonical
game titles require a user-supplied CRC32 DAT in assets/dat/nes-roms.dat; a
filename alone is never treated as the game's identity. The SDL3 gamepad path
uses SDL's normalized controller mapping for supported USB and Bluetooth pads.
XInput/DirectInput-specific selection, ROM launch, audio output and alternative
renderer pipelines remain separate implementation work.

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
