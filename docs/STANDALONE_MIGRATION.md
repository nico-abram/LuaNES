# Standalone frontend migration

## Target

The Windows target is one **32-bit x86 process** on both 32-bit Windows and
64-bit Windows (through WoW64). The runtime is LuaJIT 2.1 x86 + SDL3 + SDL_ttf
3.x. The emulator core remains Lua modules and does not directly call SDL or
LÖVE.

## Implemented in the current branch

- SDL3 window, software renderer, event polling and SDL_ttf text.
- First-run language selection and Windows games-folder picker.
- AppData settings persistence.
- Horizontal Games / Settings / Controllers shell.
- Loose-file discovery for .nes, .fds, .nez, .unf, and .unif.
- x86 LuaJIT build and portable-folder packaging scripts under
  build/windows-x86.

## Still incomplete

- ROM launch and integration of CPU/PPU/APU into the SDL application loop.
- Emulator framebuffer upload and actual audio output.
- ZIP/RAR/7z archive indexing/extraction.
- Real SDL/XInput/DirectInput controller polling.
- OpenAL, OpenGL, Vulkan, D3D11 and Null backend implementations.
- Full localization and validation of CJK/Arabic fallback and RTL text.
- Native branded launcher executable, installer and code-signing.
- Windows runtime smoke tests on x86 and WoW64.

## Runtime constraints

- Every native component must be x86: luajit.exe, lua51.dll, SDL3,
  SDL_ttf and all transitive DLL dependencies.
- LuaJIT's lua51.dll filename must not be changed.
- A 32-bit process has a constrained virtual address space; do not assume all
  4 GiB are available. Bound allocations and handle allocation failures.
- Keep required core Lua libraries libs/complex.lua and libs/serpent.lua.
  They are used by the emulator core, not LÖVE frontend code.

The old LÖVE entry point and its configuration have been removed from the
standalone branch. The standalone frontend must pass ROM smoke tests before
being considered a complete replacement for the old frontend.
