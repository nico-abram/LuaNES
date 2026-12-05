# Standalone frontend migration

## Direction

The standalone target is **LuaJIT + SDL3**, with SDL3 loaded as a native shared
library and bound from LuaJIT through FFI. LÖVE is not part of the target
runtime. The Windows release will be **32-bit x86 only**. The same x86 executable/package
must run on supported 32-bit Windows installations and on 64-bit Windows via
WoW64. There will be no separate x64 build. Bundle the matching 32-bit LuaJIT
runtime and 32-bit SDL3/runtime DLLs so users do not need to install them
separately.

SDL3 is the proposed window, event, controller, audio, and accelerated texture
backend. The emulator core (CPU, PPU, APU, ROM and mapper code) should remain
Lua modules and must not call SDL3 or LÖVE directly.

## Migration stages

1. **Bootstrap wizard foundation** — locale catalogue, immediate language
   persistence, games-directory selection state, and ROM-library discovery.
2. **SDL3 platform layer** — window, event pump, high-DPI handling, controller
   input, audio callback/queue, and streaming 256x240 RGBA texture.
3. **Application shell** — translated home screen, ROM picker, recent ROMs,
   settings, pause/resume, and emulator viewport.
4. **Core integration** — move emulator scheduling and pad events behind a
   frontend adapter; preserve the existing CPU/PPU/APU implementation.
5. **Packaging** — produce one x86 Windows build; bundle 32-bit LuaJIT, SDL3,
   and required font/audio libraries; add the supplied ICO as the Windows
   executable icon; and load the supplied PNG as an in-app asset.

## First-run setup wizard

The initial heading is intentionally shown in all ten languages at once:
English, Spanish, French, Portuguese, Japanese, Chinese, Turkish, Russian,
Arabic, and Korean. Language names are displayed in their native writing
systems. Once selected, the language code is immediately persisted under
%APPDATA%\\LuaNESPlus\\settings.ini, even before the games-directory step.
The user then selects the games directory; both values are retained across
restarts. A language can later be changed in Settings.

The locale catalogue, AppData paths, persisted setup state, and supported ROM
formats live in app/i18n.lua, app/paths.lua, app/settings.lua, app/setup.lua,
app/rom_formats.lua, and app/rom_catalog.lua. The setup state machine is
independent of the SDL3 window so the UI and initialization logic can be
tested separately. The actual SDL3 wizard window, folder-picker integration,
archive reader, and ROM launch path are still to be implemented.

## Important compatibility notes

- The existing main.lua is a LÖVE entry point, not a portable Lua entry point.
  Its LÖVE calls cover window creation, input, timing, graphics, image upload,
  and audio. Removing LÖVE requires a replacement platform layer.
- LuaJIT is a good fit because the current core already uses LuaJIT features
  and its built-in bit module. Do not silently switch to stock Lua 5.4/5.5.
- **Architecture is intentionally x86-only:** compile/package LuaJIT, SDL3,
  SDL_ttf, SDL_image (if used), and every native dependency as 32-bit x86.
  The resulting 32-bit executable is intended to run on both 32-bit Windows
  and 64-bit Windows through WoW64; do not ship mixed-architecture DLLs or an
  x64 executable.
- A 32-bit process has a constrained virtual address space (often less than
  the theoretical 4 GiB, depending on Windows configuration). That is still
  ample for NES emulation; keep allocations bounded and handle allocation
  failures rather than assuming all 4 GiB are available.
- Font coverage matters: onboarding needs Arabic, CJK, Cyrillic, Latin, and
  Korean glyphs. The release must include a licensed Unicode font and handle
  right-to-left Arabic text.
- Do not remove conf.lua/main.lua until the SDL3 frontend boots the emulator
  and passes existing ROM smoke tests.
- The LÖVE frontend remains intact during development as a comparison target.