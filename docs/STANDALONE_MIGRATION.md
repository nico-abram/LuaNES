# Standalone frontend migration

## Direction

The standalone target is **LuaJIT + SDL2**, with SDL2 loaded as a native shared
library and bound from LuaJIT through FFI. LÖVE is not part of the target
runtime. The release package will bundle the matching LuaJIT runtime and SDL2
runtime DLLs so users do not need to install them separately.

SDL2 is the proposed window, event, controller, audio, and accelerated texture
backend. The emulator core (CPU, PPU, APU, ROM and mapper code) should remain
Lua modules and must not call SDL2 or LÖVE directly.

## Migration stages

1. **Frontend-independent onboarding and settings** — locale catalogue,
   first-run selection state, and persisted language preference.
2. **SDL2 platform layer** — window, event pump, high-DPI handling, controller
   input, audio callback/queue, and streaming 256x240 RGBA texture.
3. **Application shell** — translated home screen, ROM picker, recent ROMs,
   settings, pause/resume, and emulator viewport.
4. **Core integration** — move emulator scheduling and pad events behind a
   frontend adapter; preserve the existing CPU/PPU/APU implementation.
5. **Packaging** — bundle LuaJIT, SDL2 and required font/audio libraries, add
   the supplied ICO as the Windows executable icon, and load the supplied PNG
   as an in-app asset.

## First-run language screen

The initial heading is intentionally shown in all ten languages at once:
English, Spanish, French, Portuguese, Japanese, Chinese, Turkish, Russian,
Arabic, and Korean. Language names are displayed in their native writing
systems. Once selected, the language code is persisted in the per-user
settings directory and subsequent launches skip onboarding. A language can
later be changed in Settings.

The locale catalogue and selection state live in app/i18n.lua, app/settings.lua,
and app/language_screen.lua. These modules are UI independent so the SDL2
frontend can be implemented and tested separately.

## Important compatibility notes

- The existing main.lua is a LÖVE entry point, not a portable Lua entry point.
  Its LÖVE calls cover window creation, input, timing, graphics, image upload,
  and audio. Removing LÖVE requires a replacement platform layer.
- LuaJIT is a good fit because the current core already uses LuaJIT features
  and its built-in bit module. Do not silently switch to stock Lua 5.4/5.5.
- SDL2 and LuaJIT binaries must match the target architecture (initial release:
  Windows x64).
- Font coverage matters: onboarding needs Arabic, CJK, Cyrillic, Latin, and
  Korean glyphs. The release must include a licensed Unicode font and handle
  right-to-left Arabic text.
- Do not remove conf.lua/main.lua until the SDL2 frontend boots the emulator
  and passes existing ROM smoke tests.
- The LÖVE frontend remains intact during development as a comparison target.