# Standalone GUI development

The standalone Windows frontend uses LuaJIT 2.1 x86, SDL3 and SDL_ttf 3.x.
For a reproducible Windows runtime bundle, compiler prerequisites, DLL
inventory and packaging steps, see WINDOWS_X86_BUILD.md.

From the repository root, with the matching x86 runtime DLLs and fonts staged:

    luajit.exe standalone.lua

The GUI stores settings under %APPDATA%\LuaNESPlus\settings.ini.

This remains an early frontend shell. It can discover loose ROM files and
persist setup/preferences, but ROM launching, emulator viewport/audio
integration, archive reading and physical controller support are not complete.
