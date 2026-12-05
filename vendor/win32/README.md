# Local x86 runtime staging

This directory is intentionally kept free of checked-in third-party binaries.
Build LuaJIT with build/windows-x86/build-luajit.bat, then place the matching
32-bit SDL3.dll and SDL3_ttf.dll here. Add every non-system x86 dependency
required by the exact SDL_ttf build. The packaging script copies every DLL in
this directory into the output folder.

Never put x64 DLLs here. See docs/WINDOWS_X86_BUILD.md for dependency
inspection, licensing and runtime deployment notes.
