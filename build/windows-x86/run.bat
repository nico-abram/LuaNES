@echo off
setlocal
cd /d "%~dp0"
if exist LuaNESPlus.exe (
  LuaNESPlus.exe
  if errorlevel 1 (
    echo.
    echo LuaNESPlus exited with an error.
    pause
  )
  exit /b
)
if not exist luajit.exe (echo ERROR: luajit.exe is missing.& pause & exit /b 1)
if not exist lua51.dll (echo ERROR: lua51.dll is missing.& pause & exit /b 1)
if not exist SDL3.dll (echo ERROR: SDL3.dll is missing.& pause & exit /b 1)
if not exist SDL3_ttf.dll (echo ERROR: SDL3_ttf.dll is missing.& pause & exit /b 1)
luajit.exe -e "assert(jit and jit.arch == 'x86', 'LuaNESPlus requires 32-bit x86 LuaJIT'); assert(require('ffi').sizeof('void *') == 4, '32-bit process required')" standalone.lua
if errorlevel 1 (
  echo.
  echo LuaNESPlus exited with an error. Check the DLL list and build notes.
  pause
)
