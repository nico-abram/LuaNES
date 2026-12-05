@echo off
setlocal EnableExtensions
rem Run from a Visual Studio x86 Native Tools Command Prompt.
rem LUAJIT_SRC must point at a LuaJIT 2.1 source checkout.
if "%LUAJIT_SRC%"=="" (
  echo ERROR: Set LUAJIT_SRC to your LuaJIT 2.1 source directory.
  echo Example: set LUAJIT_SRC=C:\src\LuaJIT
  exit /b 2
)
if not exist "%LUAJIT_SRC%\src\msvcbuild.bat" (
  echo ERROR: "%LUAJIT_SRC%" does not look like a LuaJIT source tree.
  exit /b 2
)
if not defined VSCMD_ARG_TGT_ARCH (
  echo ERROR: Open the "x86 Native Tools Command Prompt for VS".
  exit /b 2
)
if /I not "%VSCMD_ARG_TGT_ARCH%"=="x86" (
  echo ERROR: Target architecture is "%VSCMD_ARG_TGT_ARCH%"; x86 is required.
  exit /b 2
)
pushd "%LUAJIT_SRC%\src"
call msvcbuild
if errorlevel 1 (
  popd
  echo ERROR: LuaJIT build failed.
  exit /b 1
)
set "DEST=%~dp0..\..\vendor\win32"
if not exist "%DEST%" mkdir "%DEST%"
copy /y luajit.exe "%DEST%\luajit.exe" >nul
if errorlevel 1 goto copy_failed
copy /y lua51.dll "%DEST%\lua51.dll" >nul
if errorlevel 1 goto copy_failed
if not exist "%DEST%\jit" mkdir "%DEST%\jit"
xcopy /e /i /y jit "%DEST%\jit" >nul
if errorlevel 1 goto copy_failed
popd
echo LuaJIT x86 runtime copied to vendor\win32.
echo Keep lua51.dll named exactly lua51.dll.
exit /b 0
:copy_failed
popd
echo ERROR: Could not stage the LuaJIT runtime.
exit /b 1
