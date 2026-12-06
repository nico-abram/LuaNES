[CmdletBinding()]
param(
    [string]$RuntimeDir = (Join-Path $PSScriptRoot "..\..\vendor\win32"),
    [string]$OutputDir = (Join-Path $PSScriptRoot "..\..\dist\LuaNESPlus-win32")
)
$ErrorActionPreference = "Stop"
$repo = (Resolve-Path (Join-Path $PSScriptRoot "..\..")).Path
$runtime = (Resolve-Path $RuntimeDir).Path
$out = [System.IO.Path]::GetFullPath($OutputDir)
$required = @("LuaNESPlus.exe", "luajit.exe", "lua51.dll", "SDL3.dll", "SDL3_ttf.dll")
foreach ($name in $required) {
    if (-not (Test-Path (Join-Path $runtime $name))) {
        throw "Missing $name in $runtime. See docs/WINDOWS_X86_BUILD.md."
    }
}
if (-not (Test-Path (Join-Path $runtime "jit\vmdef.lua"))) {
    throw "Missing LuaJIT jit scripts. Run build-luajit.bat; do not ship only luajit.exe."
}
if (-not (Test-Path (Join-Path $repo "assets\CREDITS.MD"))) {
    Write-Warning "Optional credits file missing: assets\CREDITS.MD. The Credits window will show a placeholder."
}
if ((Test-Path (Join-Path $repo "assets\banner.png")) -and -not (Test-Path (Join-Path $runtime "SDL3_image.dll"))) {
    Write-Warning "assets\banner.png exists but SDL3_image.dll is not in vendor\win32; the Credits window will omit the banner."
}
$font = Join-Path $repo "assets\fonts\NotoSans-Regular.ttf"
if (-not (Test-Path $font)) {
    throw "Missing assets\fonts\NotoSans-Regular.ttf. Obtain the licensed fonts listed in assets/fonts/README.md."
}
foreach ($fallback in @("NotoSansCJK-Regular.ttc", "NotoSansArabic-Regular.ttf", "NotoSansHebrew-Regular.ttf")) {
    if (-not (Test-Path (Join-Path $repo ("assets\fonts\" + $fallback)))) {
        Write-Warning "Optional font fallback missing: $fallback. Some scripts may display missing glyphs."
    }
}
if (Test-Path $out) { Remove-Item $out -Recurse -Force }
New-Item $out -ItemType Directory -Force | Out-Null
New-Item (Join-Path $out "jit") -ItemType Directory -Force | Out-Null
Get-ChildItem $runtime -Filter "*.dll" -File | Copy-Item -Destination $out
foreach ($exe in @("LuaNESPlus.exe", "luajit.exe")) {
    Copy-Item (Join-Path $runtime $exe) $out
}
Copy-Item (Join-Path $runtime "jit\*") (Join-Path $out "jit") -Recurse -Force
Get-ChildItem $repo -Filter "*.lua" -File | Copy-Item -Destination $out
foreach ($dir in @("app", "libs", "assets")) {
    Copy-Item (Join-Path $repo $dir) (Join-Path $out $dir) -Recurse -Force
}
Copy-Item (Join-Path $PSScriptRoot "run.bat") $out
Copy-Item (Join-Path $repo "LICENSE") $out
if (Test-Path (Join-Path $repo "assets\app.png")) {
    Copy-Item (Join-Path $repo "assets\app.png") (Join-Path $out "app.png")
}
if (Test-Path (Join-Path $repo "assets\app.ico")) {
    Copy-Item (Join-Path $repo "assets\app.ico") (Join-Path $out "app.ico")
}
$dumpbin = Get-Command dumpbin.exe -ErrorAction SilentlyContinue
if ($dumpbin) {
    foreach ($binary in (Get-ChildItem $out -Include "*.exe", "*.dll" -File -Recurse)) {
        $headers = & $dumpbin.Source /headers $binary.FullName 2>&1 | Out-String
        if ($headers -match "8664 machine") {
            throw "x64 binary found in x86 package: $($binary.Name)"
        }
        if ($headers -notmatch "14C machine") {
            Write-Warning "Could not positively verify x86 machine type for $($binary.Name). Check it manually."
        }
    }
} else {
    Write-Warning "dumpbin.exe not found; architecture validation was skipped. Use the x86 Developer Command Prompt."
}
Write-Host "Package staged at: $out"
Write-Host "Launch LuaNESPlus.exe or run run.bat for diagnostics."
