-- Standalone Windows x86 entry point. Run from the repository root:
-- luajit.exe standalone.lua
package.path="./?.lua;./?/init.lua;"..package.path
local Paths=require("app.paths")
local Sdl=require("app.sdl3")
local Gui=require("app.gui")
local settings_path,err=Paths.get_settings_path()
if not settings_path then io.stderr:write("LuaNESPlus: "..tostring(err).."\n"); os.exit(1) end
local platform,platform_err=Sdl.new()
if not platform then io.stderr:write("LuaNESPlus: "..tostring(platform_err).."\n"); os.exit(1) end
local gui=Gui.new(platform,settings_path)
if jit then
 if gui.prefs.execution_mode=="interpreter" then jit.off() else jit.on() end
end
local running=true
while running do
 local event=platform:poll()
 while event do
  running=gui:handle(event)
  event=platform:poll()
 end
 gui:draw()
 platform.sdl.SDL_Delay(16)
end
platform:shutdown()
