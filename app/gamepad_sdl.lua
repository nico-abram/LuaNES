-- SDL3 Gamepad API. SDL maps supported Xbox, Switch Pro, USB and Bluetooth pads
-- to a standardized button/axis layout when the OS exposes them as gamepads.
local ffi=require("ffi")
local M={}; local declared=false
local function declare()
 if declared then return end
 ffi.cdef[[
 typedef int SDL_JoystickID; typedef struct SDL_Gamepad SDL_Gamepad;
 SDL_JoystickID *SDL_GetGamepads(int *count);
 SDL_Gamepad *SDL_OpenGamepad(SDL_JoystickID instance_id);
 void SDL_CloseGamepad(SDL_Gamepad *gamepad);
 const char *SDL_GetGamepadName(SDL_Gamepad *gamepad);
 bool SDL_GamepadConnected(SDL_Gamepad *gamepad);
 bool SDL_GetGamepadButton(SDL_Gamepad *gamepad,int button);
 int SDL_GetGamepadAxis(SDL_Gamepad *gamepad,int axis);
 void SDL_free(void *mem);
 ]]
 declared=true
end
function M.new(sdl) declare(); local self=setmetatable({sdl=sdl,devices={}}, {__index=M}); self:refresh(); return self end
function M:refresh()
 for _,d in ipairs(self.devices) do if d.handle~=nil then self.sdl.SDL_CloseGamepad(d.handle) end end
 self.devices={}; local count=ffi.new("int[1]"); local ids=self.sdl.SDL_GetGamepads(count)
 if ids==nil then return self.devices end
 for i=0,count[0]-1 do local h=self.sdl.SDL_OpenGamepad(ids[i]); if h~=nil then
  local p=self.sdl.SDL_GetGamepadName(h); self.devices[#self.devices+1]={id=tonumber(ids[i]),handle=h,name=p~=nil and ffi.string(p) or "Gamepad"}
 end end
 self.sdl.SDL_free(ids); return self.devices
end
function M:list() self:refresh(); local out={}; for _,d in ipairs(self.devices) do out[#out+1]=d.name end; return out end
function M:poll()
 local d=self.devices[1]
 if d and not self.sdl.SDL_GamepadConnected(d.handle) then self:refresh(); d=self.devices[1] end
 if not d then return nil end
 local names={"south","east","west","north","back","guide","start","left-stick","right-stick","left-shoulder","right-shoulder","dpad-up","dpad-down","dpad-left","dpad-right"}
 local buttons={}; for i,n in ipairs(names) do buttons[n]=self.sdl.SDL_GetGamepadButton(d.handle,i-1) end
 local axes={}; for i=0,5 do axes[i]=tonumber(self.sdl.SDL_GetGamepadAxis(d.handle,i)) end
 return {name=d.name,buttons=buttons,axes=axes}
end
function M:shutdown() for _,d in ipairs(self.devices) do if d.handle~=nil then self.sdl.SDL_CloseGamepad(d.handle) end end; self.devices={} end
return M
