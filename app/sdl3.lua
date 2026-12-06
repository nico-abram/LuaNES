-- Minimal SDL3 + SDL_ttf UI layer for LuaJIT x86.
-- Runtime DLLs: SDL3.dll and SDL3_ttf.dll. Font: assets/fonts/NotoSans-Regular.ttf.
local ffi=require("ffi")
local FolderDialog=require("app.folder_dialog")
ffi.cdef[[
typedef unsigned char Uint8; typedef unsigned int Uint32; typedef unsigned long long Uint64;
typedef struct SDL_Window SDL_Window; typedef struct SDL_Renderer SDL_Renderer;
typedef struct SDL_Texture SDL_Texture; typedef struct SDL_Surface SDL_Surface; typedef struct TTF_Font TTF_Font;
typedef struct SDL_FRect { float x,y,w,h; } SDL_FRect;
typedef struct SDL_Color { Uint8 r,g,b,a; } SDL_Color;
typedef struct SDL_MouseMotionEvent { Uint32 type; Uint32 reserved; Uint64 timestamp; Uint32 windowID; Uint32 which; Uint32 state; float x,y,xrel,yrel; } SDL_MouseMotionEvent;
typedef struct SDL_MouseButtonEvent {
 Uint32 type; Uint32 reserved; Uint64 timestamp; Uint32 windowID; Uint32 which;
 Uint8 button; bool down; Uint8 clicks; Uint8 padding; float x,y;
} SDL_MouseButtonEvent;
typedef struct SDL_KeyboardEvent {
 Uint32 type; Uint32 reserved; Uint64 timestamp; Uint32 windowID; Uint32 which;
 int scancode; int key; unsigned short mod; unsigned short raw; bool down; bool repeat;
} SDL_KeyboardEvent;
typedef struct SDL_WindowEvent { Uint32 type; Uint32 reserved; Uint64 timestamp; Uint32 windowID; } SDL_WindowEvent;
typedef union SDL_Event { Uint32 type; SDL_MouseMotionEvent motion; SDL_MouseButtonEvent button; SDL_KeyboardEvent key; SDL_WindowEvent window; Uint8 padding[128]; } SDL_Event;
bool SDL_Init(Uint32 flags); void SDL_Quit(void); const char *SDL_GetError(void);
Uint32 SDL_GetWindowID(SDL_Window*); bool SDL_ShowSimpleMessageBox(Uint32,const char*,const char*,SDL_Window*);
SDL_Window *SDL_CreateWindow(const char*,int,int,Uint32); SDL_Renderer *SDL_CreateRenderer(SDL_Window*,const char*); void SDL_GetWindowSize(SDL_Window*,int*,int*);
void SDL_DestroyWindow(SDL_Window*); void SDL_DestroyRenderer(SDL_Renderer*);
bool SDL_PollEvent(SDL_Event*); bool SDL_SetRenderDrawColor(SDL_Renderer*,Uint8,Uint8,Uint8,Uint8);
bool SDL_RenderClear(SDL_Renderer*); bool SDL_RenderFillRect(SDL_Renderer*,const SDL_FRect*);
bool SDL_RenderPresent(SDL_Renderer*); bool SDL_RenderLine(SDL_Renderer*,float,float,float,float); bool SDL_RenderTexture(SDL_Renderer*,SDL_Texture*,const SDL_FRect*,const SDL_FRect*);
void SDL_DestroyTexture(SDL_Texture*); SDL_Texture *SDL_CreateTextureFromSurface(SDL_Renderer*,SDL_Surface*);
void SDL_DestroySurface(SDL_Surface*); void SDL_Delay(Uint32);
bool TTF_Init(void); void TTF_Quit(void); bool TTF_SetFontDirection(TTF_Font*,int); TTF_Font *TTF_OpenFont(const char*,float); void TTF_CloseFont(TTF_Font*); bool TTF_AddFallbackFont(TTF_Font*,TTF_Font*);
SDL_Surface *TTF_RenderText_Blended(TTF_Font*,const char*,unsigned int,SDL_Color);
bool TTF_GetStringSize(TTF_Font*,const char*,unsigned int,int*,int*);
]]
local M={}
local function geterr(lib) local p=lib.SDL_GetError(); return p~=nil and ffi.string(p) or "unknown SDL error" end
function M.new()
 local ok,sdl=pcall(ffi.load,"SDL3"); if not ok then return nil,"SDL3.dll: "..tostring(sdl) end
 local tok,ttf=pcall(ffi.load,"SDL3_ttf"); if not tok then return nil,"SDL3_ttf.dll: "..tostring(ttf) end
 if not sdl.SDL_Init(0x2020) then return nil,"SDL_Init: "..geterr(sdl) end
 if not ttf.TTF_Init() then sdl.SDL_Quit(); return nil,"TTF_Init: "..geterr(sdl) end
 local win=sdl.SDL_CreateWindow("LuaNESPlus",1120,760,0x20)
 if win==nil then ttf.TTF_Quit(); sdl.SDL_Quit(); return nil,"SDL_CreateWindow: "..geterr(sdl) end
 local renderer=sdl.SDL_CreateRenderer(win,"software")
 if renderer==nil then sdl.SDL_DestroyWindow(win); ttf.TTF_Quit(); sdl.SDL_Quit(); return nil,"SDL_CreateRenderer: "..geterr(sdl) end
 local self=setmetatable({sdl=sdl,ttf=ttf,window=win,renderer=renderer,textures={}},{__index=M})
 local candidates={"assets/fonts/NotoSans-Regular.ttf",
  os.getenv("WINDIR") and os.getenv("WINDIR").."\\Fonts\\segoeui.ttf" or nil,
  os.getenv("WINDIR") and os.getenv("WINDIR").."\\Fonts\\arial.ttf" or nil}
 for _,path in ipairs(candidates) do if path then
  local font=ttf.TTF_OpenFont(path,18)
  if font~=nil then self.font=font; break end
 end end
 if self.font==nil then
  sdl.SDL_DestroyRenderer(renderer); sdl.SDL_DestroyWindow(win); ttf.TTF_Quit(); sdl.SDL_Quit()
  return nil,"No font found. Bundle assets/fonts/NotoSans-Regular.ttf."
 end
 self.fallback_fonts={}
 local fallback_paths={"assets/fonts/NotoSansCJK-Regular.ttc","assets/fonts/NotoSansArabic-Regular.ttf","assets/fonts/NotoSansHebrew-Regular.ttf"}
 for _,path in ipairs(fallback_paths) do
  local fallback=ttf.TTF_OpenFont(path,18)
  if fallback~=nil then
   if ttf.TTF_AddFallbackFont(self.font,fallback) then self.fallback_fonts[#self.fallback_fonts+1]=fallback
   else ttf.TTF_CloseFont(fallback) end
  end
 end
 local okpad,Gamepad=pcall(require,"app.gamepad_sdl")
 if okpad then local okgame,pad=pcall(Gamepad.new,sdl); if okgame then self.gamepads=pad end end
 return self
end
function M:scale()
 -- Layout coordinates are proportional to the current client area.
 -- Keep glyphs uniformly scaled, while controls and hit regions follow
 -- the actual width/height ratios (including 21:9 and portrait windows).
 local w,h=ffi.new("int[1]"),ffi.new("int[1]")
 self.sdl.SDL_GetWindowSize(self.window,w,h)
 local sx=math.max(0.1,w[0]/1120)
 local sy=math.max(0.1,h[0]/760)
 return sx,sy
end
function M:to_ui(x,y)
 local sx,sy=self:scale()
 return x/sx,y/sy
end
function M:rect(x,y,w,h,r,g,b)
 local sx,sy=self:scale()
 self.sdl.SDL_SetRenderDrawColor(self.renderer,r,g,b,255)
 self.sdl.SDL_RenderFillRect(self.renderer,ffi.new("SDL_FRect",{x*sx,y*sy,w*sx,h*sy}))
end
function M:rounded_rect(x,y,w,h,r,fill,border)
 local c=fill or {255,255,255}; r=math.max(0,math.min(r,math.floor(math.min(w,h)/2)))
 for row=0,h-1 do
  local inset=0
  if row<r then inset=r-math.floor(math.sqrt(math.max(0,r*r-(r-row)*(r-row))))
  elseif row>=h-r then local d=h-1-row; inset=r-math.floor(math.sqrt(math.max(0,r*r-(r-d)*(r-d)))) end
  self:rect(x+inset,y+row,w-2*inset,1,c[1],c[2],c[3])
  if border then
   self:rect(x+inset,y+row,1,1,border[1],border[2],border[3])
   self:rect(x+w-inset-1,y+row,1,1,border[1],border[2],border[3])
  end
 end
 if border then
  self:rect(x+r,y,w-2*r,1,border[1],border[2],border[3])
  self:rect(x+r,y+h-1,w-2*r,1,border[1],border[2],border[3])
 end
end
function M:line(x,y,w,h,c) local sx,sy=self:scale(); self.sdl.SDL_SetRenderDrawColor(self.renderer,c[1],c[2],c[3],255); self.sdl.SDL_RenderLine(self.renderer,x*sx,y*sy,(x+w)*sx,(y+h)*sy) end
function M:text_width(value)
 local w,h=ffi.new("int[1]"),ffi.new("int[1]")
 if not self.ttf.TTF_GetStringSize(self.font,value,0,w,h) then return #value*9 end
 return w[0]
end
function M:text(value,x,y,r,g,b,direction)
 local rtl=direction=="rtl"
 self.ttf.TTF_SetFontDirection(self.font,rtl and 1 or 0)
 local key=value.."|"..r..","..g..","..b.."|"..tostring(direction or "ltr")
 local texture=self.textures[key]; local w,h=0,0
 if texture==nil then
  local wp,hp=ffi.new("int[1]"),ffi.new("int[1]")
  if not self.ttf.TTF_GetStringSize(self.font,value,0,wp,hp) then self.ttf.TTF_SetFontDirection(self.font,0); return end
  local surface=self.ttf.TTF_RenderText_Blended(self.font,value,0,ffi.new("SDL_Color",{r,g,b,255}))
  if surface==nil then self.ttf.TTF_SetFontDirection(self.font,4); return end
  texture=self.sdl.SDL_CreateTextureFromSurface(self.renderer,surface); self.sdl.SDL_DestroySurface(surface)
  if texture==nil then self.ttf.TTF_SetFontDirection(self.font,4); return end
  self.textures[key]=texture; w,h=wp[0],hp[0]
 else
  local wp,hp=ffi.new("int[1]"),ffi.new("int[1]")
  if not self.ttf.TTF_GetStringSize(self.font,value,0,wp,hp) then return end
  w,h=wp[0],hp[0]
 end
 local sx,sy=self:scale()
 local text_scale=math.min(sx,sy)
 self.sdl.SDL_RenderTexture(self.renderer,texture,nil,ffi.new("SDL_FRect",{x*sx,y*sy,w*text_scale,h*text_scale}))
 self.ttf.TTF_SetFontDirection(self.font,4)
end
function M:begin()
 self.sdl.SDL_SetRenderDrawColor(self.renderer,245,246,248,255); self.sdl.SDL_RenderClear(self.renderer)
end
function M:present() self.sdl.SDL_RenderPresent(self.renderer) end
function M:poll()
 local e=ffi.new("SDL_Event")
 if not self.sdl.SDL_PollEvent(e) then return nil end
 if e.type==0x100 then return {type="quit"} end
 if (e.type==0x653 or e.type==0x654) and self.gamepads then self.gamepads:refresh(); return {type="gamepad_changed"} end
 if e.type==0x400 then local x,y=self:to_ui(e.motion.x,e.motion.y); return {type="mouse_move",x=x,y=y} end
 if e.type==0x401 and e.button.down then
  local x,y=self:to_ui(e.button.x,e.button.y)
  return {type=e.button.button==3 and "mouse_right" or "mouse_down",x=x,y=y,clicks=e.button.clicks}
 end
 if e.type==0x402 then local x,y=self:to_ui(e.button.x,e.button.y); return {type="mouse_up",x=x,y=y} end
 if e.type==0x300 and e.key.down then
  local names={[13]="Return",[27]="Escape",[32]="Space",[8]="Backspace",[9]="Tab",
   [1073741906]="Up",[1073741905]="Down",[1073741904]="Left",[1073741903]="Right"}
  local key=e.key.key
  local name=names[key] or (key>=97 and key<=122 and string.char(key-32))
   or (key>=48 and key<=57 and string.char(key)) or nil
  if name then return {type="key",name=name} end
 end
 return {type="other"}
end
function M:choose_folder(_default_path,callback)
 local ok,path=pcall(FolderDialog.choose)
 if not ok then callback(nil,tostring(path))
 elseif path then callback(path,nil)
 else callback(nil,"cancelled") end
end
function M:shutdown()
 if self.gamepads then self.gamepads:shutdown() end
 for _,texture in pairs(self.textures) do self.sdl.SDL_DestroyTexture(texture) end
 for _,font in ipairs(self.fallback_fonts or {}) do self.ttf.TTF_CloseFont(font) end
 if self.font then self.ttf.TTF_CloseFont(self.font) end
 self.sdl.SDL_DestroyRenderer(self.renderer); self.sdl.SDL_DestroyWindow(self.window)
 self.ttf.TTF_Quit(); self.sdl.SDL_Quit()
end
return M
