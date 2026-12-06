-- Deterministic indexed-colour software video backend.
-- The PPU supplies one palette index per pixel. This module performs only
-- palette lookup + RGBA packing; SDL's software renderer scales/presents it.
local ffi=require("ffi")
local M={}
local C={SDL_PIXELFORMAT_RGBA32=0x16762004,SDL_TEXTUREACCESS_STREAMING=1}
ffi.cdef[[
typedef struct SDL_Renderer SDL_Renderer; typedef struct SDL_Texture SDL_Texture;
bool SDL_UpdateTexture(SDL_Texture*,const void*,const void*,int);
SDL_Texture *SDL_CreateTexture(SDL_Renderer*,unsigned int,int,int,int);
bool SDL_RenderTexture(SDL_Renderer*,SDL_Texture*,const void*,const void*);
bool SDL_SetTextureScaleMode(SDL_Texture*,int);
]]
local function clamp_byte(v)
 v=tonumber(v) or 0
 if v<0 then return 0 elseif v>255 then return 255 end
 return math.floor(v)
end
local function make_lut(palette)
 if type(palette)~="table" or #palette<1 or #palette>256 then
  return nil,"Palette must contain 1 to 256 RGB entries"
 end
 local lut=ffi.new("uint8_t[1024]")
 for i=0,255 do
  local c=palette[i+1] or palette[1]
  if type(c)~="table" then return nil,"Palette entries must be {r,g,b} tables" end
  local o=i*4
  lut[o]=clamp_byte(c[1]); lut[o+1]=clamp_byte(c[2]); lut[o+2]=clamp_byte(c[3]); lut[o+3]=255
 end
 return lut
end
local function validate(pixels,width,height)
 if type(width)~="number" or type(height)~="number" or width<1 or height<1
  or width>4096 or height>4096 or width~=math.floor(width) or height~=math.floor(height) then
  return nil,"Invalid framebuffer dimensions (expected integer dimensions from 1 to 4096)"
 end
 local count=width*height
 if type(pixels)~="string" or #pixels~=count then
  return nil,"Pixel buffer must be a byte string containing exactly width*height palette indices"
 end
 return count
end
-- Public conversion helper: useful for deterministic tests and alternate
-- output sinks. The returned string is tightly packed RGBA, four bytes/pixel.
function M.convert_indexed(pixels,width,height,palette)
 local count,why=validate(pixels,width,height); if not count then return nil,why end
 local lut,err=make_lut(palette); if not lut then return nil,err end
 local src=ffi.new("uint8_t[?]",count)
 local dst=ffi.new("uint8_t[?]",count*4)
 ffi.copy(src,pixels,count)
 for i=0,count-1 do
  local from=tonumber(src[i])*4
  local to=i*4
  dst[to]=lut[from]; dst[to+1]=lut[from+1]
  dst[to+2]=lut[from+2]; dst[to+3]=255
 end
 return ffi.string(dst,count*4)
end
function M.new(platform,options)
 options=options or {}
 local backend=options.backend or "software"
 if backend~="software" then
  return nil,"Video backend '"..tostring(backend).."' is not implemented yet; select software."
 end
 return setmetatable({
  platform=platform,backend=backend,frame_texture=nil,frame_w=0,frame_h=0,
  source_buffer=nil,rgba_buffer=nil,pixel_capacity=0,palette_lut=ffi.new("uint8_t[1024]"),
  palette_signature=nil
 },{__index=M})
end
local function palette_signature(palette)
 local parts={}
 for i=1,#palette do
  local c=palette[i]
  if type(c)~="table" then return nil end
  parts[#parts+1]=clamp_byte(c[1])..","..clamp_byte(c[2])..","..clamp_byte(c[3])
 end
 return table.concat(parts,";")
end
function M:upload_indexed(pixels,width,height,palette)
 local count,why=validate(pixels,width,height); if not count then return nil,why end
 local sig=type(palette)=="table" and palette_signature(palette) or nil
 if not sig or #palette<1 or #palette>256 then return nil,"Palette must contain 1 to 256 RGB entries" end
 if sig~=self.palette_signature then
  local lut,err=make_lut(palette); if not lut then return nil,err end
  ffi.copy(self.palette_lut,lut,1024)
  self.palette_signature=sig
 end
 if self.pixel_capacity<count then
  self.source_buffer=ffi.new("uint8_t[?]",count)
  self.rgba_buffer=ffi.new("uint8_t[?]",count*4)
  self.pixel_capacity=count
 end
 -- Copy the Lua byte string once, then perform the hot loop entirely over
 -- FFI pointers. No string:byte() calls or per-pixel Lua table lookups.
 ffi.copy(self.source_buffer,pixels,count)
 local src,dst,lut=self.source_buffer,self.rgba_buffer,self.palette_lut
 for i=0,count-1 do
  local from=tonumber(src[i])*4
  local to=i*4
  dst[to]=lut[from]; dst[to+1]=lut[from+1]
  dst[to+2]=lut[from+2]; dst[to+3]=255
 end
 local p=self.platform
 if not self.frame_texture or self.frame_w~=width or self.frame_h~=height then
  if self.frame_texture then p.sdl.SDL_DestroyTexture(self.frame_texture); self.frame_texture=nil end
  self.frame_texture=p.sdl.SDL_CreateTexture(p.renderer,C.SDL_PIXELFORMAT_RGBA32,C.SDL_TEXTUREACCESS_STREAMING,width,height)
  if self.frame_texture==nil then self.frame_w=0; self.frame_h=0; return nil,"Could not allocate software frame texture: "..tostring(p.sdl.SDL_GetError()) end
  -- Pixel-art output: never blend/interpolate neighbouring NES pixels.
  p.sdl.SDL_SetTextureScaleMode(self.frame_texture,0)
  self.frame_w,self.frame_h=width,height
 end
 if not p.sdl.SDL_UpdateTexture(self.frame_texture,nil,self.rgba_buffer,width*4) then
  return nil,"Could not update software frame texture: "..tostring(p.sdl.SDL_GetError())
 end
 return true
end
function M:draw_frame(destination)
 if not self.frame_texture then return false end
 local dst=destination
 if not dst then
  local w,h=ffi.new("int[1]"),ffi.new("int[1]")
  self.platform.sdl.SDL_GetWindowSize(self.platform.window,w,h)
  local ww,wh=tonumber(w[0]),tonumber(h[0])
  local scale=math.min(ww/self.frame_w,wh/self.frame_h)
  local dw,dh=math.floor(self.frame_w*scale),math.floor(self.frame_h*scale)
  dst=ffi.new("SDL_FRect",{math.floor((ww-dw)/2),math.floor((wh-dh)/2),dw,dh})
 end
 return self.platform.sdl.SDL_RenderTexture(self.platform.renderer,self.frame_texture,nil,dst)
end
function M:shutdown()
 if self.frame_texture then self.platform.sdl.SDL_DestroyTexture(self.frame_texture); self.frame_texture=nil end
 self.source_buffer=nil; self.rgba_buffer=nil; self.pixel_capacity=0
end
return M
