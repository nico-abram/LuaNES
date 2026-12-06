-- Video backend bootstrap and framebuffer upload for LuaNESPlus.
-- The NES core supplies indexed pixels (one byte per pixel) and a 64-entry RGB palette.
local ffi=require("ffi")
local M={}
local C={
 SDL_PIXELFORMAT_RGBA32=0x16762004, SDL_TEXTUREACCESS_STREAMING=1,
 SDL_WINDOW_OPENGL=0x00000002,
 SDL_GL_CONTEXT_PROFILE_CORE=0x0001, SDL_GL_CONTEXT_PROFILE_COMPATIBILITY=0x0002,
 SDL_GL_CONTEXT_MAJOR_VERSION=17, SDL_GL_CONTEXT_MINOR_VERSION=18,
 SDL_GL_CONTEXT_PROFILE_MASK=21, SDL_GL_DOUBLEBUFFER=5
}
ffi.cdef[[
typedef struct SDL_Window SDL_Window; typedef struct SDL_Renderer SDL_Renderer; typedef struct SDL_Texture SDL_Texture;
typedef void *SDL_GLContext;
bool SDL_GL_SetAttribute(int,int);
SDL_GLContext SDL_GL_CreateContext(SDL_Window*);
bool SDL_GL_MakeCurrent(SDL_Window*,SDL_GLContext);
void SDL_GL_DestroyContext(SDL_GLContext);
void SDL_GL_SwapWindow(SDL_Window*);
void SDL_GL_GetDrawableSize(SDL_Window*,int*,int*);
bool SDL_UpdateTexture(SDL_Texture*,const void*,const void*,int);
SDL_Texture *SDL_CreateTexture(SDL_Renderer*,unsigned int,int,int,int);
bool SDL_RenderTexture(SDL_Renderer*,SDL_Texture*,const void*,const void*);
bool SDL_SetRenderVSync(SDL_Renderer*,int);
]]
local function err(sdl)
 local p=sdl.SDL_GetError()
 return p~=nil and ffi.string(p) or "unknown SDL error"
end
function M.new(platform,options)
 options=options or {}
 local backend=options.backend or "software"
 local self=setmetatable({platform=platform,backend=backend,frame_texture=nil,frame_w=0,frame_h=0,
  gl_context=nil,warning=nil,glsl_version=nil}, {__index=M})
 if backend=="software" then return self end
 if backend=="opengl_21" then
  self.warning="OpenGL 2.1 is legacy and severely outdated. Use only if OpenGL 3.3/4.6 is unavailable."
  local s=platform.sdl
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_MAJOR_VERSION,2)
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_MINOR_VERSION,1)
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_PROFILE_MASK,C.SDL_GL_CONTEXT_PROFILE_COMPATIBILITY)
  s.SDL_GL_SetAttribute(C.SDL_GL_DOUBLEBUFFER,1)
 elseif backend=="opengl_33" or backend=="opengl_46" then
  local s=platform.sdl
  local major,minor=backend=="opengl_46" and 4 or 3,backend=="opengl_46" and 6 or 3
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_MAJOR_VERSION,major)
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_MINOR_VERSION,minor)
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_PROFILE_MASK,C.SDL_GL_CONTEXT_PROFILE_CORE)
  s.SDL_GL_SetAttribute(C.SDL_GL_DOUBLEBUFFER,1)
  self.glsl_version=backend=="opengl_46" and "#version 460 core" or "#version 330 core"
 else return nil,"Unknown video backend: "..tostring(backend) end
 local ctx=platform.sdl.SDL_GL_CreateContext(platform.window)
 if ctx==nil then return nil,"Could not create "..backend.." context: "..err(platform.sdl) end
 self.gl_context=ctx
 platform.sdl.SDL_GL_MakeCurrent(platform.window,ctx)
 return self
end
function M:upload_indexed(pixels,width,height,palette)
 if self.backend~="software" then
  return nil,"Indexed framebuffer upload is currently implemented by the software backend; OpenGL shader/framebuffer presentation is the next renderer step."
 end
 if type(width)~="number" or type(height)~="number" or width<1 or height<1 or width>4096 or height>4096 then
  return nil,"Invalid framebuffer dimensions"
 end
 if type(palette)~="table" or #palette<1 or #palette>256 then return nil,"Palette must contain 1 to 256 RGB entries" end
 local count=width*height
 local src=type(pixels)=="string" and pixels or nil
 if not src or #src<count then return nil,"Pixel buffer must be a byte string with at least width*height palette indices" end
 local rgba=ffi.new("uint8_t[?]",count*4)
 for i=0,count-1 do
  local index=src:byte(i+1)+1
  local color=palette[index] or palette[1]
  local o=i*4
  rgba[o]=color[1] or 0; rgba[o+1]=color[2] or 0; rgba[o+2]=color[3] or 0; rgba[o+3]=255
 end
 local p=self.platform
 if not self.frame_texture or self.frame_w~=width or self.frame_h~=height then
  if self.frame_texture then p.sdl.SDL_DestroyTexture(self.frame_texture) end
  self.frame_texture=p.sdl.SDL_CreateTexture(p.renderer,C.SDL_PIXELFORMAT_RGBA32,C.SDL_TEXTUREACCESS_STREAMING,width,height)
  if self.frame_texture==nil then self.frame_w=0; self.frame_h=0; return nil,"Could not allocate software frame texture: "..err(p.sdl) end
  self.frame_w,self.frame_h=width,height
 end
 if not p.sdl.SDL_UpdateTexture(self.frame_texture,nil,rgba,width*4) then return nil,"Could not update software frame texture: "..err(p.sdl) end
 return true
end
function M:draw_frame(dst)
 if not self.frame_texture then return false end
 if self.backend~="software" then return nil,"OpenGL presentation is not yet connected" end
 if not dst then
  local w,h=ffi.new("int[1]"),ffi.new("int[1]")
  self.platform.sdl.SDL_GetWindowSize(self.platform.window,w,h)
  dst=ffi.new("SDL_FRect",{0,0,w[0],h[0]})
 end
 return self.platform.sdl.SDL_RenderTexture(self.platform.renderer,self.frame_texture,nil,dst)
end
function M:shutdown()
 if self.frame_texture then self.platform.sdl.SDL_DestroyTexture(self.frame_texture); self.frame_texture=nil end
 if self.gl_context then self.platform.sdl.SDL_GL_DestroyContext(self.gl_context); self.gl_context=nil end
end
return M
