-- Separate game-output window. SDL software and OpenGL renderers share the
-- indexed-frame contract; the library/settings window remains independent.
local ffi=require("ffi")
local M={}
local C={
 SDL_PIXELFORMAT_RGBA32=0x16762004, SDL_TEXTUREACCESS_STREAMING=1,
 SDL_WINDOW_OPENGL=0x00000002, SDL_WINDOW_RESIZABLE=0x00000020,
 SDL_GL_DOUBLEBUFFER=5, SDL_GL_CONTEXT_MAJOR_VERSION=17,
 SDL_GL_CONTEXT_MINOR_VERSION=18, SDL_GL_CONTEXT_PROFILE_MASK=21,
 SDL_GL_CONTEXT_PROFILE_CORE=1, SDL_GL_CONTEXT_PROFILE_COMPATIBILITY=2,
 GL_COLOR_BUFFER_BIT=0x00004000, GL_TEXTURE_2D=0x0DE1, GL_RGBA=0x1908,
 GL_UNSIGNED_BYTE=0x1401, GL_TEXTURE_MIN_FILTER=0x2801, GL_TEXTURE_MAG_FILTER=0x2800,
 GL_NEAREST=0x2600, GL_TEXTURE_WRAP_S=0x2802, GL_TEXTURE_WRAP_T=0x2803,
 GL_CLAMP_TO_EDGE=0x812F, GL_VERTEX_SHADER=0x8B31, GL_FRAGMENT_SHADER=0x8B30,
 GL_COMPILE_STATUS=0x8B81, GL_LINK_STATUS=0x8B82, GL_INFO_LOG_LENGTH=0x8B84,
 GL_ARRAY_BUFFER=0x8892, GL_STATIC_DRAW=0x88E4, GL_FLOAT=0x1406,
 GL_TRIANGLE_STRIP=5, GL_TEXTURE0=0x84C0, GL_FALSE=0,
 GL_QUADS=7, GL_PROJECTION=0x1701, GL_MODELVIEW=0x1700
}
ffi.cdef[[
typedef struct SDL_Window SDL_Window; typedef struct SDL_Renderer SDL_Renderer; typedef struct SDL_Texture SDL_Texture;
typedef void *SDL_GLContext;
SDL_Window *SDL_CreateWindow(const char*,int,int,unsigned int);
unsigned int SDL_GetWindowID(SDL_Window*);
void SDL_DestroyWindow(SDL_Window*);
void SDL_GetWindowSize(SDL_Window*,int*,int*);
bool SDL_GL_SetAttribute(int,int);
SDL_GLContext SDL_GL_CreateContext(SDL_Window*);
bool SDL_GL_MakeCurrent(SDL_Window*,SDL_GLContext);
void SDL_GL_DestroyContext(SDL_GLContext);
void SDL_GL_SwapWindow(SDL_Window*);
void *SDL_GL_GetProcAddress(const char*);
const char *SDL_GetError(void);
bool SDL_UpdateTexture(SDL_Texture*,const void*,const void*,int);
SDL_Texture *SDL_CreateTexture(SDL_Renderer*,unsigned int,int,int,int);
bool SDL_RenderTexture(SDL_Renderer*,SDL_Texture*,const void*,const void*);
bool SDL_SetTextureScaleMode(SDL_Texture*,int);
void SDL_DestroyTexture(SDL_Texture*);
bool SDL_SetRenderDrawColor(SDL_Renderer*,unsigned char,unsigned char,unsigned char,unsigned char);
bool SDL_RenderClear(SDL_Renderer*);
bool SDL_RenderPresent(SDL_Renderer*);
]]
local function err(s)
 local p=s.SDL_GetError(); return p~=nil and ffi.string(p) or "unknown SDL error"
end
local function clamp(v)
 v=tonumber(v) or 0
 if v<0 then return 0 elseif v>255 then return 255 end
 return math.floor(v)
end
local function lut_for(palette)
 if type(palette)~="table" or #palette<1 or #palette>256 then return nil,"Palette must contain 1 to 256 RGB entries" end
 local lut=ffi.new("uint8_t[1024]")
 for i=0,255 do
  local c=palette[i+1] or palette[1]
  if type(c)~="table" then return nil,"Palette entries must be {r,g,b} tables" end
  local n=i*4; lut[n]=clamp(c[1]); lut[n+1]=clamp(c[2]); lut[n+2]=clamp(c[3]); lut[n+3]=255
 end
 return lut
end
local function palette_signature(palette)
 local t={}
 for i=1,#palette do local p=palette[i]; if type(p)~="table" then return nil end; t[#t+1]=clamp(p[1])..","..clamp(p[2])..","..clamp(p[3]) end
 return table.concat(t,";")
end
local function valid(pixels,w,h)
 if type(w)~="number" or type(h)~="number" or w<1 or h<1 or w>4096 or h>4096
  or w~=math.floor(w) or h~=math.floor(h) then return nil,"Invalid framebuffer dimensions" end
 if type(pixels)~="string" or #pixels~=w*h then return nil,"Pixel buffer must contain exactly width*height palette indices" end
 return w*h
end
local function proc(s,name,signature)
 local p=s.SDL_GL_GetProcAddress(name)
 if p==nil then error("Missing OpenGL function "..name) end
 return ffi.cast(signature,p)
end
local function shader_source(backend)
 if backend=="opengl_21" then
  return [[#version 120
 varying vec2 vTexCoord;
 void main(){ gl_Position=gl_Vertex; vTexCoord=gl_MultiTexCoord0.xy; }]],
  [[#version 120
 varying vec2 vTexCoord; uniform sampler2D uFrame;
 void main(){ gl_FragColor=texture2D(uFrame,vTexCoord); }]]
 end
 local version=backend=="opengl_46" and "460" or "330"
 return "#version "..version.." core\nlayout(location=0) in vec2 aPosition; layout(location=1) in vec2 aTexCoord; out vec2 vTexCoord; void main(){vTexCoord=aTexCoord;gl_Position=vec4(aPosition,0.0,1.0);}",
 "#version "..version.." core\nin vec2 vTexCoord; out vec4 fragColor; uniform sampler2D uFrame; void main(){fragColor=texture(uFrame,vTexCoord);}"
end
local function init_gl(self)
 local s=self.platform.sdl
 local g={}
 local function P(n,t) g[n]=proc(s,"gl"..n,t) end
 P("ClearColor","void(*)(float,float,float,float)")
 P("Clear","void(*)(unsigned int)")
 P("Viewport","void(*)(int,int,int,int)")
 P("GenTextures","void(*)(int,unsigned int*)")
 P("BindTexture","void(*)(unsigned int,unsigned int)")
 P("TexParameteri","void(*)(unsigned int,unsigned int,int)")
 P("TexImage2D","void(*)(unsigned int,int,int,int,int,int,unsigned int,unsigned int,const void*)")
 P("TexSubImage2D","void(*)(unsigned int,int,int,int,int,int,unsigned int,unsigned int,const void*)")
 P("ActiveTexture","void(*)(unsigned int)")
 P("CreateShader","unsigned int(*)(unsigned int)")
 P("ShaderSource","void(*)(unsigned int,int,const char**,const int*)")
 P("CompileShader","void(*)(unsigned int)")
 P("GetShaderiv","void(*)(unsigned int,unsigned int,int*)")
 P("GetShaderInfoLog","void(*)(unsigned int,int,int*,char*)")
 P("CreateProgram","unsigned int(*)(void)")
 P("AttachShader","void(*)(unsigned int,unsigned int)")
 P("LinkProgram","void(*)(unsigned int)")
 P("GetProgramiv","void(*)(unsigned int,unsigned int,int*)")
 P("GetProgramInfoLog","void(*)(unsigned int,int,int*,char*)")
 P("UseProgram","void(*)(unsigned int)")
 P("GetUniformLocation","int(*)(unsigned int,const char*)")
 P("Uniform1i","void(*)(int,int)")
 if self.backend~="opengl_21" then
  P("GenVertexArrays","void(*)(int,unsigned int*)"); P("BindVertexArray","void(*)(unsigned int)")
  P("GenBuffers","void(*)(int,unsigned int*)"); P("BindBuffer","void(*)(unsigned int,unsigned int)")
  P("BufferData","void(*)(unsigned int,int,const void*,unsigned int))
  P("EnableVertexAttribArray","void(*)(unsigned int)")
  P("VertexAttribPointer","void(*)(unsigned int,int,unsigned int,unsigned char,int,const void*)")
  P("DrawArrays","void(*)(unsigned int,int,int)")
 else
  P("Begin","void(*)(unsigned int)"); P("End","void(*)(void)")
  P("TexCoord2f","void(*)(float,float)"); P("Vertex2f","void(*)(float,float)")
  P("MatrixMode","void(*)(unsigned int)"); P("LoadIdentity","void(*)(void)")
 end
 local vs,fs=shader_source(self.backend)
 local function compile(kind,src)
  local id=g.CreateShader(kind); local csrc=ffi.new("const char*[1]",src)
  g.ShaderSource(id,1,csrc,nil); g.CompileShader(id)
  local ok=ffi.new("int[1]"); g.GetShaderiv(id,C.GL_COMPILE_STATUS,ok)
  if ok[0]==0 then
   local n=ffi.new("int[1]"); g.GetShaderiv(id,C.GL_INFO_LOG_LENGTH,n)
   local log=ffi.new("char[?]",math.max(1,n[0])); g.GetShaderInfoLog(id,n[0],nil,log)
   error("GLSL compile failed: "..ffi.string(log))
  end
  return id
 end
 local v=compile(C.GL_VERTEX_SHADER,vs); local f=compile(C.GL_FRAGMENT_SHADER,fs)
 local program=g.CreateProgram(); g.AttachShader(program,v); g.AttachShader(program,f); g.LinkProgram(program)
 local linked=ffi.new("int[1]"); g.GetProgramiv(program,C.GL_LINK_STATUS,linked)
 if linked[0]==0 then
  local n=ffi.new("int[1]"); g.GetProgramiv(program,C.GL_INFO_LOG_LENGTH,n)
  local log=ffi.new("char[?]",math.max(1,n[0])); g.GetProgramInfoLog(program,n[0],nil,log)
  error("GLSL link failed: "..ffi.string(log))
 end
 self.gl=g; self.gl_program=program; self.gl_uniform=g.GetUniformLocation(program,"uFrame")
 g.GenTextures(1,self.gl_texture); g.BindTexture(C.GL_TEXTURE_2D,self.gl_texture[0])
 g.TexParameteri(C.GL_TEXTURE_2D,C.GL_TEXTURE_MIN_FILTER,C.GL_NEAREST)
 g.TexParameteri(C.GL_TEXTURE_2D,C.GL_TEXTURE_MAG_FILTER,C.GL_NEAREST)
 g.TexParameteri(C.GL_TEXTURE_2D,C.GL_TEXTURE_WRAP_S,C.GL_CLAMP_TO_EDGE)
 g.TexParameteri(C.GL_TEXTURE_2D,C.GL_TEXTURE_WRAP_T,C.GL_CLAMP_TO_EDGE)
 if self.backend=="opengl_21" then
  g.MatrixMode(C.GL_PROJECTION); g.LoadIdentity(); g.MatrixMode(C.GL_MODELVIEW); g.LoadIdentity()
 else
  local vertices=ffi.new("float[16]",-1,-1,0,1, 1,-1,1,1, -1,1,0,0, 1,1,1,0)
  g.GenVertexArrays(1,self.gl_vao); g.BindVertexArray(self.gl_vao[0])
  g.GenBuffers(1,self.gl_vbo); g.BindBuffer(C.GL_ARRAY_BUFFER,self.gl_vbo[0])
  g.BufferData(C.GL_ARRAY_BUFFER,ffi.sizeof(vertices),vertices,C.GL_STATIC_DRAW)
  g.EnableVertexAttribArray(0); g.VertexAttribPointer(0,2,C.GL_FLOAT,C.GL_FALSE,16,nil)
  g.EnableVertexAttribArray(1); g.VertexAttribPointer(1,2,C.GL_FLOAT,C.GL_FALSE,16,ffi.cast("void*",8))
 end
 g.UseProgram(program); g.Uniform1i(self.gl_uniform,0)
end
function M.convert_indexed(pixels,width,height,palette)
 local count,why=valid(pixels,width,height); if not count then return nil,why end
 local lut,err=lut_for(palette); if not lut then return nil,err end
 local src=ffi.new("uint8_t[?]",count); local dst=ffi.new("uint8_t[?]",count*4)
 ffi.copy(src,pixels,count)
 for i=0,count-1 do local a=tonumber(src[i])*4; local b=i*4; dst[b]=lut[a]; dst[b+1]=lut[a+1]; dst[b+2]=lut[a+2]; dst[b+3]=255 end
 return ffi.string(dst,count*4)
end
function M.new(platform,options)
 options=options or {}
 local backend=options.backend or "software"
 if backend~="software" and backend~="opengl_21" and backend~="opengl_33" and backend~="opengl_46" then
  return nil,"Unsupported video backend: "..tostring(backend)
 end
 local self=setmetatable({platform=platform,backend=backend,frame_texture=nil,frame_w=0,frame_h=0,
  palette_lut=ffi.new("uint8_t[1024]"),source_buffer=nil,rgba_buffer=nil,pixel_capacity=0,
  game_window=nil,game_window_id=nil,gl_context=nil,gl_texture=ffi.new("unsigned int[1]"),
  gl_vao=ffi.new("unsigned int[1]"),gl_vbo=ffi.new("unsigned int[1]"),palette_key=nil},{__index=M})
 local s=platform.sdl
 if backend=="software" then
  local w=s.SDL_CreateWindow("LuaNESPlus — Game",768,720,C.SDL_WINDOW_RESIZABLE)
  if w==nil then return nil,"Game window: "..err(s) end
  self.game_window=w; self.game_window_id=tonumber(s.SDL_GetWindowID(w))
  self.game_renderer=s.SDL_CreateRenderer(w,"software")
  if self.game_renderer==nil then s.SDL_DestroyWindow(w); return nil,"Game renderer: "..err(s) end
 else
  local major,minor,profile=2,1,C.SDL_GL_CONTEXT_PROFILE_COMPATIBILITY
  if backend=="opengl_33" then major,minor,profile=3,3,C.SDL_GL_CONTEXT_PROFILE_CORE end
  if backend=="opengl_46" then major,minor,profile=4,6,C.SDL_GL_CONTEXT_PROFILE_CORE end
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_MAJOR_VERSION,major)
  s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_MINOR_VERSION,minor)
  if backend~="opengl_21" then s.SDL_GL_SetAttribute(C.SDL_GL_CONTEXT_PROFILE_MASK,profile) end
  s.SDL_GL_SetAttribute(C.SDL_GL_DOUBLEBUFFER,1)
  local w=s.SDL_CreateWindow("LuaNESPlus — Game",768,720,C.SDL_WINDOW_OPENGL+C.SDL_WINDOW_RESIZABLE)
  if w==nil then return nil,"OpenGL game window: "..err(s) end
  self.game_window=w; self.game_window_id=tonumber(s.SDL_GetWindowID(w))
  local ctx=s.SDL_GL_CreateContext(w)
  if ctx==nil then s.SDL_DestroyWindow(w); return nil,"Could not create "..backend.." context: "..err(s) end
  self.gl_context=ctx
  if not s.SDL_GL_MakeCurrent(w,ctx) then s.SDL_GL_DestroyContext(ctx); s.SDL_DestroyWindow(w); return nil,"Could not activate OpenGL context: "..err(s) end
  local ok,why=pcall(init_gl,self)
  if not ok then s.SDL_GL_DestroyContext(ctx); s.SDL_DestroyWindow(w); return nil,tostring(why) end
 end
 return self
end
function M:upload_indexed(pixels,width,height,palette)
 local count,why=valid(pixels,width,height); if not count then return nil,why end
 local key=type(palette)=="table" and palette_signature(palette) or nil
 if not key or #palette<1 or #palette>256 then return nil,"Palette must contain 1 to 256 RGB entries" end
 if key~=self.palette_key then
  local lut,err=lut_for(palette); if not lut then return nil,err end
  ffi.copy(self.palette_lut,lut,1024); self.palette_key=key
 end
 if self.pixel_capacity<count then
  self.source_buffer=ffi.new("uint8_t[?]",count); self.rgba_buffer=ffi.new("uint8_t[?]",count*4)
  self.pixel_capacity=count
 end
 ffi.copy(self.source_buffer,pixels,count)
 local src,dst,pal=self.source_buffer,self.rgba_buffer,self.palette_lut
 for i=0,count-1 do
  local a=tonumber(src[i])*4; local b=i*4
  dst[b]=pal[a]; dst[b+1]=pal[a+1]; dst[b+2]=pal[a+2]; dst[b+3]=255
 end
 self.frame_w,self.frame_h=width,height
 if self.backend=="software" then
  local s=self.platform.sdl
  if not self.frame_texture then
   self.frame_texture=s.SDL_CreateTexture(self.game_renderer,0x16762004,1,width,height)
   if self.frame_texture==nil then return nil,"Could not create game texture: "..err(s) end
   s.SDL_SetTextureScaleMode(self.frame_texture,0)
  end
  if not s.SDL_UpdateTexture(self.frame_texture,nil,dst,width*4) then return nil,"Could not upload game frame: "..err(s) end
 else
  local g=self.gl; g.BindTexture(C.GL_TEXTURE_2D,self.gl_texture[0])
  if not self.gl_alloc_w or self.gl_alloc_w~=width or self.gl_alloc_h~=height then
   g.TexImage2D(C.GL_TEXTURE_2D,0,C.GL_RGBA,width,height,0,C.GL_RGBA,C.GL_UNSIGNED_BYTE,dst)
   self.gl_alloc_w,self.gl_alloc_h=width,height
  else g.TexSubImage2D(C.GL_TEXTURE_2D,0,0,0,width,height,C.GL_RGBA,C.GL_UNSIGNED_BYTE,dst) end
 end
 return true
end
function M:draw_frame()
 if not self.game_window then return false end
 local s=self.platform.sdl
 if self.backend=="software" then
  s.SDL_SetRenderDrawColor(self.game_renderer,0,0,0,255); s.SDL_RenderClear(self.game_renderer)
  if self.frame_texture then
   local w,h=ffi.new("int[1]"),ffi.new("int[1]"); s.SDL_GetWindowSize(self.game_window,w,h)
   if w[0]<=0 or h[0]<=0 then return true end
   local scale=math.min(w[0]/self.frame_w,h[0]/self.frame_h)
   local dw,dh=math.floor(self.frame_w*scale),math.floor(self.frame_h*scale)
   local dst=ffi.new("SDL_FRect",{(w[0]-dw)/2,(h[0]-dh)/2,dw,dh})
   s.SDL_RenderTexture(self.game_renderer,self.frame_texture,nil,dst)
  end
  s.SDL_RenderPresent(self.game_renderer)
 else
  s.SDL_GL_MakeCurrent(self.game_window,self.gl_context)
  local w,h=ffi.new("int[1]"),ffi.new("int[1]"); s.SDL_GetWindowSize(self.game_window,w,h)
  local g=self.gl
  if w[0]<=0 or h[0]<=0 then return true end
  g.Viewport(0,0,w[0],h[0]); g.ClearColor(0,0,0,1); g.Clear(C.GL_COLOR_BUFFER_BIT)
  if self.frame_w>0 and self.frame_h>0 then
   local scale=math.min(w[0]/self.frame_w,h[0]/self.frame_h)
   local rw,rh=self.frame_w*scale,self.frame_h*scale
   local x,y=(w[0]-rw)/2,(h[0]-rh)/2
   g.Viewport(math.floor(x),math.floor(y),math.floor(rw),math.floor(rh))
   g.UseProgram(self.gl_program); g.ActiveTexture(C.GL_TEXTURE0); g.BindTexture(C.GL_TEXTURE_2D,self.gl_texture[0])
   if self.backend=="opengl_21" then
    g.Begin(C.GL_QUADS)
    g.TexCoord2f(0,1); g.Vertex2f(-1,-1); g.TexCoord2f(1,1); g.Vertex2f(1,-1)
    g.TexCoord2f(1,0); g.Vertex2f(1,1); g.TexCoord2f(0,0); g.Vertex2f(-1,1); g.End()
   else g.BindVertexArray(self.gl_vao[0]); g.DrawArrays(C.GL_TRIANGLE_STRIP,0,4) end
  end
  s.SDL_GL_SwapWindow(self.game_window)
 end
 return true
end
function M:shutdown()
 local s=self.platform.sdl
 if self.frame_texture then s.SDL_DestroyTexture(self.frame_texture); self.frame_texture=nil end
 if self.game_renderer then s.SDL_DestroyRenderer(self.game_renderer); self.game_renderer=nil end
 if self.gl_context then s.SDL_GL_DestroyContext(self.gl_context); self.gl_context=nil end
 if self.game_window then s.SDL_DestroyWindow(self.game_window); self.game_window=nil end
 self.source_buffer=nil; self.rgba_buffer=nil
end
return M
