-- Per-user settings. Windows paths are UTF-8 in Lua and converted to UTF-16
-- for Win32 file APIs so non-ASCII Windows usernames work correctly.
local i18n=require("app.i18n")
local UI=require("app.ui_state")
local M={}
local function encode(v)
 return (tostring(v):gsub("%%","%%25"):gsub("\r","%%0D"):gsub("\n","%%0A"):gsub("=","%%3D"))
end
local function decode(v)
 return (v:gsub("%%(%x%x)",function(h) return string.char(tonumber(h,16)) end))
end
local function defaults()
 return {language=nil,games_directory=nil,first_run=true,preferences=UI.defaults_copy()}
end
local win
local function windows_api()
 if win then return win end
 local ffi=require("ffi")
 ffi.cdef[[
 int __stdcall MultiByteToWideChar(unsigned int,unsigned long,const char*,int,unsigned short*,int);
 void *__stdcall CreateFileW(const unsigned short*,unsigned long,unsigned long,void*,unsigned long,unsigned long,void*);
 int __stdcall ReadFile(void*,void*,unsigned long,unsigned long*,void*);
 int __stdcall WriteFile(void*,const void*,unsigned long,unsigned long*,void*);
 int __stdcall CloseHandle(void*);
 int __stdcall MoveFileExW(const unsigned short*,const unsigned short*,unsigned long);
 int __stdcall DeleteFileW(const unsigned short*);
 unsigned long __stdcall GetLastError(void);
 ]]
 local k=ffi.load("kernel32")
 local function wide(s)
  local n=k.MultiByteToWideChar(65001,0,s,-1,nil,0)
  if n<=0 then return nil end
  local out=ffi.new("unsigned short[?]",n)
  if k.MultiByteToWideChar(65001,0,s,-1,out,n)<=0 then return nil end
  return out
 end
 win={ffi=ffi,k=k,wide=wide}
 return win
end
local function read_file(path)
 if package.config:sub(1,1)~="\\" then
  local f=io.open(path,"rb"); if not f then return nil end
  local data=f:read("*a"); f:close(); return data
 end
 local w=windows_api(); local p=w.wide(path)
 if not p then return nil,"Could not convert settings path to UTF-16" end
 local h=w.k.CreateFileW(p,0x80000000,1,nil,3,0x80,nil)
 if h==w.ffi.cast("void*",-1) then return nil,"Could not open settings file (Win32 "..tonumber(w.k.GetLastError())..")" end
 local chunks={}; local buffer=w.ffi.new("char[4096]"); local count=w.ffi.new("unsigned long[1]")
 while true do
  if w.k.ReadFile(h,buffer,4096,count,nil)==0 then
   w.k.CloseHandle(h); return nil,"Could not read settings file (Win32 "..tonumber(w.k.GetLastError())..")"
  end
  if count[0]==0 then break end
  chunks[#chunks+1]=w.ffi.string(buffer,count[0])
 end
 w.k.CloseHandle(h)
 return table.concat(chunks)
end
local function write_atomic(path,data)
 if package.config:sub(1,1)~="\\" then
  local tmp=path..".tmp"; local f,err=io.open(tmp,"wb")
  if not f then return nil,err end
  local ok,why=f:write(data); if not ok then f:close(); os.remove(tmp); return nil,why end
  local closed,close_err=f:close(); if closed==nil then os.remove(tmp); return nil,close_err end
  local backup=path..".bak"; os.remove(backup)
  local old=io.open(path,"rb")
  if old then old:close(); local moved,move_err=os.rename(path,backup); if not moved then os.remove(tmp); return nil,move_err end end
  local moved,move_err=os.rename(tmp,path)
  if not moved then if old then os.rename(backup,path) end; os.remove(tmp); return nil,move_err end
  os.remove(backup); return true
 end
 local w=windows_api(); local tmp=path..".tmp"; local p=w.wide(tmp)
 if not p then return nil,"Could not convert temporary settings path to UTF-16" end
 local h=w.k.CreateFileW(p,0x40000000,0,nil,2,0x80,nil)
 if h==w.ffi.cast("void*",-1) then return nil,"Could not create temporary settings file (Win32 "..tonumber(w.k.GetLastError())..")" end
 local written=w.ffi.new("unsigned long[1]")
 local bytes=w.ffi.cast("const char*",data)
 local ok=w.k.WriteFile(h,bytes,#data,written,nil)
 local close_ok=w.k.CloseHandle(h)
 if ok==0 or tonumber(written[0])~=#data or close_ok==0 then
  w.k.DeleteFileW(p)
  return nil,"Could not write temporary settings file"
 end
 local target=w.wide(path)
 if not target then w.k.DeleteFileW(p); return nil,"Could not convert settings path to UTF-16" end
 if w.k.MoveFileExW(p,target,0x1+0x8)==0 then
  local code=tonumber(w.k.GetLastError()); w.k.DeleteFileW(p)
  return nil,"Could not replace settings file (Win32 "..code..")"
 end
 return true
end
function M.load(path)
 local result=defaults()
 if type(path)~="string" or path=="" then return result end
 local data=read_file(path)
 if not data then return result end
 local first=data:match("([^\r\n]*)") or ""
 if first:sub(1,9)~="version=1" then
  if i18n.is_supported(first) then result.language=first end
 else
  for line in data:gmatch("[^\r\n]+") do
   local key,value=line:match("^([%w_]+)=(.*)$")
   if key=="language" then
    value=decode(value); if i18n.is_supported(value) then result.language=value end
   elseif key=="games_directory" then
    result.games_directory=decode(value); if result.games_directory=="" then result.games_directory=nil end
   elseif key and key:sub(1,5)=="pref_" then
    local pref=key:sub(6)
    if pref=="audio_rate" then result.preferences.audio_rate=tonumber(value)
    elseif pref=="volume" then result.preferences.volume=tonumber(value)
    else result.preferences[pref]=decode(value) end
   elseif key and key:sub(1,5)=="bind_" then
    result.preferences.bindings[key:sub(6)]=decode(value)
   end
  end
 end
 result.preferences=UI.validate(result.preferences)
 result.first_run=not (result.language and result.games_directory)
 return result
end
function M.save(path,values)
 if type(path)~="string" or path=="" then return nil,"A settings path is required" end
 values=values or {}
 if not i18n.is_supported(values.language) then return nil,"Unsupported language code" end
 if values.games_directory~=nil and (type(values.games_directory)~="string" or values.games_directory=="") then
  return nil,"Games directory must be a non-empty path"
 end
 local p=UI.validate(values.preferences)
 local lines={
  "version=1","language="..encode(values.language),
  "games_directory="..encode(values.games_directory or ""),
  "pref_execution_mode="..encode(p.execution_mode),
  "pref_audio_backend="..encode(p.audio_backend),
  "pref_audio_rate="..tostring(p.audio_rate),"pref_volume="..tostring(p.volume),
  "pref_input_backend="..encode(p.input_backend),"pref_video_backend="..encode(p.video_backend),
  "bind_up="..encode(p.bindings.up),"bind_down="..encode(p.bindings.down),
  "bind_left="..encode(p.bindings.left),"bind_right="..encode(p.bindings.right),
  "bind_select="..encode(p.bindings.select),"bind_start="..encode(p.bindings.start),
  "bind_b="..encode(p.bindings.b),"bind_a="..encode(p.bindings.a),
 }
 return write_atomic(path,table.concat(lines,"\n").."\n")
end
return M
