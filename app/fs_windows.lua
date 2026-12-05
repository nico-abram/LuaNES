-- Unicode-aware Win32 directory adapter (UTF-8 Lua strings <-> UTF-16 Win32).
local ffi=require("ffi")
ffi.cdef[[
typedef void *LUA_HANDLE; typedef unsigned long DWORD;
typedef struct { unsigned long low,high; } LUA_FILETIME;
typedef struct {
 unsigned long attributes; LUA_FILETIME creation,access,write;
 unsigned long size_high,size_low,reserved0,reserved1;
 unsigned short filename[260]; unsigned short alternate[14];
} LUA_FIND_DATAW;
LUA_HANDLE __stdcall FindFirstFileW(const unsigned short*,LUA_FIND_DATAW*);
int __stdcall FindNextFileW(void*,LUA_FIND_DATAW*);
int __stdcall FindClose(void*);
unsigned long __stdcall GetFileAttributesW(const unsigned short*);
int __stdcall MultiByteToWideChar(unsigned int,DWORD,const char*,int,unsigned short*,int);
int __stdcall WideCharToMultiByte(unsigned int,DWORD,const unsigned short*,int,char*,int,const char*,int*);\nLUA_HANDLE __stdcall CreateFileW(const unsigned short*,DWORD,DWORD,void*,DWORD,DWORD,void*);\nint __stdcall ReadFile(void*,void*,DWORD,DWORD*,void*);\nint __stdcall CloseHandle(void*);
]]
local k=ffi.load("kernel32")
local M={}
local function wide(s)
 local n=k.MultiByteToWideChar(65001,0,s,-1,nil,0)
 if n<=0 then return nil end
 local out=ffi.new("unsigned short[?]",n)
 if k.MultiByteToWideChar(65001,0,s,-1,out,n)<=0 then return nil end
 return out
end
local function utf8(s)
 local n=k.WideCharToMultiByte(65001,0,s,-1,nil,0,nil,nil)
 if n<=0 then return nil end
 local out=ffi.new("char[?]",n)
 if k.WideCharToMultiByte(65001,0,s,-1,out,n,nil,nil)<=0 then return nil end
 return ffi.string(out)
end
function M.list(path)
 local pattern=path:gsub("[/\\\\]+$","").."\\\\*"
 local search=wide(pattern)
 if search==nil then return {} end
 local data=ffi.new("LUA_FIND_DATAW[1]")
 local handle=k.FindFirstFileW(search,data)
 if handle==ffi.cast("void*",-1) then return {} end
 local out={}
 repeat
  local name=utf8(data[0].filename)
  if name and name~="." and name~=".." then out[#out+1]=name end
 until k.FindNextFileW(handle,data)==0
 k.FindClose(handle)
 return out
end
function M.read_file(path)\n local p=wide(path); if p==nil then return nil,"Invalid Unicode path" end\n local h=k.CreateFileW(p,0x80000000,1,nil,3,0x80,nil)\n if h==ffi.cast("void*",-1) then return nil,"Could not open file (Win32 "..tonumber(ffi.C.GetLastError())..")" end\n local chunks={}; local buf=ffi.new("char[65536]"); local n=ffi.new("unsigned long[1]")\n while true do if k.ReadFile(h,buf,65536,n,nil)==0 then k.CloseHandle(h); return nil,"ReadFile failed" end; if n[0]==0 then break end; chunks[#chunks+1]=ffi.string(buf,n[0]) end\n k.CloseHandle(h); return table.concat(chunks)\nend\nfunction M.is_directory(path)
 local p=wide(path)
 if p==nil then return false end
 local attr=k.GetFileAttributesW(p)
 if attr==0xFFFFFFFF then return false end
 return require("bit").band(tonumber(attr),0x10)~=0
end
function M.scan(root,archive_reader) return require("app.rom_catalog").scan(root,M,archive_reader) end
return M
