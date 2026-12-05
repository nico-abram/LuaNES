-- Synchronous Unicode Windows folder picker. Avoids a cross-thread Lua
-- callback: SDL's native folder-dialog callback is permitted to run off-thread.
local ffi=require("ffi")
ffi.cdef[[
typedef unsigned short WCHAR; typedef long HRESULT;
typedef struct {
 void *hwndOwner; void *pidlRoot; WCHAR *displayName; const WCHAR *title;
 unsigned int flags; void *callback; long lParam; int image;
} BROWSEINFOW;
HRESULT __stdcall CoInitializeEx(void*,unsigned long);
void __stdcall CoUninitialize(void);
void *__stdcall SHBrowseForFolderW(BROWSEINFOW*);
int __stdcall SHGetPathFromIDListW(void*,WCHAR*);
void __stdcall CoTaskMemFree(void*);
int __stdcall WideCharToMultiByte(unsigned int,unsigned long,const WCHAR*,int,char*,int,const char*,int*);
]]
local shell=ffi.load("shell32"); local ole=ffi.load("ole32"); local kernel=ffi.load("kernel32")
local M={}
function M.choose()
 local initialized=ole.CoInitializeEx(nil,2)
 local should_uninit=initialized>=0
 local display=ffi.new("WCHAR[260]")
 local info=ffi.new("BROWSEINFOW")
 info.displayName=display
 info.title=ffi.cast("const WCHAR*",nil)
 info.flags=0x1+0x40 -- BIF_RETURNONLYFSDIRS | BIF_NEWDIALOGSTYLE
 local pidl=shell.SHBrowseForFolderW(info)
 local path
 if pidl~=nil then
  local wide=ffi.new("WCHAR[260]")
  if shell.SHGetPathFromIDListW(pidl,wide)~=0 then
   local bytes=ffi.new("char[1040]")
   local count=kernel.WideCharToMultiByte(65001,0,wide,-1,bytes,1040,nil,nil)
   if count>0 then path=ffi.string(bytes) end
  end
  ole.CoTaskMemFree(pidl)
 end
 if should_uninit then ole.CoUninitialize() end
 return path
end
return M
