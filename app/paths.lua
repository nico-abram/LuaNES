-- Windows per-user paths. Mutable settings live under %APPDATA%.
local M = {}
function M.get_app_data_dir()
    local root = os.getenv("APPDATA")
    if not root or root == "" then return nil, "APPDATA is not set" end
    return root .. "\\LuaNESPlus"
end
function M.ensure_directory(path)
    if package.config:sub(1, 1) ~= "\\" then return nil, "Windows is the supported standalone target" end
    local ok, ffi = pcall(require, "ffi")
    if not ok then return nil, "LuaJIT FFI is required" end
    local bitlib = require("bit")
    ffi.cdef[[
        int __stdcall CreateDirectoryA(const char *path, void *security);
        unsigned long __stdcall GetFileAttributesA(const char *path);
    ]]
    local created = ffi.C.CreateDirectoryA(path, nil)
    if created ~= 0 then return true end
    local attributes = ffi.C.GetFileAttributesA(path)
    if attributes ~= 0xFFFFFFFF and bitlib.band(tonumber(attributes), 0x10) ~= 0 then return true end
    return nil, "Could not create or access the AppData directory"
end
function M.get_settings_path()
    local directory, err = M.get_app_data_dir()
    if not directory then return nil, err end
    local ok, create_err = M.ensure_directory(directory)
    if not ok then return nil, create_err end
    return directory .. "\\settings.ini"
end
return M
