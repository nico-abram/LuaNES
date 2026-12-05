-- Supported game image and archive extensions.
local M = {}
M.rom_extensions = { nes = true, fds = true, nez = true, unf = true, unif = true }
M.archive_extensions = { zip = true, rar = true, ["7z"] = true }
function M.extension(path)
    if type(path) ~= "string" then return nil end
    local name = path:gsub("[/\\\\]", "/"):match("([^/]+)$") or path
    local ext = name:match("%.([^%.]+)$")
    return ext and ext:lower() or nil
end
function M.classify(path)
    local ext = M.extension(path)
    if M.rom_extensions[ext] then return "rom" end
    if M.archive_extensions[ext] then return "archive" end
    return nil
end
function M.is_rom(path) return M.classify(path) == "rom" end
function M.is_archive(path) return M.classify(path) == "archive" end
return M
