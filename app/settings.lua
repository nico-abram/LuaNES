-- Small, dependency-free settings persistence for the standalone app.
-- The frontend supplies the per-user settings path (never the install folder).
local i18n = require("app.i18n")
local M = {}

function M.load(path)
    if type(path) ~= "string" or path == "" then return { language = nil, first_run = true } end
    local file = io.open(path, "rb")
    if not file then return { language = nil, first_run = true } end
    local language = file:read("*l")
    file:close()
    if not i18n.is_supported(language) then return { language = nil, first_run = true } end
    return { language = language, first_run = false }
end

function M.save_language(path, language)
    if type(path) ~= "string" or path == "" then return nil, "A settings path is required" end
    if not i18n.is_supported(language) then return nil, "Unsupported language code" end
    local temporary_path = path .. ".tmp"
    local file, err = io.open(temporary_path, "wb")
    if not file then return nil, err end
    local ok, write_err = file:write(language, "\n")
    if not ok then file:close(); os.remove(temporary_path); return nil, write_err end
    local close_ok, close_err = file:close()
    if close_ok == nil then os.remove(temporary_path); return nil, close_err end
    -- Windows may not replace an existing destination with os.rename.
    os.remove(path)
    local renamed, rename_err = os.rename(temporary_path, path)
    if not renamed then os.remove(temporary_path); return nil, rename_err end
    return true
end

return M