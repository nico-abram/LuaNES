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
    -- Windows may not replace an existing destination with os.rename. Move
    -- the old file aside first, and restore it if installing the new file fails.
    local backup_path = path .. ".bak"
    os.remove(backup_path)
    local existing = io.open(path, "rb")
    if existing then
        existing:close()
        local backed_up, backup_err = os.rename(path, backup_path)
        if not backed_up then
            os.remove(temporary_path)
            return nil, backup_err
        end
    end

    local renamed, rename_err = os.rename(temporary_path, path)
    if not renamed then
        local backup = io.open(backup_path, "rb")
        if backup then
            backup:close()
            os.rename(backup_path, path)
        end
        os.remove(temporary_path)
        return nil, rename_err
    end

    os.remove(backup_path)
    return true
end

return M