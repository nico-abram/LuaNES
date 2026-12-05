-- ROM discovery over an injected filesystem and archive reader.
-- Archive readers list members without extracting them. Extraction is deferred
-- until a user selects a member, avoiding bulk extraction of untrusted archives.
local Formats = require("app.rom_formats")
local M = {}
local function join(a, b)
    local sep = a:find("\\", 1, true) and "\\" or "/"
    return a:gsub("[/\\\\]+$", "") .. sep .. b
end
function M.scan(root, fs, archive_reader)
    assert(type(root) == "string" and root ~= "", "games directory is required")
    assert(type(fs) == "table" and type(fs.list) == "function", "filesystem.list is required")
    local results, errors = {}, {}
    local ok, entries = pcall(fs.list, root)
    if not ok or type(entries) ~= "table" then
        return results, { "Unable to read games directory: " .. tostring(entries) }
    end
    table.sort(entries, function(a, b) return tostring(a):lower() < tostring(b):lower() end)
    for _, entry in ipairs(entries) do
        local path = join(root, entry)
        if fs.is_directory and fs.is_directory(path) then
            -- Initial library indexing is intentionally one directory deep.
        elseif Formats.is_rom(path) then
            results[#results + 1] = { path = path, kind = "rom", extension = Formats.extension(path) }
        elseif Formats.is_archive(path) then
            if archive_reader and type(archive_reader.list) == "function" then
                local archive_ok, members = pcall(archive_reader.list, path)
                if archive_ok and type(members) == "table" then
                    for _, member in ipairs(members) do
                        if Formats.is_rom(member) then
                            results[#results + 1] = {
                                path = path, member = member, kind = "archive_rom",
                                extension = Formats.extension(member)
                            }
                        end
                    end
                else
                    errors[#errors + 1] = "Could not inspect archive " .. path .. ": " .. tostring(members)
                end
            else
                errors[#errors + 1] = "Archive reader is not configured for " .. path
            end
        end
    end
    table.sort(results, function(a, b)
        return (a.member or a.path):lower() < (b.member or b.path):lower()
    end)
    return results, errors
end
return M
