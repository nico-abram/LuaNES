-- UI-independent first-run language selection model.
-- SDL2 (or another frontend) is responsible for drawing and input.
local i18n = require("app.i18n")
local Settings = require("app.settings")
local Screen = {}
Screen.__index = Screen

function Screen.new(settings_path)
    local settings = Settings.load(settings_path)
    return setmetatable({
        settings_path = settings_path, selected = settings.language,
        first_run = settings.first_run, headings = i18n.get_onboarding_headings(),
        languages = i18n.languages,
    }, Screen)
end

function Screen:choose(code)
    if not i18n.is_supported(code) then return nil, "Unsupported language" end
    local ok, err = Settings.save_language(self.settings_path, code)
    if not ok then return nil, err end
    self.selected, self.first_run = code, false
    return true
end

function Screen:get_language() return i18n.get(self.selected) end
return Screen