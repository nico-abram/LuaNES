-- First-run setup state machine. SDL3 GUI code owns drawing and native dialogs.
local i18n = require("app.i18n")
local Settings = require("app.settings")
local Setup = {}
Setup.__index = Setup
function Setup.new(settings_path)
    local saved = Settings.load(settings_path)
    local stage = saved.language and saved.games_directory and "complete"
        or (saved.language and "games_directory" or "language")
    return setmetatable({
        settings_path = settings_path, language = saved.language,
        games_directory = saved.games_directory, preferences = saved.preferences, stage = stage,
        headings = i18n.get_onboarding_headings(), languages = i18n.languages,
    }, Setup)
end
function Setup:choose_language(code)
    if self.stage ~= "language" then return nil, "Language selection is not active" end
    if not i18n.is_supported(code) then return nil, "Unsupported language" end
    -- Save immediately so closing the wizard does not discard the language choice.
    local ok, err = Settings.save(self.settings_path, {
        language = code, games_directory = self.games_directory, preferences = self.preferences
    })
    if not ok then return nil, err end
    self.language, self.stage = code, "games_directory"
    return true
end
function Setup:choose_games_directory(path, is_directory)
    if self.stage ~= "games_directory" then return nil, "Directory selection is not active" end
    if type(path) ~= "string" or path == "" then return nil, "Choose a games directory" end
    if is_directory and not is_directory(path) then return nil, "The selected path is not a directory" end
    self.games_directory = path
    return true
end
function Setup:finish()
    if not self.language or not i18n.is_supported(self.language) then return nil, "Choose a language first" end
    if not self.games_directory or self.games_directory == "" then return nil, "Choose a games directory first" end
    local ok, err = Settings.save(self.settings_path, {
        language = self.language, games_directory = self.games_directory, preferences = self.preferences
    })
    if not ok then return nil, err end
    self.stage = "complete"
    return true
end
function Setup:get_language() return i18n.get(self.language) end
return Setup
