-- Locale catalogue shared by the standalone frontends.
-- The onboarding heading intentionally appears in every supported language
-- until the user makes the first selection.
local M = {}

M.default = "en"

M.languages = {
    { code = "en", name = "English", native = "English", direction = "ltr", choose = "Choose app language" },
    { code = "es", name = "Spanish", native = "Español", direction = "ltr", choose = "Elige el idioma de la aplicación" },
    { code = "fr", name = "French", native = "Français", direction = "ltr", choose = "Choisissez la langue de l’application" },
    { code = "pt", name = "Portuguese", native = "Português", direction = "ltr", choose = "Escolha o idioma do aplicativo" },
    { code = "ja", name = "Japanese", native = "日本語", direction = "ltr", choose = "アプリの言語を選択" },
    { code = "zh", name = "Chinese", native = "中文", direction = "ltr", choose = "选择应用语言" },
    { code = "tr", name = "Turkish", native = "Türkçe", direction = "ltr", choose = "Uygulama dilini seçin" },
    { code = "ru", name = "Russian", native = "Русский", direction = "ltr", choose = "Выберите язык приложения" },
    { code = "ar", name = "Arabic", native = "العربية", direction = "rtl", choose = "اختر لغة التطبيق" },
    { code = "ko", name = "Korean", native = "한국어", direction = "ltr", choose = "앱 언어 선택" },
}

M.by_code = {}
for _, language in ipairs(M.languages) do M.by_code[language.code] = language end

function M.get(code) return M.by_code[code] or M.by_code[M.default] end
function M.is_supported(code) return type(code) == "string" and M.by_code[code] ~= nil end

function M.get_onboarding_headings()
    local headings = {}
    for i, language in ipairs(M.languages) do
        headings[i] = { code = language.code, text = language.choose, direction = language.direction }
    end
    return headings
end

return M