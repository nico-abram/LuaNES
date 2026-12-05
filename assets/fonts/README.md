# Font assets

Bundle licensed Noto fonts from the official Noto Fonts projects, retaining
their OFL license and copyright notices. The UI loads Noto Sans as its primary
font and registers available fallbacks with SDL_ttf.

- `NotoSans-Regular.ttf`: Latin, Turkish, Cyrillic and general UI.
- `NotoSansCJK-Regular.ttc`: Japanese, Simplified/Traditional Chinese and
  Korean fallback glyphs.
- `NotoSansArabic-Regular.ttf`: Arabic glyphs.
- `NotoSansHebrew-Regular.ttf`: optional Hebrew glyphs.

CJK/Arabic fallback files are optional at startup but required for complete
coverage of those scripts. Arabic shaping and right-to-left layout still need
testing with the exact SDL_ttf/HarfBuzz build shipped with the app.
