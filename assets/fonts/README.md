# Font assets

The setup screen contains Latin, Cyrillic, Japanese, Simplified Chinese,
Turkish, Arabic, and Korean text. Bundle licensed Noto font files in this
folder:

- NotoSans-Regular.ttf — Latin, Cyrillic and general UI text
- NotoSansCJK-Regular.ttc — Japanese and Chinese fallback glyphs
- NotoNaskhArabic-Regular.ttf — Arabic fallback glyphs

Use the corresponding official Noto Fonts releases/source repositories and
include their OFL license and copyright notices in the release package.
Do not copy proprietary Windows fonts into the distributable.

The SDL_ttf layer loads the base font and attempts to register the CJK and
Arabic fallback files. Without those files, some scripts may display as
missing-glyph boxes. Arabic shaping/RTL layout still needs dedicated testing.
