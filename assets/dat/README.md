# NES ROM identification database

Place a legally obtained, user-supplied No-Intro-style DAT export here as
`nes-roms.dat`. LuaNESPlus accepts UTF-8 pipe-separated records:

```
CRC32|Canonical title|Region
```

For example, a record for a particular ROM image might be
`1234ABCD|Super Mario Bros. (USA)|NTSC`. This example is illustrative,
not a real checksum. The CRC32 is calculated from the complete file contents.
The filename is only a fallback label; it is never treated as proof of a
game's identity. Header-derived region is shown when a database record does
not provide a region.

Do not bundle copyrighted ROM images. A DAT file contains identification
metadata; users should supply it and their own game dumps.
