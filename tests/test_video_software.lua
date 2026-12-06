package.path="./?.lua;./?/init.lua;"..package.path
local Video=require("app.video")
local function eq(actual,expected,label)
 assert(actual==expected,(label or "value")..": expected "..tostring(expected)..", got "..tostring(actual))
end
local palette={{0,0,0},{255,0,0},{0,255,0},{0,0,255}}
local rgba,err=Video.convert_indexed(string.char(0,1,2,3),2,2,palette)
assert(rgba,err)
eq(#rgba,16,"RGBA byte count")
local bytes={rgba:byte(1,#rgba)}
local expected={
 0,0,0,255, 255,0,0,255,
 0,255,0,255, 0,0,255,255
}
for i=1,#expected do eq(bytes[i],expected[i],"RGBA byte "..i) end
-- NES frame buffers may contain a palette index outside a short test palette;
-- the renderer deterministically falls back to entry one.
local fallback=assert(Video.convert_indexed(string.char(255),1,1,palette))
local fb={fallback:byte(1,4)}
eq(fb[1],0,"fallback red"); eq(fb[2],0,"fallback green")
eq(fb[3],0,"fallback blue"); eq(fb[4],255,"fallback alpha")
local bad,why=Video.convert_indexed("x",2,2,palette)
assert(not bad and why:match("exactly"),"reject wrong-sized frame")
bad,why=Video.convert_indexed(string.char(0),0,1,palette)
assert(not bad and why:match("dimensions"),"reject invalid dimensions")
bad,why=Video.convert_indexed(string.char(0),1,1,{})
assert(not bad and why:match("Palette"),"reject empty palette")
print("software video conversion tests passed")
