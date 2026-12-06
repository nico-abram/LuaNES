local M={}
M.defaults={execution_mode="jit",audio_backend="sdl",audio_rate=44100,volume=1,input_backend="sdl",video_backend="software",
bindings={up="W",down="S",left="A",right="D",select="I",start="Return",b="P",a="O"}}
M.choices={execution_mode={"interpreter","jit"},audio_backend={"sdl","openal"},audio_rate={44100,48000},
input_backend={"sdl","xinput","dinput","keyboard_mouse"},video_backend={"software","opengl_21","opengl_33","opengl_46","vulkan","d3d11","null"}}
function M.defaults_copy()
 local o={} for k,v in pairs(M.defaults) do
  if type(v)=="table" then o[k]={} for a,b in pairs(v) do o[k][a]=b end else o[k]=v end
 end return o
end
function M.validate(v)
 local o=M.defaults_copy() v=v or {}
 for _,k in ipairs({"execution_mode","audio_backend","audio_rate","input_backend","video_backend"}) do
  for _,choice in ipairs(M.choices[k]) do if v[k]==choice then o[k]=choice end end
 end
 if type(v.volume)=="number" then o.volume=math.max(0,math.min(1,v.volume)) end
 if type(v.bindings)=="table" then for k in pairs(o.bindings) do
  if type(v.bindings[k])=="string" and #v.bindings[k]<=512 then o.bindings[k]=v.bindings[k] end
 end end
 return o
end
return M