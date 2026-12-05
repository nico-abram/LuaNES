package.path="./?.lua;./?/init.lua;"..package.path
local UI=require("app.ui_state")
local Settings=require("app.settings")
local p=os.tmpname(); os.remove(p)
local prefs=UI.defaults_copy()
prefs.execution_mode="interpreter"
prefs.audio_backend="openal"
prefs.audio_rate=48000
prefs.volume=0.37
prefs.input_backend="dinput"
prefs.video_backend="vulkan"
prefs.bindings.up="Up"
prefs.bindings.a="Space"
assert(Settings.save(p,{language="en",games_directory="C:\\Games",preferences=prefs}))
local loaded=Settings.load(p)
assert(loaded.language=="en" and loaded.games_directory=="C:\\Games")
assert(loaded.preferences.execution_mode=="interpreter")
assert(loaded.preferences.audio_backend=="openal")
assert(loaded.preferences.audio_rate==48000)
assert(math.abs(loaded.preferences.volume-0.37)<0.001)
assert(loaded.preferences.input_backend=="dinput")
assert(loaded.preferences.video_backend=="vulkan")
assert(loaded.preferences.bindings.up=="Up")
assert(loaded.preferences.bindings.a=="Space")
os.remove(p); os.remove(p..".tmp"); os.remove(p..".bak")
print("UI settings tests passed")
