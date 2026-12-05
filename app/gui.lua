-- Dolphin-inspired frontend: compact library table, flat controls and dropdowns.
local i18n=require("app.i18n")
local Setup=require("app.setup")
local Settings=require("app.settings")
local UI=require("app.ui_state")
local FS=require("app.fs_windows")
local Metadata=require("app.rom_metadata")
local Gui={}; Gui.__index=Gui
local C={white={255,255,255},ink={32,38,46},muted={105,113,124},line={218,222,228},blue={45,108,178},row={239,241,244}}
function Gui.new(platform,settings_path)
 local saved=Settings.load(settings_path); local setup=Setup.new(settings_path)
 local self=setmetatable({p=platform,path=settings_path,setup=setup,stage=setup.stage,
  page=setup.stage=="complete" and "Games" or "Setup",prefs=UI.validate(saved.preferences),
  games={},status="",hits={},capture=nil,open_dropdown=nil,slider=nil,scroll=0,selected=nil},Gui)
 if self.stage=="complete" then self:scan() end
 return self
end
function Gui:label(x,y,s,c,dir) self.p:text(tostring(s),x,y,(c or C.ink)[1],(c or C.ink)[2],(c or C.ink)[3],dir) end
function Gui:hit(x,y,w,h,fn) self.hits[#self.hits+1]={x=x,y=y,w=w,h=h,fn=fn} end
function Gui:button(x,y,w,h,s,fn,active)
 self.p:rounded_rect(x,y,w,h,5,active and C.blue or C.white,C.line)
 self:label(x+12,y+math.floor((h-18)/2),s,active and C.white or C.ink); self:hit(x,y,w,h,fn)
end
function Gui:dropdown(x,y,w,label,value,choices,apply)
 self:label(x,y,label,C.muted); local top=y+23
 self.p:rounded_rect(x,top,w,36,5,C.white,C.line); self:label(x+11,top+9,value,C.ink); self:label(x+w-24,top+9,"v",C.muted)
 self:hit(x,top,w,36,function() if self.open_dropdown and self.open_dropdown.label==label then
   self.open_dropdown=nil
  else
   self.open_dropdown={label=label,x=x,y=top,w=w,choices=choices,apply=apply}
  end end)
 if self.open_dropdown and self.open_dropdown.label==label then
  for i,v in ipairs(choices) do local yy=top+36+(i-1)*32
   local display=type(v)=="table" and v.label or tostring(v)
   self.p:rounded_rect(x,yy,w,32,3,C.white,C.line); self:label(x+10,yy+7,display,C.ink)
   self:hit(x,yy,w,32,function() apply(type(v)=="table" and v or v); self.open_dropdown=nil; self:save() end)
  end
 end
end
function Gui:save()
 local ok,err=Settings.save(self.path,{language=self.setup.language,games_directory=self.setup.games_directory,preferences=self.prefs})
 if not ok then self.status=tostring(err) end
end
function Gui:scan()
 self.games={}; local path=self.setup.games_directory; if not path then return end
 local results,errors=FS.scan(path,nil); local db=Metadata.load_dat("assets/dat/nes-roms.dat")
 for _,entry in ipairs(results) do
  local fallback=entry.member or entry.path:match("([^/\\]+)$") or entry.path
  local meta=Metadata.read(entry.path,FS.read_file)
  if meta then meta=Metadata.resolve(meta,db,fallback); self.games[#self.games+1]={title=meta.title,path=entry.path,member=entry.member,kind=entry.kind,region=meta.region,crc32=meta.crc32,format=meta.format}
  else self.games[#self.games+1]={title=fallback,path=entry.path,member=entry.member,kind=entry.kind,region="Unknown"} end
 end
 table.sort(self.games,function(a,b) return a.title:lower()<b.title:lower() end)
 self.status=#self.games.." game image(s) found."
 if #errors>0 then self.status=self.status.." "..#errors.." archive(s) need archive support." end
end
function Gui:finish_setup()
 local ok,err=self.setup:finish(); if not ok then self.status=tostring(err); return end
 self.stage="complete"; self.page="Games"; self:scan()
end
function Gui:draw_setup()
 self:label(42,28,"LuaNESPlus",C.ink); self:label(42,74,"First-time setup",C.muted)
 if self.stage=="language" then
  self:label(42,120,"Choose app language",C.ink)
  for i,lang in ipairs(i18n.languages) do local col=(i-1)%2; local row=math.floor((i-1)/2)
   self:button(42+col*360,160+row*58,330,44,lang.native,function()
    local ok,err=self.setup:choose_language(lang.code); if ok then self.stage="games_directory" else self.status=tostring(err) end
   end,false)
  end
 else
  self:label(42,122,"Choose your games directory",C.ink); self:label(42,164,self.setup.games_directory or "No folder selected",C.muted)
  self:button(42,214,190,42,"Browse for folder",function()
   if self.folder_pending then return end; self.folder_pending=true
   self.p:choose_folder(self.setup.games_directory,function(path,err)
    self.folder_pending=false
    if path then self.setup:choose_games_directory(path) elseif err~="cancelled" then self.status=tostring(err) end
   end)
  end)
  self:button(248,214,170,42,"Finish setup",function() self:finish_setup() end)
 end
 if self.status~="" then self:label(42,690,self.status,{180,65,65}) end
end
function Gui:tabs()
 self:label(26,20,"LuaNESPlus",C.ink)
 for i,t in ipairs({"Games","Settings","Controllers"}) do self:button(26+(i-1)*116,54,104,36,t,function() self.page=t; self.open_dropdown=nil end,self.page==t) end
 self.p:line(26,100,1080,0,C.line)
end
function Gui:draw_games()
 self:tabs(); self:button(850,54,230,36,"Rescan library",function() self:scan() end)
 self:label(38,116,"Platform",C.muted); self:label(160,116,"Game",C.muted); self:label(710,116,"Region",C.muted)
 self:label(850,116,"Format",C.muted); self:label(1000,116,"CRC32",C.muted)
 local top,rowh,visible=142,34,16
 for i=self.scroll+1,math.min(#self.games,self.scroll+visible) do
  local g=self.games[i]; local y=top+(i-self.scroll-1)*rowh; local bg=(i%2==0) and C.row or C.white
  self.p:rect(26,y,1054,rowh-1,bg[1],bg[2],bg[3])
  self:label(38,y+8,"NES",C.muted); self:label(160,y+8,g.title,C.ink); self:label(710,y+8,g.region or "Unknown",C.muted)
  self:label(850,y+8,g.format or "ROM",C.muted); self:label(1000,y+8,g.crc32 or "—",C.muted)
  self:hit(26,y,1054,rowh,function() self.selected=g; self.status="Selected: "..g.title end)
 end
 self:label(28,690,#self.games.." game(s) in your collection",C.muted); if self.status~="" then self:label(360,690,self.status,C.muted) end
end
function Gui:draw_settings()
 self:tabs(); self:label(28,122,"General settings",C.ink)
 self:dropdown(28,160,260,"Execution mode",self.prefs.execution_mode,{"jit","interpreter"},function(v) self.prefs.execution_mode=v; if jit then if v=="jit" then jit.on() else jit.off() end end end)
 self:dropdown(320,160,260,"Audio backend",self.prefs.audio_backend,{"sdl","openal"},function(v) self.prefs.audio_backend=v end)
 self:dropdown(612,160,260,"Sample rate",tostring(self.prefs.audio_rate).." Hz",{"44100","48000"},function(v) self.prefs.audio_rate=tonumber(v) end)
 self:dropdown(28,250,260,"Video backend",self.prefs.video_backend,{"software","opengl","vulkan","d3d11","null"},function(v) self.prefs.video_backend=v end)
 self:label(28,350,"Master volume: "..math.floor(self.prefs.volume*100).."%",C.ink)
 self.p:rounded_rect(28,386,690,12,6,C.row,nil); self.p:rounded_rect(28,386,690*self.prefs.volume,12,6,C.blue,nil)
 self:hit(20,370,710,44,function(e) self.prefs.volume=math.max(0,math.min(1,(e.x-28)/690)); self:save() end)
 self.slider={x=28,y=370,w=690}
end
function Gui:draw_controllers()
 self:tabs(); self:label(28,122,"Controller configuration",C.ink)
 self:dropdown(28,160,300,"Input backend",self.prefs.input_backend=="keyboard_mouse" and "Keyboard + Mouse" or "SDL Gamepad",{{label="SDL Gamepad",value="sdl"},{label="Keyboard + Mouse",value="keyboard_mouse"}},function(v) self.prefs.input_backend=v.value end)
 self:label(28,240,"Keyboard bindings",C.muted)
 for i,key in ipairs({"up","down","left","right","select","start","b","a"}) do local col=(i-1)%4; local row=math.floor((i-1)/4)
  self:button(28+col*220,276+row*58,200,42,key:upper().." : "..self.prefs.bindings[key],function() self.capture=key; self.status="Press a key to bind "..key:upper() end,self.capture==key)
 end
 local devices=self.p.gamepads and self.p.gamepads:list() or {}; self:label(28,420,"Connected SDL gamepads: "..#devices,C.ink)
 for i,name in ipairs(devices) do self:label(28,450+(i-1)*24,name,C.muted) end
 local state=self.p.gamepads and self.p.gamepads:poll() or nil
 if state then
  for name,pressed in pairs(state.buttons) do
   if pressed and not (self.last_gamepad_buttons and self.last_gamepad_buttons[name]) and self.capture then
    self.prefs.bindings[self.capture]="Gamepad:"..name; self.capture=nil; self:save(); self.status="Controller mapping saved."
   end
  end
  self.last_gamepad_buttons=state.buttons
  self:label(420,420,"Detected controller buttons:",C.ink)
  local shown={}; for name,pressed in pairs(state.buttons) do if pressed then shown[#shown+1]=name end end
  self:label(420,450,#shown>0 and table.concat(shown,", ") or "No buttons pressed",C.muted)
 end
 if self.status~="" then self:label(28,660,self.status,C.muted) end
end
function Gui:draw()
 self.hits={}; self.slider=nil; self.p:begin()
 if self.page=="Setup" then self:draw_setup() elseif self.page=="Settings" then self:draw_settings()
 elseif self.page=="Controllers" then self:draw_controllers() else self:draw_games() end
 self.p:present()
end
function Gui:handle(e)
 if e.type=="quit" then return false end
 if e.type=="mouse_down" then self.mouse_down=true
  for i=#self.hits,1,-1 do local h=self.hits[i]; if e.x>=h.x and e.x<=h.x+h.w and e.y>=h.y and e.y<=h.y+h.h then h.fn(e); break end end
 elseif e.type=="mouse_up" then self.mouse_down=false
 elseif e.type=="mouse_move" and self.mouse_down and self.slider then
  local s=self.slider; self.prefs.volume=math.max(0,math.min(1,(e.x-s.x)/s.w)); self:save()
 elseif e.type=="key" and self.capture then self.prefs.bindings[self.capture]=e.name; self.capture=nil; self:save(); self.status="Mapping saved." end
 return true
end
return Gui
