-- Dolphin-inspired LuaNESPlus frontend.
-- Settings is a dedicated in-app workspace with its own navigation sidebar.
local i18n=require("app.i18n")
local Setup=require("app.setup")
local Settings=require("app.settings")
local UI=require("app.ui_state")
local FS=require("app.fs_windows")
local Metadata=require("app.rom_metadata")
local Gui={}; Gui.__index=Gui
local C={
 bg={248,249,251},white={255,255,255},ink={35,39,46},muted={105,112,122},
 line={218,222,228},blue={49,105,170},blue_soft={230,239,249},
 row={240,242,245},toolbar={244,245,247},green={45,135,86}
}
local function clamp(v,a,b) return math.max(a,math.min(b,v)) end
function Gui.new(platform,settings_path)
 local saved=Settings.load(settings_path)
 local setup=Setup.new(settings_path)
 local self=setmetatable({
  p=platform,path=settings_path,setup=setup,stage=setup.stage,
  page=setup.stage=="complete" and "Games" or "Setup",
  settings_page="Emulation",prefs=UI.validate(saved.preferences),
  games={},status="",hits={},capture=nil,open_dropdown=nil,
  slider=nil,slider_drag=false,scroll=0,selected=nil,input_editor=nil,window_title="LuaNESPlus",video_warning=false
 },Gui)
 if self.stage=="complete" then self:scan() end
 if platform.set_video_backend and self.prefs.video_backend~="software" then
  local ok,why=platform:set_video_backend(self.prefs.video_backend)
  if not ok then self.status="Video backend unavailable: "..tostring(why); self.prefs.video_backend="software" end
 end
 return self
end
function Gui:label(x,y,s,c,dir)
 self.p:text(tostring(s),x,y,(c or C.ink)[1],(c or C.ink)[2],(c or C.ink)[3],dir)
end
function Gui:fit(s,maxw)
 s=tostring(s)
 if not self.p.text_width or self.p:text_width(s)<=maxw then return s end
 local ellipsis="..."
 while #s>0 and self.p:text_width(s..ellipsis)>maxw do
  local n=#s-1
  while n>0 do local b=s:byte(n); if not b or b<128 or b>191 then break end; n=n-1 end
  s=s:sub(1,math.max(0,n-1))
 end
 return s..ellipsis
end
function Gui:hit(x,y,w,h,fn)
 self.hits[#self.hits+1]={x=x,y=y,w=w,h=h,fn=fn}
end
function Gui:button(x,y,w,h,s,fn,active,quiet)
 local fill=active and C.blue or (quiet and C.toolbar or C.white)
 self.p:rounded_rect(x,y,w,h,4,fill,active and fill or C.line)
 self:label(x+10,y+math.floor((h-18)/2),self:fit(s,w-20),active and C.white or C.ink)
 self:hit(x,y,w,h,fn)
end
function Gui:dropdown(x,y,w,label,value,choices,apply)
 self:label(x,y,label,C.muted)
 local top=y+23
 self.p:rounded_rect(x,top,w,36,4,C.white,C.line)
 self:label(x+10,top+9,self:fit(value,w-42),C.ink)
 self:label(x+w-22,top+8,"▾",C.muted)
 self:hit(x,top,w,36,function()
  if self.open_dropdown and self.open_dropdown.label==label then
   self.open_dropdown=nil
  else
   self.open_dropdown={label=label,x=x,y=top,w=w,choices=choices,apply=apply}
  end
 end)

end
function Gui:draw_dropdown_overlay()
 local open=self.open_dropdown
 if not open then return end
 local count=#open.choices
 local top=open.y+36
 local maxh=math.max(32,math.min(count*32,500))
 self.p:rounded_rect(open.x,top,open.w,maxh,3,C.white,C.line)
 for i,choice in ipairs(open.choices) do
  local yy=top+(i-1)*32
  if yy+32<=top+maxh then
   local item=choice
   local display=type(item)=="table" and item.label or tostring(item)
   self.p:rect(open.x+1,yy+1,open.w-2,31,255,255,255)
   self:label(open.x+10,yy+7,display,C.ink)
   self:hit(open.x,yy,open.w,32,function()
    open.apply(item)
    self.open_dropdown=nil
    self:save()
   end)
  end
 end
end
function Gui:save()
 local ok,err=Settings.save(self.path,{
  language=self.setup.language,games_directory=self.setup.games_directory,
  preferences=self.prefs
 })
 if not ok then self.status=tostring(err) end
end
function Gui:scan()
 self.games={}
 local path=self.setup.games_directory
 if not path then return end
 local results,errors=FS.scan(path,nil)
 local db=Metadata.load_dat("assets/dat/nes-roms.dat")
 for _,entry in ipairs(results) do
  local fallback=entry.member or entry.path:match("([^/\\]+)$") or entry.path
  local meta=Metadata.read(entry.path,FS.read_file)
  if meta then
   meta=Metadata.resolve(meta,db,fallback)
   self.games[#self.games+1]={
    title=meta.title,path=entry.path,member=entry.member,kind=entry.kind,
    region=meta.region,crc32=meta.crc32,format=meta.format
   }
  else
   self.games[#self.games+1]={title=fallback,path=entry.path,kind=entry.kind,region="Unknown"}
  end
 end
 table.sort(self.games,function(a,b) return a.title:lower()<b.title:lower() end)
 self.status=#self.games.." game(s) found."
 if #errors>0 then self.status=self.status.." "..#errors.." archive(s) need archive support." end
end
function Gui:finish_setup()
 local ok,err=self.setup:finish()
 if not ok then self.status=tostring(err); return end
 self.stage="complete"; self.page="Games"; self:scan()
end
function Gui:draw_setup()
 self:label(42,28,"LuaNESPlus",C.ink)
 self:label(42,74,"First-time setup",C.muted)
 if self.stage=="language" then
  self:label(42,120,"Choose app language",C.ink)
  for i,lang in ipairs(i18n.languages) do
   local col=(i-1)%2; local row=math.floor((i-1)/2)
   self:button(42+col*360,160+row*58,330,44,lang.native,function()
    local ok,err=self.setup:choose_language(lang.code)
    if ok then self.stage="games_directory" else self.status=tostring(err) end
   end)
  end
 else
  self:label(42,122,"Choose your games directory",C.ink)
  self:label(42,164,self.setup.games_directory or "No folder selected",C.muted)
  self:button(42,214,190,42,"Browse for folder",function()
   if self.folder_pending then return end
   self.folder_pending=true
   self.p:choose_folder(self.setup.games_directory,function(path,err)
    self.folder_pending=false
    if path then self.setup:choose_games_directory(path)
    elseif err~="cancelled" then self.status=tostring(err) end
   end)
  end)
  self:button(248,214,170,42,"Finish setup",function() self:finish_setup() end)
 end
 if self.status~="" then self:label(42,690,self.status,{180,65,65}) end
end
function Gui:toolbar()
 -- Compact Dolphin-style toolbar; no placeholder desktop menu strip.
 self.p:rect(0,0,1120,100,244,245,247)
 local items={
  {x=14,w=78,t="Open",fn=function() self.status="ROM opening will be connected to the emulator core in a later phase." end},
  {x=96,w=86,t="Refresh",fn=function() self:scan() end},
  {x=184,w=78,t="Play",fn=function() if self.selected then self:launch_game(self.selected) else self.status="Select a game first." end end},
  {x=264,w=92,t="Stop",fn=function() self.status="No game is running." end},
  {x=372,w=110,t="Settings",fn=function() if self.page=="Settings" then self.page="Games" else self.page="Settings"; self.settings_page="Emulation" end; self.open_dropdown=nil end},
  {x=490,w=118,t="Graphics",fn=function() if self.page=="Settings" and self.settings_page=="Graphics" then self.page="Games" else self.page="Settings"; self.settings_page="Graphics" end; self.open_dropdown=nil end},
  {x=616,w=142,t="Controllers",fn=function() if self.page=="Controllers" then self.page="Games" else self.page="Controllers" end; self.open_dropdown=nil end},
  {x=770,w=110,t="Credits",fn=function() local ok,err=self.p:open_credits(); if not ok then self.status=tostring(err) end end}
 }
 for _,it in ipairs(items) do self:button(it.x,26,it.w,42,it.t,it.fn,false,true) end
 self.p:line(0,99,1120,0,C.line)
end
function Gui:draw_games()
 self:toolbar()
 self:label(18,116,"Game library",C.ink)
 self:button(884,108,218,32,"Rescan library",function() self:scan() end,false,true)
 self.p:rect(12,150,1096,28,239,241,244)
 self:label(26,157,"Platform",C.muted)
 self:label(126,157,"Banner",C.muted)
 self:label(238,157,"Title",C.muted)
 self:label(650,157,"Region",C.muted)
 self:label(790,157,"Format",C.muted)
 self:label(920,157,"CRC32",C.muted)
 local top,rowh=180,34
 local visible=math.max(1,math.floor((650-top)/rowh))
 for i=self.scroll+1,math.min(#self.games,self.scroll+visible) do
  local g=self.games[i]
  local y=top+(i-self.scroll-1)*rowh
  local bg=(i%2==0) and C.row or C.white
  self.p:rect(12,y,1096,rowh-1,bg[1],bg[2],bg[3])
  self:label(26,y+8,"NES",C.muted)
  self.p:rect(126,y+3,100,27,220,222,226)
  self:label(238,y+8,g.title,C.ink)
  self:label(650,y+8,g.region or "Unknown",C.muted)
  self:label(790,y+8,g.format or "ROM",C.muted)
  self:label(920,y+8,g.crc32 or "—",C.muted)
  self:hit(12,y,1096,rowh,function(e) self.selected=g; if e and (e.clicks or 0)>=2 then self:launch_game(g) else self.status="Selected: "..g.title end end)
 end
 self.p:line(0,674,1120,0,C.line)
 self:label(16,688,#self.games.." game(s) in your collection",C.muted)
 self:label(360,688,self.status,C.muted)
end
function Gui:settings_sidebar()
 self:toolbar()
 self.p:rect(0,100,1120,660,250,251,252)
 self.p:rect(0,100,220,574,243,245,247)
 self:label(22,120,"SETTINGS",C.muted)
 local tabs={"Emulation","CPU","Audio","Graphics","Interface"}
 for i,t in ipairs(tabs) do
  local y=148+(i-1)*46
  if self.settings_page==t then self.p:rounded_rect(10,y,198,38,4,C.blue_soft,nil) end
  self:label(26,y+10,t,self.settings_page==t and C.blue or C.ink)
  self:hit(10,y,198,38,function() self.settings_page=t; self.open_dropdown=nil end)
 end
 self:label(22,442,"CONTROLLERS",C.muted)
 self:label(26,480,"Configure controllers",C.ink)
 self:hit(10,468,198,42,function() self.page="Controllers"; self.open_dropdown=nil end)
 self:button(24,612,164,36,"Back to library",function() self.page="Games"; self.open_dropdown=nil end,false,true)
 self.p:line(220,100,0,574,C.line)
end
function Gui:draw_settings()
 self:settings_sidebar()
 self:label(250,122,self.settings_page,C.ink)
 if self.settings_page=="Emulation" then
  self:dropdown(250,170,300,"Execution mode",self.prefs.execution_mode,{"jit","interpreter"},function(v)
   self.prefs.execution_mode=v
   if jit then if v=="jit" then jit.on() else jit.off() end end
  end)
  self:dropdown(580,170,300,"Region override",self.prefs.region_override or "Auto",{"Auto","NTSC","PAL","Dendy"},function(v) self.prefs.region_override=v end)
 elseif self.settings_page=="CPU" then
  self:dropdown(250,170,300,"Execution engine",self.prefs.execution_mode,{"jit","interpreter"},function(v)
   self.prefs.execution_mode=v
   if jit then if v=="jit" then jit.on() else jit.off() end end
  end)
  self:label(250,250,"JIT is used by the frontend Lua runtime; NES CPU emulation settings will appear when the core is connected.",C.muted)
 elseif self.settings_page=="Audio" then
  self:dropdown(250,170,300,"Audio backend",self.prefs.audio_backend,{"sdl","openal"},function(v) self.prefs.audio_backend=v end)
  self:dropdown(580,170,300,"Sample rate",tostring(self.prefs.audio_rate).." Hz",{"44100","48000"},function(v) self.prefs.audio_rate=tonumber(v) end)
  self:label(250,270,"Master volume: "..math.floor(self.prefs.volume*100).."%",C.ink)
  self.p:rounded_rect(250,306,620,12,5,C.row,nil)
  self.p:rounded_rect(250,306,620*self.prefs.volume,12,5,C.blue,nil)
  self:hit(240,292,640,42,function(e) self.prefs.volume=clamp((e.x-250)/620,0,1); self.slider_drag=true; self:save() end)
  self.slider={x=250,y=292,w=620}
 elseif self.settings_page=="Graphics" then
  local names={software="Software",opengl_21="OpenGL 2.1 (GLSL 1.20)",opengl_33="OpenGL 3.3 (GLSL 3.30)",opengl_46="OpenGL 4.6 (GLSL 4.60)"}
  local choices={"software","opengl_21","opengl_33","opengl_46"}
  self:dropdown(250,170,360,"Video backend",names[self.prefs.video_backend] or self.prefs.video_backend,choices,function(v)
   if v=="opengl_21" then self.video_warning=true; return end
   self:apply_video_backend(v,names)
  end)
  self:label(250,250,"The game runs in a separate window. OpenGL uses GLSL and preserves the NES aspect ratio.",C.muted)
  if self.prefs.video_backend=="opengl_21" then self:label(250,280,"Legacy compatibility renderer; use only when 3.3/4.6 is unavailable.",{170,90,45}) end
 elseif self.settings_page=="Interface" then
  local language_choices={}
  for _,lang in ipairs(i18n.languages) do language_choices[#language_choices+1]={label=lang.native,code=lang.code} end
  local current=i18n.get(self.setup.language or "en")
  self:dropdown(250,170,300,"Language",current.native,language_choices,function(v)
   self.setup.language=v.code
   self:save()
   self.status="Language preference saved. Some interface strings still need translation resources."
  end)
  self:label(250,250,"Selected language: "..current.name..". UI translations are being added incrementally.",C.muted)
 end
 self:label(250,688,self.status,C.muted)
end
function Gui:draw_controllers()
 self:toolbar()
 self:label(28,122,"Controller configuration",C.ink)
 self:button(950,110,150,34,"Back to library",function() self.page="Games" end,false,true)
 local backend_labels={sdl="SDL Gamepad",xinput="XInput",dinput="DirectInput",keyboard_mouse="Keyboard + Mouse"}
 self:dropdown(28,166,300,"Input backend",backend_labels[self.prefs.input_backend] or "SDL Gamepad",
  {{label="SDL Gamepad",value="sdl"},{label="XInput",value="xinput"},{label="DirectInput",value="dinput"},{label="Keyboard + Mouse",value="keyboard_mouse"}},
  function(v) self.prefs.input_backend=v.value; self.capture=nil; self.status="Input source changed to "..backend_labels[v.value]..". Windows controller APIs are currently accessed through SDL's device layer." end)
 self:label(28,260,"Keyboard bindings",C.muted)
 for i,key in ipairs({"up","down","left","right","select","start","b","a"}) do
  local col=(i-1)%4; local row=math.floor((i-1)/4)
  self:button(28+col*220,296+row*58,200,42,key:upper().." : "..self:fit(self.prefs.bindings[key],150),
   function() self.capture=key; self.status="Press a key or gamepad button for "..key:upper() end,self.capture==key)
  self.hits[#self.hits].binding=key
 end
 local devices=(self.prefs.input_backend~="keyboard_mouse" and self.p.gamepads) and self.p.gamepads:list() or {}
 self:label(28,442,"Detected gamepads: "..#devices,C.ink)
 for i,name in ipairs(devices) do self:label(28,472+(i-1)*24,name,C.muted) end
 local state=(self.prefs.input_backend~="keyboard_mouse" and self.p.gamepads) and self.p.gamepads:poll() or nil
 if state then
  for name,pressed in pairs(state.buttons) do
   if pressed and not (self.last_gamepad_buttons and self.last_gamepad_buttons[name]) and self.capture then
    self.prefs.bindings[self.capture]="Gamepad:"..name
    self.capture=nil; self:save(); self.status="Controller mapping saved."
   end
  end
  self.last_gamepad_buttons=state.buttons
  self:label(480,442,"Detected controller buttons:",C.ink)
  local shown={}
  for name,pressed in pairs(state.buttons) do if pressed then shown[#shown+1]=name end end
  self:label(480,472,#shown>0 and table.concat(shown,", ") or "No buttons pressed",C.muted)
 end
 if self.input_editor then self:draw_input_editor() end
 self:label(28,688,self.status,C.muted)
end
function Gui:launch_game(game)
 if self.core and self.core.load_rom then
  local ok,err=self.core:load_rom(game.path,game.member)
  if not ok then self.status=tostring(err or "Unable to load ROM") else self.status="Launching "..game.title end
 else
  self.status="Double-click detected: "..game.title..". ROM execution will be connected when the NES core is integrated."
 end
end
function Gui:draw_input_editor()
 local ed=self.input_editor
 local x,y,w,h=250,190,650,440
 self.p:rounded_rect(x,y,w,h,6,{255,255,255},{190,198,208})
 self.p:rect(x+1,y+1,w-2,38,246,247,249)
 self:label(x+16,y+12,"Input expression: "..ed.binding,C.ink)
 self:label(x+16,y+52,"Operator",C.muted)
 for i,op in ipairs({"OR","AND","XOR","NOT"}) do
  local xx=x+16+(i-1)*82
  self:button(xx,y+76,72,30,op,function() ed.operator=op; ed.operator_selected=true end,ed.operator==op)
 end
 self:label(x+16,y+124,"Detected inputs (click to add)",C.muted)
 local state=(self.prefs.input_backend~="keyboard_mouse" and self.p.gamepads) and self.p.gamepads:poll() or nil
 local inputs={}
 if state then
  for name,pressed in pairs(state.buttons or {}) do inputs[#inputs+1]={name="Gamepad:"..name,value=pressed and "1" or "0"} end
  for name,value in pairs(state.axes or {}) do inputs[#inputs+1]={name="Axis:"..name,value=string.format("%.3f",value)} end
 end
 table.sort(inputs,function(a,b) return a.name<b.name end)
 local colh=25
 for i,item in ipairs(inputs) do
  local col=(i-1)%2; local row=math.floor((i-1)/2)
  local xx=x+16+col*310; local yy=y+154+row*colh
  if yy<y+h-48 then
   self:label(xx,yy,item.name,C.ink); self:label(xx+230,yy,item.value,C.muted)
   self:hit(xx,yy,292,colh,function()
    local old=self.prefs.bindings[ed.binding] or ""
    if ed.operator=="NOT" then self.prefs.bindings[ed.binding]="NOT("..item.name..")"
    elseif old=="" or old==item.name then self.prefs.bindings[ed.binding]=item.name
    else self.prefs.bindings[ed.binding]=ed.operator.."("..old..","..item.name..")" end
    self:save(); self.input_editor=nil; self.status="Input expression saved."
   end)
  end
 end
 self:button(x+w-112,y+h-40,96,28,"Close",function() self.input_editor=nil end,false,true)
end
function Gui:apply_video_backend(backend,names)
 local ok,why=self.p:set_video_backend(backend)
 if not ok then self.status="Could not switch renderer: "..tostring(why); return end
 self.prefs.video_backend=backend; self:save()
 self.status="Video backend set to "..((names and names[backend]) or backend)..". The game window will use it when a frame is presented."
end
function Gui:draw_video_warning()
 if not self.video_warning then return end
 local x,y,w,h=300,245,520,220
 self.p:rounded_rect(x,y,w,h,7,{255,255,255},{185,192,202})
 self.p:rect(x+1,y+1,w-2,42,246,247,249)
 self:label(x+18,y+14,"Legacy OpenGL warning",C.ink)
 self:label(x+20,y+68,"OpenGL 2.1 is severely outdated and uses GLSL 1.20.",C.ink)
 self:label(x+20,y+96,"Select it only if OpenGL 3.3 or 4.6 cannot run.",C.muted)
 self:button(x+250,y+156,116,36,"Cancel",function() self.video_warning=false end,false,true)
 self:button(x+378,y+156,122,36,"Use OpenGL 2.1",function()
  self.video_warning=false
  self:apply_video_backend("opengl_21",{opengl_21="OpenGL 2.1 (GLSL 1.20)"})
 end,true)
end
function Gui:draw()
 self.hits={}; self.slider=nil
 self.p:begin()
 if self.page=="Setup" then self:draw_setup()
 elseif self.page=="Settings" then self:draw_settings()
 elseif self.page=="Controllers" then self:draw_controllers()
 else self:draw_games() end
 self:draw_dropdown_overlay()
 self:draw_video_warning()
 self.p:present()
end
function Gui:handle(e)
 if e.type=="quit" then return false end
 if e.type=="mouse_down" then
  self.mouse_down=true
  for i=#self.hits,1,-1 do
   local h=self.hits[i]
   if e.x>=h.x and e.x<=h.x+h.w and e.y>=h.y and e.y<=h.y+h.h then h.fn(e); break end
  end
 elseif e.type=="mouse_right" then
  for i=#self.hits,1,-1 do
   local h=self.hits[i]
   if h.binding and e.x>=h.x and e.x<=h.x+h.w and e.y>=h.y and e.y<=h.y+h.h then
    self.input_editor={binding=h.binding,operator="OR"}; break
   end
  end
 elseif e.type=="mouse_up" then
  if self.slider_drag then self:save() end
  self.mouse_down=false; self.slider_drag=false
 elseif e.type=="mouse_move" and self.mouse_down and self.slider and self.slider_drag then
  local s=self.slider
  self.prefs.volume=clamp((e.x-s.x)/s.w,0,1)
 elseif e.type=="key" and self.capture and self.prefs.input_backend=="keyboard_mouse" then
  self.prefs.bindings[self.capture]=e.name; self.capture=nil; self:save(); self.status="Mapping saved."
 end
 return true
end
return Gui
