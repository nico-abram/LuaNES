-- Dolphin-inspired desktop shell: horizontal tabs, ROM library, settings panels.
local i18n=require("app.i18n")
local Setup=require("app.setup")
local Settings=require("app.settings")
local UI=require("app.ui_state")
local FS=require("app.fs_windows")
local Gui={}; Gui.__index=Gui
local white={238,241,247}; local muted={153,164,181}; local panel={31,37,49}; local accent={54,112,184}
function Gui.new(platform,settings_path)
 local saved=Settings.load(settings_path); local setup=Setup.new(settings_path)
 local self=setmetatable({p=platform,path=settings_path,setup=setup,stage=setup.stage,
  page=setup.stage=="complete" and "Games" or "Setup",prefs=UI.validate(saved.preferences),
  games={},game_page=1,status="",hits={},capture=nil,folder_pending=false},Gui)
 if self.stage=="complete" then self:scan() end
 return self
end
function Gui:label(x,y,s,c,direction) self.p:text(tostring(s),x,y,(c or white)[1],(c or white)[2],(c or white)[3],direction) end
function Gui:button(x,y,w,h,s,fn,active,direction)
 self.p:rect(x,y,w,h,active and accent[1] or panel[1],active and accent[2] or panel[2],active and accent[3] or panel[3])
 self:label(x+13,y+10,s,white,direction)
 self.hits[#self.hits+1]={x=x,y=y,w=w,h=h,fn=fn}
end
function Gui:save()
 local ok,err=Settings.save(self.path,{language=self.setup.language,games_directory=self.setup.games_directory,preferences=self.prefs})
 if not ok then self.status=tostring(err) end
end
function Gui:scan()
 self.games={}; self.game_page=1; local path=self.setup.games_directory
 if not path then return end
 local results,errors=FS.scan(path,nil)
 for _,entry in ipairs(results) do
  local name=entry.member or entry.path:match("([^/\\\\]+)$") or entry.path
  self.games[#self.games+1]={title=name,path=entry.path,member=entry.member,kind=entry.kind}
 end
 self.status=#self.games.." game image(s) found."
 if #errors>0 then self.status=self.status.." "..#errors.." archive(s) need archive support." end
end
function Gui:finish_setup()
 local ok,err=self.setup:finish()
 if not ok then self.status=tostring(err); return end
 self.stage="complete"; self.page="Games"; self:scan()
end
function Gui:draw_setup()
 self:label(42,28,"LuaNESPlus",white); self:label(42,74,"First-time setup",muted)
 if self.stage=="language" then
  self:label(42,120,"Choose app language",white)
  for i,heading in ipairs(i18n.get_onboarding_headings()) do
   local col=math.floor((i-1)/5); local row=(i-1)%5
   self:label(42+col*520,158+row*38,heading.text,muted,heading.direction)
  end
  for i,lang in ipairs(i18n.languages) do
   local col=(i-1)%2; local row=math.floor((i-1)/2)
   self:button(42+col*360,365+row*64,330,48,lang.native,function()
    local ok,err=self.setup:choose_language(lang.code)
    if ok then self.stage="games_directory" else self.status=tostring(err) end
   end,false,lang.direction)
  end
 else
  self:label(42,122,"Choose your games directory",white)
  self:label(42,164,self.setup.games_directory or "No folder selected",muted)
  self:button(42,214,190,48,"Browse for folder",function()
   if self.folder_pending then return end
   self.folder_pending=true
   self.p:choose_folder(self.setup.games_directory,function(path,err)
    self.folder_pending=false
    if path then self.setup:choose_games_directory(path)
    elseif err~="cancelled" then self.status=tostring(err) end
   end)
  end)
  self:button(248,214,170,48,"Finish setup",function() self:finish_setup() end)
  self:label(42,290,"Supported: NES, FDS, NEZ, UNF/UNIF and ZIP/RAR/7Z archives",muted)
 end
 if self.status~="" then self:label(42,670,self.status,{210,112,112}) end
end
function Gui:tabs()
 self:label(38,22,"LuaNESPlus",white)
 local tabs={"Games","Settings","Controllers"}
 for i,tab in ipairs(tabs) do
  self:button(38+(i-1)*150,62,138,44,tab,function() self.page=tab end,self.page==tab)
 end
 self:label(38,124,self.page,white)
end
function Gui:draw_games()
 self:tabs()
 self:button(820,62,240,44,"Rescan games folder",function() self:scan() end)
 if #self.games==0 then
  self:label(42,174,"No supported game files found.",muted)
  self:label(42,208,self.setup.games_directory or "Choose a games folder in setup.",muted)
 else
  local page_size=18
  local first=(self.game_page-1)*page_size+1
  local last=math.min(#self.games,first+page_size-1)
  for i=first,last do
   local slot=i-first; local col=slot%3; local row=math.floor(slot/3); local game=self.games[i]
   self:button(42+col*345,166+row*76,320,58,game.title,function()
    self.status="Game selected: "..game.title..". Emulator launch integration is next."
   end)
  end
  if self.game_page>1 then self:button(42,630,150,42,"Previous",function() self.game_page=self.game_page-1 end) end
  if last<#self.games then self:button(210,630,150,42,"Next",function() self.game_page=self.game_page+1 end) end
  self:label(390,640,"Page "..self.game_page.." / "..math.max(1,math.ceil(#self.games/page_size)),muted)
 end
 if self.status~="" then self:label(42,680,self.status,muted) end
end
function Gui:draw_settings()
 self:tabs()
 self:label(42,164,"Emulation",white)
 local rows={
  {"Execution: "..self.prefs.execution_mode,function()
   self.prefs.execution_mode=self.prefs.execution_mode=="jit" and "interpreter" or "jit"
   if jit then if self.prefs.execution_mode=="jit" then jit.on() else jit.off() end end; self:save()
  end},
  {"Audio frontend: "..self.prefs.audio_backend.." (OpenAL pending)",function()
   self.prefs.audio_backend=self.prefs.audio_backend=="sdl" and "openal" or "sdl"; self:save()
  end},
  {"Audio quality: "..(self.prefs.audio_rate/1000).." kHz",function()
   self.prefs.audio_rate=self.prefs.audio_rate==44100 and 48000 or 44100; self:save()
  end},
    {"Video: "..self.prefs.video_backend.." (non-SDL renderers pending)",function()
   local a={"software","opengl","vulkan","d3d11","null"}; for i,v in ipairs(a) do if v==self.prefs.video_backend then self.prefs.video_backend=a[i%#a+1]; break end end; self:save()
  end},
 }
 for i,r in ipairs(rows) do self:button(42,198+(i-1)*58,690,46,r[1],r[2]) end
 self:label(42,500,"Volume: "..math.floor(self.prefs.volume*100).."%",white)
 self.p:rect(42,532,690,14,48,57,73)
 self.p:rect(42,532,690*self.prefs.volume,14,54,132,214)
 self.hits[#self.hits+1]={x=42,y=520,w=690,h=38,fn=function(e)
  self.prefs.volume=math.max(0,math.min(1,(e.x-42)/690)); self:save()
 end}
 self:label(42,585,"Audio, graphics and controller backends are configuration placeholders until their adapters land.",muted)
end
function Gui:draw_controllers()
 self:tabs()
 self:label(42,164,"Input backend",white)
 local backends={"sdl","xinput","dinput","keyboard_mouse"}
 for i,v in ipairs(backends) do self:button(42+(i-1)*220,202,200,46,v,function() self.prefs.input_backend=v; self:save() end,self.prefs.input_backend==v) end
 self:label(42,286,"Button mapping — select a mapping, then press a key.",muted)
 local names={"up","down","left","right","select","start","b","a"}
 for i,key in ipairs(names) do
  local col=(i-1)%4; local row=math.floor((i-1)/4)
  self:button(42+col*220,330+row*62,200,48,key:upper().." : "..self.prefs.bindings[key],function()
   self.capture=key; self.status="Press a keyboard key to map "..key:upper()
  end,self.capture==key)
 end
 if self.status~="" then self:label(42,660,self.status,muted) end
end
function Gui:draw()
 self.hits={}; self.p:begin()
 if self.page=="Setup" then self:draw_setup()
 elseif self.page=="Settings" then self:draw_settings()
 elseif self.page=="Controllers" then self:draw_controllers()
 else self:draw_games() end
 self.p:present()
end
function Gui:handle(e)
 if e.type=="quit" then return false end
 if e.type=="click" then
  for i=#self.hits,1,-1 do local h=self.hits[i]
   if e.x>=h.x and e.x<=h.x+h.w and e.y>=h.y and e.y<=h.y+h.h then h.fn(e); break end
  end
 elseif e.type=="key" and self.capture then
  self.prefs.bindings[self.capture]=e.name; self.capture=nil; self:save(); self.status="Mapping saved."
 end
 return true
end
return Gui
