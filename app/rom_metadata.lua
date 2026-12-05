-- ROM metadata: derive region from NES headers and resolve titles via a DAT.
local bit=require("bit")
local M={}
local function crc32(data)
 local crc=bit.tobit(0xFFFFFFFF)
 for i=1,#data do
  crc=bit.bxor(crc,data:byte(i))
  for _=1,8 do if bit.band(crc,1)~=0 then crc=bit.bxor(bit.rshift(crc,1),0xEDB88320) else crc=bit.rshift(crc,1) end end
 end
 return string.format("%08X",bit.bnot(crc))
end
M.crc32=crc32
function M.read(path,read_member)
 local data,err
 if read_member then data,err=read_member(path) else local f; f,err=io.open(path,"rb"); if f then data=f:read("*a"); f:close() end end
 if not data then return nil,err or "Unable to read ROM" end
 local m={crc32=crc32(data),size=#data,region="Unknown",title=nil,format="Unknown"}
 if data:sub(1,4)=="NES\26" and #data>=16 then
  m.format="iNES"; local f7=data:byte(8) or 0; local f9=data:byte(10) or 0; local f10=data:byte(11) or 0
  if bit.band(f7,0x0C)==0x08 then
   m.region=({[0]="NTSC",[1]="PAL",[2]="Multi-region",[3]="Dendy"})[bit.band(data:byte(13) or 0,3)]
  elseif bit.band(f10,3)~=0 then m.region=bit.band(f10,3)==2 and "PAL" or "Multi-region"
  else m.region=bit.band(f9,1)==1 and "PAL" or "NTSC" end
  m.mapper=bit.bor(bit.lshift(bit.band(f7,0xF0),4),bit.band(data:byte(7) or 0,0xF0))
 elseif data:sub(1,4)=="FDS\26" then m.format="FDS"; m.region="Japan" end
 return m
end
function M.load_dat(path)
 local db={}; local f=io.open(path,"rb"); if not f then return db end
 for line in f:lines() do local crc,title,region=line:match("^([%x]+)|([^|]+)|?([^|]*)$")
  if crc and title then db[crc:upper()]={title=title,region=region~="" and region or nil} end
 end
 f:close(); return db
end
function M.resolve(meta,db,fallback)
 meta=meta or {}; local known=meta.crc32 and db and db[meta.crc32]
 if known then meta.title=known.title; if known.region and known.region~="" then meta.region=known.region end end
 meta.title=meta.title or fallback or "Unknown game"; return meta
end
return M
