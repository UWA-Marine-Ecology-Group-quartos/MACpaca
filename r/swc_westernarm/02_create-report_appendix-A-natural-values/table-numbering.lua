--[[
  table-numbering.lua
  Word only. Quarto numbers tables 1, 2, ... in Word, so this adds the
  appendix letter (and any carry-on number) to match the PDF.
--]]
local prefix = "C."
local offset = 0

if not FORMAT:match("docx") then
  return {}
end

function Div(el)
  if not el.identifier:match("^tbl%-") then return nil end
  local seen, done = false, false
  return el:walk({
    Str = function(s)
      if done then return nil end
      if s.text == "Table" then seen = true; return nil end
      if seen and s.text:match("^%d+$") then
        done = true
        return pandoc.Str(prefix .. (tonumber(s.text) + offset))
      end
    end
  })
end
