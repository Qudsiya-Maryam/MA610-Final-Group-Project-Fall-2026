local function is_hl(el)
  return el.classes:includes("hl")
end

local function xml_escape(text)
  return text:gsub("&", "&amp;"):gsub("<", "&lt;"):gsub(">", "&gt;")
end

local function inlines_to_ooxml(inlines)
  local parts = {}
  local function emit(text, bold, code)
    local rpr = "<w:rPr><w:highlight w:val=\"yellow\"/>"
    if bold then
      rpr = rpr .. "<w:b/><w:bCs/>"
    end
    if code then
      rpr = rpr .. "<w:rFonts w:ascii=\"Consolas\" w:hAnsi=\"Consolas\"/>"
    end
    rpr = rpr .. "</w:rPr>"
    table.insert(parts, "<w:r>" .. rpr .. "<w:t xml:space=\"preserve\">" .. xml_escape(text) .. "</w:t></w:r>")
  end
  local function walk(items, bold, code)
    for _, item in ipairs(items) do
      if item.t == "Str" then
        emit(item.text, bold, code)
      elseif item.t == "Space" then
        emit(" ", bold, code)
      elseif item.t == "SoftBreak" or item.t == "LineBreak" then
        emit(" ", bold, code)
      elseif item.t == "Strong" then
        walk(item.content, true, code)
      elseif item.t == "Emph" then
        walk(item.content, bold, code)
      elseif item.t == "Code" then
        emit(item.text, bold, true)
      elseif item.t == "Link" then
        walk(item.content, bold, code)
      elseif item.t == "Quoted" then
        emit("\"", bold, code)
        walk(item.content, bold, code)
        emit("\"", bold, code)
      else
        emit(pandoc.utils.stringify(item), bold, code)
      end
    end
  end
  walk(inlines, false, false)
  return table.concat(parts)
end

local function highlight_span(el)
  if FORMAT:match("docx") then
    return pandoc.RawInline("openxml", inlines_to_ooxml(el.content))
  elseif FORMAT:match("html") then
    el.attributes["style"] = "background-color: #ffff00;"
    return el
  elseif FORMAT:match("latex") then
    local result = {}
    local buf = {}
    local function flush()
      if #buf == 0 then
        return
      end
      table.insert(result, pandoc.RawInline("latex", "\\hl{"))
      for _, inline in ipairs(buf) do
        table.insert(result, inline)
      end
      table.insert(result, pandoc.RawInline("latex", "}"))
      buf = {}
    end
    for _, item in ipairs(el.content) do
      if item.t == "Link" then
        flush()
        local url = item.target
        if type(url) ~= "string" then
          url = url[1]
        end
        url = url:gsub("\\", "\\textbackslash{}"):gsub("([#%%&_])", "\\%1")
        table.insert(result, pandoc.RawInline("latex", "\\href{" .. url .. "}{\\hl{"))
        for _, inner in ipairs(item.content) do
          table.insert(result, inner)
        end
        table.insert(result, pandoc.RawInline("latex", "}}"))
      else
        table.insert(buf, item)
      end
    end
    flush()
    return result
  end
  return el
end

function Span(el)
  if is_hl(el) then
    return highlight_span(el)
  end
end

local function set_content(block, result)
  if type(result) == "table" and result.t == nil then
    block.content = result
  else
    block.content = {result}
  end
  return block
end

local function highlight_block(block)
  if block.t == "Para" or block.t == "Plain" or block.t == "Header" then
    return set_content(block, highlight_span(pandoc.Span(block.content, pandoc.Attr("", {"hl"}, {}))))
  elseif block.t == "BulletList" or block.t == "OrderedList" then
    for _, item in ipairs(block.content) do
      for i, child in ipairs(item) do
        item[i] = highlight_block(child)
      end
    end
    return block
  elseif block.t == "Div" then
    local blocks = {}
    for _, child in ipairs(block.content) do
      table.insert(blocks, highlight_block(child))
    end
    block.content = blocks
    return block
  end
  return block
end

function Div(el)
  if not is_hl(el) then
    return nil
  end
  local blocks = {}
  for _, child in ipairs(el.content) do
    table.insert(blocks, highlight_block(child))
  end
  return blocks
end
