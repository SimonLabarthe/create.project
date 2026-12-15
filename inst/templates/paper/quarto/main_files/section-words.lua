-- section-words.lua: prints the words per section (#) and subsection (##) in
-- the terminal at every render, under the totals of the wordcount extension.
-- same rules as its body count: no notes, tables, figures, {.no-count} divs,
-- #refs or #appendix-count, and citations counted as printed (run it with
-- `at: pre-quarto`, after the extension, and before abbreviations.lua, which
-- turns abbreviations into raw LaTeX). a section includes its subsections.
-- a comment such as <!-- [~250 words] --> or <!-- (~240-300 words) --> under a
-- heading is shown next to it as the target.

local function is_word(text)
  return text:match("%P") and not (text:match("“") or text:match("”"))
end

local function count_words(blk)
  local n = 0
  pandoc.walk_block(pandoc.Div({ blk }), {
    Str = function(el) if is_word(el.text) then n = n + 1 end end,
    Code = function(el) local _, k = el.text:gsub("%S+", ""); n = n + k end,
    CodeBlock = function(el) local _, k = el.text:gsub("%S+", ""); n = n + k end,
  })
  return n
end

local function strip(blocks)
  return pandoc.walk_block(pandoc.Div(blocks), {
    Note = function() return {} end,
    Table = function() return {} end,
    Image = function() return {} end,
    Figure = function() return {} end,
    Div = function(el) if el.classes:includes("no-count") then return {} end end,
  }).content
end

local sections = {}
local current_h1, current = nil, nil
local numbers = { 0, 0 }

local function new_entry(hdr)
  local num = ""
  if not hdr.classes:includes("unnumbered") then
    numbers[hdr.level] = numbers[hdr.level] + 1
    if hdr.level == 1 then numbers[2] = 0 end
    num = hdr.level == 1 and tostring(numbers[1]) or (numbers[1] .. "." .. numbers[2])
  end
  return { title = pandoc.utils.stringify(hdr.content), num = num, own = 0, subs = {} }
end

local function walk(blocks)
  for _, b in ipairs(blocks) do
    if b.t == "Div" then
      if b.identifier ~= "refs" and b.identifier ~= "appendix-count" then walk(b.content) end
    elseif b.t == "Header" and b.level <= 2 then
      local e = new_entry(b)
      if b.level == 1 or current_h1 == nil then
        table.insert(sections, e); current_h1 = e
      else
        table.insert(current_h1.subs, e)
      end
      current = e
      e.own = count_words(b)
    elseif b.t == "RawBlock" and b.format == "html" then
      local target = b.text:match("~([%d,%-]+) words")
      if target and current then current.target = target end
    else
      if current == nil then
        current = { title = "(before first heading)", num = "", own = 0, subs = {} }
        table.insert(sections, current); current_h1 = current
      end
      current.own = current.own + count_words(b)
    end
  end
end

local function total(e)
  local t = e.own
  for _, s in ipairs(e.subs) do t = t + s.own end
  return t
end

local function line(label, n, target)
  local pad = 48 - pandoc.text.len(label)
  if pad < 1 then label = pandoc.text.sub(label, 1, 45) .. "..."; pad = 1 end
  print(label .. string.rep(" ", pad) .. string.format("%5d", n) .. (target and ("  / ~" .. target) or ""))
end

local function label(e, indent)
  return indent .. (e.num ~= "" and (e.num .. "  ") or "") .. e.title
end

function Pandoc(doc)
  walk(strip(doc.blocks))
  print("Words by section:")
  print(string.rep("-", 62))
  local grand = 0
  for _, s in ipairs(sections) do
    grand = grand + total(s)
    if total(s) > 0 or s.title ~= "(before first heading)" then
      line(label(s, ""), total(s), s.target)
      for _, sub in ipairs(s.subs) do line(label(sub, "    "), sub.own, sub.target) end
    end
  end
  print(string.rep("-", 62))
  line("Total (= words in text body)", grand)
  print()
  return doc
end
