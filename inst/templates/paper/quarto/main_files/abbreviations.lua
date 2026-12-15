--[[
abbreviations.lua: hover tooltips and a clickable list of abbreviations.

Usage (Quarto front matter):
  filters:
    - abbreviations.lua
  abbr-list:
    NCA: Nationwide Ceasefire Agreement
    KNU: Karen National Union
  abbr-style: Abbreviation     # Word character style for the abbreviations (optional)

Put this where the table should appear:
  ::: {#abbreviations}
  :::

What it does:
  * every abbreviation in the body becomes an internal link to its row of the table;
  * in Word the link has a ScreenTip, so hovering shows the full name
    (Ctrl+click jumps to the table); in HTML it uses a title attribute;
    in PDF it uses \pdftooltip (LaTeX package pdfcomment, loaded automatically);
  * the table is built automatically, sorted alphabetically;
  * headings, citations, existing links and the table itself are left alone;
  * plurals and possessives are recognised (PDFs, NCA's).
]]

local abbr = {}        -- short form -> long form
local style = "Hyperlink"

local function make_id(s)
  return "abbr-" .. s:lower():gsub("[^%w]+", "-"):gsub("%-$", "")
end

local function xml_escape(s)
  return (s:gsub("&", "&amp;"):gsub("<", "&lt;"):gsub(">", "&gt;"):gsub('"', "&quot;"))
end

local latex_map = {["\\"] = "\\textbackslash{}", ["&"] = "\\&", ["%"] = "\\%", ["$"] = "\\$",
                   ["#"] = "\\#", ["_"] = "\\_", ["{"] = "\\{", ["}"] = "\\}",
                   ["~"] = "\\textasciitilde{}", ["^"] = "\\textasciicircum{}"}
local function latex_escape(s)
  return (s:gsub("[\\&%%%$#_{}~^]", latex_map))
end

local function link_for(short)
  local long, id = abbr[short], make_id(short)
  if FORMAT:match("docx") then
    return pandoc.RawInline("openxml", string.format(
      '<w:hyperlink w:anchor="%s" w:tooltip="%s"><w:r><w:rPr><w:rStyle w:val="%s"/></w:rPr>' ..
      '<w:t xml:space="preserve">%s</w:t></w:r></w:hyperlink>',
      id, xml_escape(long), style, xml_escape(short)))
  end
  -- PDF: \pdftooltip (package pdfcomment) shows the full name on hover
  if FORMAT:match("latex") or FORMAT:match("beamer") then
    return pandoc.RawInline("latex", string.format(
      "\\abbrtip{%s}{%s}{%s}", id, latex_escape(short), latex_escape(long)))
  end
  return pandoc.Link(short, "#" .. id, long, pandoc.Attr("", {"abbr"}))
end

-- Split a Str into leading punctuation, the core token, and a trailing part.
-- Returns a list of inlines, or nil if nothing matched.
local function try_str(s)
  local pre, core, post = s:match("^([%(%[\"“]*)(.-)([%)%]%.,;:!%?\"”]*)$")
  if not core or core == "" then return nil end
  local key, suffix = core, ""
  if not abbr[key] then
    for _, suf in ipairs({"'s", "’s", "s"}) do
      if core:sub(-#suf) == suf and abbr[core:sub(1, -#suf - 1)] then
        key, suffix = core:sub(1, -#suf - 1), suf
        break
      end
    end
  end
  if not abbr[key] then return nil end
  local out = {}
  if pre ~= "" then table.insert(out, pandoc.Str(pre)) end
  table.insert(out, link_for(key))
  if suffix .. post ~= "" then table.insert(out, pandoc.Str(suffix .. post)) end
  return out
end

local function build_table()
  local keys = {}
  for k in pairs(abbr) do table.insert(keys, k) end
  table.sort(keys, function(a, b) return a:lower() < b:lower() end)
  local md = {"| Abbreviation | Full name |", "|:--|:--|"}
  for _, k in ipairs(keys) do
    local long = abbr[k]:gsub("|", "\\|")
    table.insert(md, string.format("| [%s]{#%s} | %s |", k, make_id(k), long))
  end
  return pandoc.read(table.concat(md, "\n"), "markdown").blocks
end

local skip = {Header = true, Cite = true, Link = true, Code = true}

local function walk_inlines(inlines)
  local out = pandoc.List()
  for _, el in ipairs(inlines) do
    if el.t == "Str" then
      local r = try_str(el.text)
      if r then out:extend(r) else out:insert(el) end
    elseif skip[el.t] then
      out:insert(el)
    elseif el.content and type(el.content) ~= "string" and el.t ~= "Note" then
      el.content = walk_inlines(el.content)
      out:insert(el)
    else
      out:insert(el)
    end
  end
  return out
end

function Pandoc(doc)
  local m = doc.meta["abbr-list"] or doc.meta.abbreviations
  if not m then return doc end
  for k, v in pairs(m) do abbr[k] = pandoc.utils.stringify(v) end
  if doc.meta["abbr-style"] then style = pandoc.utils.stringify(doc.meta["abbr-style"]) end
  if FORMAT:match("latex") or FORMAT:match("beamer") then
    -- robust, so that it also works inside figure and table captions
    local pkg = "\\usepackage{pdfcomment}\n" ..
      "\\DeclareRobustCommand{\\abbrtip}[3]{\\pdftooltip{\\hyperlink{#1}{#2}}{#3}}"
    if quarto and quarto.doc and quarto.doc.include_text then
      quarto.doc.include_text("in-header", pkg)
    else
      local hi = doc.meta["header-includes"] or pandoc.MetaList({})
      if hi.t ~= "MetaList" then hi = pandoc.MetaList({hi}) end
      hi:insert(pandoc.MetaBlocks({pandoc.RawBlock("latex", pkg)}))
      doc.meta["header-includes"] = hi
    end
  end

  doc.blocks = doc.blocks:walk({
    Div = function(d)
      if d.identifier == "abbreviations" then
        d.content = build_table()
        return d, false          -- do not link inside the table
      end
    end,
    Header = function(h) return h, false end,
    Plain = function(b) b.content = walk_inlines(b.content); return b end,
    Para  = function(b) b.content = walk_inlines(b.content); return b end,
  })
  return doc
end
