-- Replace bookdown-style `\@ref(id)` cross-references to numbered sections
-- with links showing the section number. bookdown::resolve_refs_html() (run
-- by distill) cannot find section labels in pandoc >= 2.x HTML output, so
-- section references are resolved here instead. Other references (figures,
-- tables, equations) are left for bookdown.
local function resolve_section_refs (blocks, sec_numbers)
  if next(sec_numbers) == nil then
    return blocks
  end
  return blocks:walk {
    Str = function (s)
      local text = s.text
      local out = pandoc.List()
      local pos = 1
      while true do
        local i, j, id = text:find('@ref%(([%w%-:_%.]+)%)', pos)
        if not i then break end
        local num = sec_numbers[id]
        if num and text:sub(i - 1, i - 1) ~= '\\' then
          if i > pos then out:insert(pandoc.Str(text:sub(pos, i - 1))) end
          out:insert(pandoc.Link({pandoc.Str(num)}, '#' .. id))
        elseif j >= pos then
          out:insert(pandoc.Str(text:sub(pos, j)))
        end
        pos = j + 1
      end
      if #out == 0 then return nil end
      if pos <= #text then out:insert(pandoc.Str(text:sub(pos))) end
      return out
    end
  }
end

function Pandoc (doc)
  -- Create and number sections. Setting the first parameter to
  -- `true` ensures that headings are numbered.
  doc.blocks = pandoc.utils.make_sections(true, nil, doc.blocks)

  -- Check if doc.blocks is not nil
  if doc.blocks then
    -- Check if walk method exists
    if doc.blocks.walk then
      -- Record the numbers of numbered sections (levels 1 and 2), keyed by
      -- id. make_sections() moves the header id to the enclosing section Div.
      local sec_numbers = {}
      doc.blocks:walk {
        Div = function (d)
          local h = d.content[1]
          if d.identifier ~= '' and d.classes:includes 'section' and
             h and h.t == 'Header' and h.level <= 2 and
             h.attributes['number'] then
            sec_numbers[d.identifier] = h.attributes['number']
          end
        end
      }
      -- Shift the heading levels by 1
      doc.blocks = doc.blocks:walk {
        Header = function (h)
          if h.level > 2 then
            h.classes:insert 'unnumbered'
          end
          h.level = h.level + 1
          return h
        end
      }
      doc.blocks = resolve_section_refs(doc.blocks, sec_numbers)
    else
      print("Error: walk method does not exist")
    end
  else
    print("Error: doc.blocks is nil")
  end

  -- Return the modified document
  return doc
end
