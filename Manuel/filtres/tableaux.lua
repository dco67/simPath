-- PDF : garder les petits tableaux et les titres de corrigés avec leur contenu.
function Table(t)
  if not FORMAT:match('latex') then return nil end
  local rows = #t.head.rows + #t.foot.rows
  for _,body in ipairs(t.bodies) do rows = rows + #body.head + #body.body end
  if rows <= 14 then
    return {pandoc.RawBlock('latex','\\Needspace{'..tostring(rows+4)..'\\baselineskip}'), t}
  end
end
function Header(h)
  if not FORMAT:match('latex') then return nil end
  local title = pandoc.utils.stringify(h.content)
  if h.level == 2 and title:match('^Chapitre %d+$') then
    return {pandoc.RawBlock('latex','\\Needspace{12\\baselineskip}'), h}
  end
  if h.identifier:match('^sol%-') then
    return {pandoc.RawBlock('latex','\\Needspace{10\\baselineskip}'), h}
  end
end
