-- Só no HTML: imagens carregam sob demanda (loading="lazy").
-- Não toca no PDF: o filtro só é declarado em format: html.
function Image(img)
  if quarto.doc.is_format("html") and not img.attributes["loading"] then
    img.attributes["loading"] = "lazy"
  end
  return img
end
