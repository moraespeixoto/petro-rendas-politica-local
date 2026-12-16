# Petro-rendas e Política Local

*Competição eleitoral e políticas públicas em municípios produtores de petróleo*

Vitor de Moraes Peixoto · UENF · 2026
Pesquisa financiada pela FAPERJ (APQ1/2019).

**Ler o livro:** <https://moraespeixoto.github.io/petro-rendas-politica-local/>
(o PDF está no botão "Baixar PDF" da capa).

## O que há neste repositório

| Pasta ou arquivo | Conteúdo |
|---|---|
| `*.qmd`, `_quarto.yml` | texto do livro em Quarto |
| `R/` | código R: construção das bases (`R/dados/`), figuras, tabelas e números citados no texto (`R/figuras/`) e a definição do tratamento (`R/00_tratamento.R`) |
| `reconstrucao/` | scripts que reconstroem os bancos usados nos capítulos |
| `README_DADOS.md`, `FICHAS_EXTRACAO/` | fontes de dados, decisões de extração e âncoras oficiais de cada base |
| `bibliography/` | referências e estilo ABNT |
| `custom*.scss`, `assets/` | tema do site, fontes (licença OFL em `assets/fonts/OFL.txt`) e MathJax |
| `docs/` | site gerado, publicado pelo GitHub Pages |

## Dados

Os dados não estão no repositório. Todas as fontes são públicas (ANP, Tesouro
Nacional/SICONFI, IBGE, DATASUS, TSE), e `README_DADOS.md` diz como obter cada
uma e o que pode ser redistribuído.

## Como reproduzir

1. Obter os dados conforme `README_DADOS.md`.
2. Construir as bases com os scripts de `R/dados/` e `reconstrucao/`.
3. Renderizar o livro na raiz: `quarto render`.

## Licença

A definir.
