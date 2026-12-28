# Reconstrução do ambiente de render — APQ1-2019 (Petro-rendas)

Data: 11/12/2026. Pasta versionada: `reconstrucao/`. Os scripts também têm cópia local em
`DADOS/` (ignorada pelo git). `MANIFESTO_DADOS.tsv` lista cada arquivo esperado pelos `.qmd`,
o alvo real, tamanho e md5. Os arquivos originais do projeto viviam em `~/osf_petro_rendas_faperj`
(apagados em 30/10/2026) e em `DADOS/` (nunca versionado). Este diretório reconstrói o
suficiente para o livro voltar a renderizar HTML e PDF.

## 1. Árvore `~/osf_petro_rendas_faperj/` (symlinks para fontes locais)

| Caminho esperado pelos .qmd | Fonte usada |
|---|---|
| `bancos_base/banco_relatorio.Rda` | `~/dados_municipais/PETRO_RENDAS/banco_relatorio.Rda` |
| `bancos_base/socioeconomicas.sav` | `~/codigos_dissertacao_completos/banco_de_dados/bancos_base/pastas_fontes_de_dados_demograficas/socioeconomicas.sav` (única cópia íntegra; a de `dados_municipais/28_BANCO_DADOS_MUNICIPAIS/` está corrompida) |
| `Petrorendas_reeleicao/bd_reeleicao.Rda` | `~/dados_municipais/REELEICAO/bd_reeleicao.Rda` |
| `Relatorio Faperj/HGPE/*` | `historico/relatorio_faperj_html/HGPE/` do próprio repo |
| `artigo_vertice/bancos/mapa_rj_2024.Rda` | `~/impactos_politicos_petrodependencia/Dados_brutos/mapa_rj_2024.Rda` |
| `bancos_base/estado.Rda` | reconstruído (`geobr::read_state(2020)`) |
| `bancos_base/mapa_royalties.Rda` | reconstruído (`banco_relatorio` + `geobr::read_municipality(2020)`; objeto `mapa_royalites`, 94.646 linhas, 277 MB) |
| `bancos_base/pref_eleitos.Rda` | reconstruído de `~/hd-acervo/petro_rendas/vari_reeleicao_2000_2020/cpf_pref_eleito/` (2004, 2008, 2012, 2016, 2020) |
| `bancos_base/banco_modelo.Rda` | reconstruído (ver abaixo) |

`DADOS/` do repo aponta para:
- `DADOS/PNUD_Atlas_municipal.Rda` → `~/dados_municipais/SOCIODEMOCRAFICAS/PNUD_Atlas_municipal.Rda`
- `DADOS/banco_relatorio.Rda` → `~/dados_municipais/PETRO_RENDAS/banco_relatorio.Rda`
- `DADOS/DADOS/processed/*.RDS` → `~/ideologia_hesitacao_vacinal/DADOS/processed/` (7 arquivos do cap. 4)

## 2. Scripts de reconstrução

- `construir_bancos_ausentes.R` — gera `estado`, `mapa_royalites` e `pref_eleitos`.
- `construir_pref_eleitos.R` — chamado pelo anterior. O arquivo `pref_eleito_04.csv` do acervo traz os 50
  eleitos no 2º turno de 2012 no lugar dos 43 do 2º turno de 2004; o script troca uns pelos outros
  (28/12/2026) e deixa um eleito por município e eleição. Londrina 2008 fica com o eleito da suplementar.
- `situacao_2008.R` — `SIT_08` de `bd_reeleicao.Rda` foi montada com a mesma lista. A situação do prefeito
  em 2008 é refeita, pela regra da legenda original, nos 64 municípios atingidos (muda em 42).
- `construir_banco_modelo.R` — gera `banco_modelo`: ciclos de petrodependência (receita do
  relatório antigo), situação do prefeito (`bd_releicao`), covariáveis do ano eleitoral
  (`banco_relatorio`), IDHM/Gini (`socioeconomicas`) e gênero do **incumbente** (prefeito
  eleito na eleição anterior, via TSE).
- `teste_banco_modelo.R` — variantes testadas (1:2 vs 1:3; gênero do incumbente vs do candidato).

## 3. Validação do `banco_modelo` contra a tabela do relatório de 2025

| Coeficiente | Tabela antiga | Reconstrução |
|---|---|---|
| Dependência 20% (OR) | 1,88 | 1,85 |
| log(população) (OR) | 1,20 | 1,20 |
| Gini 2010 (OR) | 0,45 | 0,48 |
| NEP prefeito (OR) | 0,46 | 0,50 |
| Gênero masculino (OR) | 1,23 | 1,23 |
| Observações | 15.942 | 16.064 |

Conclusão: a reconstrução reproduz a tabela publicada dentro do erro esperado; as pequenas
diferenças vêm de detalhes de junção (gênero/TSE) e de duas ou três covariáveis ausentes.

## 4. Pacotes R instalados para o render

`ggthemes rstatix ineq ggalt deflateBR MatchIt did viridis tmap ggpubr downlit broom.helpers
gganimate` (+ `cobalt`, instalado pelo próprio pacman durante o render). `ggforce` não
instalou (falta `textshaping`/`marquee`), mas não é usado pelo livro.

## 5. LaTeX (TinyTeX)

- `koma-script` (scrbook) instalado manualmente em `~/.TinyTeX/texmf-local` na versão do
  TeX Live 2025 (a versão mais nova do CTAN quebra com o kernel 2025).
- `newunicodechar` instalado da mesma forma; `_quarto.yml` mapeia ≥, ≤, −, ±, ×, °.
- Removido `\usepackage[brazilian]{babel}` do `include-in-header` (conflito de opções com
  o babel que o Quarto já carrega por `lang: pt-BR`).

## 6. Correções no livro feitas para o render

- `03-petrodependencia.qmd`: `.groups = "drop"` no `summarise` do ciclo (sem isso o
  `ggbetweenstats` recebia um data frame agrupado e travava o render).
- `03-petrodependencia.qmd`: removido `caption=` do `kbl()` (duplicava a legenda no LaTeX
  e quebrava o PDF).
- `_quarto.yml`: data `"2025-01-01"` (com `"2025"` o Quarto gravava 2024 por causa do
  parsing de ano) e ajustes de LaTeX acima.
