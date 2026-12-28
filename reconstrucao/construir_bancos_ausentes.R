# Reconstrução dos bancos ausentes do projeto APQ1-2019 (Petro-rendas)
# Os arquivos originais viviam em ~/osf_petro_rendas_faperj e se perderam.
# Fontes usadas (todas locais):
#   ~/dados_municipais/PETRO_RENDAS/banco_relatorio.Rda
#   ~/dados_municipais/REELEICAO/bd_reeleicao.Rda
#   ~/codigos_dissertacao_completos/.../socioeconomicas.sav (cópia íntegra)
#   ~/hd-acervo/petro_rendas/vari_reeleicao_2000_2020/... (eleitos e candidatos)
suppressPackageStartupMessages({
  library(tidyverse); library(geobr); library(sf); library(haven)
})
msg <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n", sep="")

bb <- path.expand("~/osf_petro_rendas_faperj/bancos_base")
stopifnot(dir.exists(bb))

## ---------- 1. estado e mapa_royalites ----------
msg("carregando banco_relatorio")
load(file.path(bb, "banco_relatorio.Rda"))
stopifnot(exists("banco_relatorio"))

msg("geobr: municípios e estados")
mun <- read_municipality(year = 2020, showProgress = FALSE) |> select(code_muni)
estado <- read_state(year = 2020, showProgress = FALSE)
save(estado, file = file.path(bb, "estado.Rda"))
msg("estado salvo:", nrow(estado), "UFs")

mapa_royalites <- banco_relatorio |>
  dplyr::select(id_municipio, ano, valor_receitas_royalties, populacao) |>
  dplyr::filter(!is.na(id_municipio)) |>
  dplyr::mutate(id_municipio = as.numeric(id_municipio)) |>
  dplyr::inner_join(mun, by = c("id_municipio" = "code_muni")) |>
  st_as_sf()
save(mapa_royalites, file = file.path(bb, "mapa_royalties.Rda"))
msg("mapa_royalites salvo:", nrow(mapa_royalites), "linhas; anos:", paste(range(mapa_royalites$ano), collapse="-"))

## ---------- 2. pref_eleitos ----------
source("reconstrucao/construir_pref_eleitos.R")
