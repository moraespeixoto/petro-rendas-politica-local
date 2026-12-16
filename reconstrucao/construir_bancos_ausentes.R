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
base_eleitos <- Sys.getenv("PETRO_BANCOS_BASE", "bancos_base")

csv_eleitos <- function(ano, arq) {
  readr::read_csv(file.path(base_eleitos, "cpf_pref_eleito", arq),
                  locale = readr::locale(encoding = "latin1"),
                  show_col_types = FALSE) |>
    dplyr::transmute(ano_eleicao = ano,
                     id_municipio_tse = as.numeric(SIGLA_UE_V7),
                     uf = SIGLA_UF_V6,
                     cpf = as.character(CPF_CANDIDATO_V14),
                     nome = NOME_CANDIDATO_V11,
                     partido = SIGLA_PARTIDO_V19,
                     sexo = DESCRICAO_SEXO_V31)
}
e04 <- csv_eleitos(2004, "pref_eleito_04.csv")
e08 <- csv_eleitos(2008, "pref_eleito_08.csv")
e12 <- csv_eleitos(2012, "pref_eleito_12.csv")

le16 <- read_sav(file.path(base_eleitos, "cpf_pref_eleito", "pref_eleito_16.sav")) |>
  dplyr::transmute(ano_eleicao = 2016,
                   id_municipio_tse = as.numeric(TSE),
                   cpf = as.character(cpf_cand_eleito_ord_2016),
                   nome = nome_cand_eleito_ord_2016,
                   partido = sigla_partido_cand_eleito_ord_2016)
sexo16 <- read_sav(file.path(base_eleitos, "cpf_candidatos", "pref_cand_16.sav")) |>
  dplyr::filter(as.character(CODIGO_CARGO_V9) == "11") |>
  dplyr::transmute(cpf = as.character(CPF_CANDIDATO_V14), sexo = DESCRICAO_SEXO_V31) |>
  dplyr::distinct(cpf, .keep_all = TRUE)
e16 <- dplyr::left_join(le16, sexo16, by = "cpf")

le20 <- read_sav(file.path(base_eleitos, "cpf_pref_eleito", "pref_eleito_20.sav")) |>
  dplyr::transmute(ano_eleicao = 2020,
                   id_municipio_tse = as.numeric(TSE),
                   uf = SG_UF,
                   cpf = as.character(cpf_cand_eleito_ord_2020),
                   nome = NM_CANDIDATO,
                   partido = NA_character_)
# 2020: a base de candidatos de 2020 nao traz sexo; nao e necessaria para o ciclo
e20 <- le20 |> dplyr::mutate(sexo = NA_character_)

pref_eleitos <- dplyr::bind_rows(e04, e08, e12, e16, e20) |>
  dplyr::mutate(sexo = toupper(trimws(sexo)),
                sexo = dplyr::case_when(sexo %in% c("MASCULINO","FEMININO") ~ sexo, TRUE ~ NA_character_))
save(pref_eleitos, file = file.path(bb, "pref_eleitos.Rda"))
msg("pref_eleitos salvo:", nrow(pref_eleitos), "linhas")
print(pref_eleitos |> dplyr::count(ano_eleicao, sexo))
