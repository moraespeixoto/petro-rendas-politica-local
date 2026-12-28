# pref_eleitos: um prefeito eleito por município e eleição ordinária (2004-2020).
# Rodar da raiz do repositório. Fontes: ~/hd-acervo/petro_rendas (TSE).
suppressPackageStartupMessages({library(tidyverse); library(haven)})
if (!exists("msg")) msg <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n", sep="")
if (!exists("bb")) bb <- path.expand("~/osf_petro_rendas_faperj/bancos_base")

## ---------- 2. pref_eleitos ----------
base_eleitos <- Sys.getenv("PETRO_BANCOS_BASE", "bancos_base")

csv_eleitos <- function(ano, arq) {
  readr::read_csv(file.path(base_eleitos, "cpf_pref_eleito", arq),
                  locale = readr::locale(encoding = "latin1"),
                  show_col_types = FALSE) |>
    dplyr::filter(ANO_ELEICAO_V3 == ano) |>
    dplyr::transmute(ano_eleicao = ano, turno = NUM_TURNO_V4, eleicao = DESCRICAO_ELEICAO_V5,
                     id_municipio_tse = as.numeric(SIGLA_UE_V7),
                     uf = SIGLA_UF_V6,
                     cpf = as.character(CPF_CANDIDATO_V14),
                     nome = NOME_CANDIDATO_V11,
                     partido = SIGLA_PARTIDO_V19,
                     sexo = DESCRICAO_SEXO_V31)
}
# pref_eleito_04.csv traz, no lugar dos 43 eleitos no 2º turno de 2004, os 50
# eleitos no 2º turno de 2012 (ANO_ELEICAO_V3 == 2012; corrigido em 28/12/2026).
# O filtro de ano acima os retira, e os de 2004 vêm do cadastro final do TSE.
e04_1t <- csv_eleitos(2004, "pref_eleito_04.csv")
e04_2t <- read_sav(file.path(base_eleitos, "cpf_pref_eleito", "final_2004_LIMPO.sav"),
                   col_select = c("SIGLA_UE_V7", "SIGLA_UF_V6", "NUM_TURNO_V4", "CODIGO_CARGO_V9", "DESC_SIT_TOT_TURNO_V43",
                                  "NOME_CANDIDATO_V11", "DESCRICAO_SEXO_V31", "CPF_CANDIDATO_V14", "SIGLA_PARTIDO_V19")) |>
  zap_labels() |>
  dplyr::filter(NUM_TURNO_V4 == 2, CODIGO_CARGO_V9 == 11, trimws(DESC_SIT_TOT_TURNO_V43) == "ELEITO") |>
  dplyr::transmute(ano_eleicao = 2004, id_municipio_tse = as.numeric(SIGLA_UE_V7), uf = SIGLA_UF_V6,
                   cpf = as.character(CPF_CANDIDATO_V14), nome = NOME_CANDIDATO_V11,
                   partido = SIGLA_PARTIDO_V19, sexo = DESCRICAO_SEXO_V31)
stopifnot(nrow(e04_2t) == 43, !any(e04_2t$id_municipio_tse %in% e04_1t$id_municipio_tse))
e04 <- dplyr::bind_rows(e04_1t, e04_2t)
# Londrina, 2008: o eleito em outubro teve o registro negado, e o mandato foi de
# quem venceu a eleição suplementar. Fica o último pleito do ciclo.
e08 <- csv_eleitos(2008, "pref_eleito_08.csv") |>
  dplyr::arrange(id_municipio_tse, grepl("Supl", eleicao)) |>
  dplyr::group_by(id_municipio_tse) |> dplyr::slice_tail(n = 1) |> dplyr::ungroup()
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
pref_eleitos <- dplyr::select(pref_eleitos, -turno, -eleicao)
stopifnot(!any(duplicated(pref_eleitos[!is.na(pref_eleitos$id_municipio_tse), c("ano_eleicao", "id_municipio_tse")])))
save(pref_eleitos, file = file.path(bb, "pref_eleitos.Rda"))
msg("pref_eleitos salvo:", nrow(pref_eleitos), "linhas")
print(pref_eleitos |> dplyr::count(ano_eleicao, sexo))
