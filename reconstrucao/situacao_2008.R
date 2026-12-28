# Situação do prefeito em 2008 nos municípios em que a lista de eleitos de 2004
# estava errada (ver construir_pref_eleitos.R). A variável SIT_08 de
# bd_reeleicao.Rda foi montada com a mesma lista. Refeita com a regra da legenda
# original (legenda_vari_SIT.txt), sobre o prefeito eleito em 2004:
#   4 = também eleito em 2000; 1 = eleito em 2008; 2 = candidato em 2008 e não
#   eleito; 3 = não foi candidato em 2008.
# SIT_12 foi refeita pela mesma regra em 28/12/2026 e não muda em nenhum deles.
situacao_2008_corrigida <- function(pref_eleitos,
                                    base = Sys.getenv("PETRO_BANCOS_BASE", "bancos_base")) {
  so_num <- function(x) as.numeric(gsub("[^0-9]", "", as.character(x)))
  e04 <- readr::read_csv(file.path(base, "cpf_pref_eleito", "pref_eleito_04.csv"),
                         locale = readr::locale(encoding = "latin1"), show_col_types = FALSE)
  eleito <- function(a) {
    d <- pref_eleitos[pref_eleitos$ano_eleicao == a & !is.na(pref_eleitos$id_municipio_tse), ]
    setNames(so_num(d$cpf), d$id_municipio_tse)
  }
  v04 <- eleito(2004); v08 <- eleito(2008)
  # atingidos: os que traziam o eleito de 2012 e os que tiveram 2º turno em 2004
  m <- union(so_num(e04$SIGLA_UE_V7[e04$ANO_ELEICAO_V3 != 2004]),
             setdiff(as.numeric(names(v04)), so_num(e04$SIGLA_UE_V7[e04$ANO_ELEICAO_V3 == 2004])))
  d00 <- haven::read_sav(file.path(base, "cpf_pref_eleito", "pref_eleito_00.sav"))
  v00 <- setNames(so_num(d00$cpf_cand_eleito_ord_2000), so_num(d00$id_TSE))
  c08 <- haven::read_sav(file.path(base, "cpf_candidatos", "final_limpo_2008.sav"),
                         col_select = c("SIGLA_UE_V7", "CODIGO_CARGO_V9", "CPF_CANDIDATO_V14"))
  c08 <- c08[as.character(c08$CODIGO_CARGO_V9) == "11", ]
  k <- as.character(m); p <- v04[k]
  stopifnot(length(m) == 64, !anyNA(p), !anyNA(v08[k]))
  igual <- function(a) !is.na(a) & a == p
  candidato <- paste(m, p) %in% paste(so_num(c08$SIGLA_UE_V7), so_num(c08$CPF_CANDIDATO_V14))
  data.frame(id_municipio_tse = m, ano_eleicao = 2008,
             situacao_nova = dplyr::case_when(igual(v00[k]) ~ 4, igual(v08[k]) ~ 1, candidato ~ 2, TRUE ~ 3))
}
