# 14_base_2016_original.R
# Base municipal das três especificações da reeleição de 2016 refeitas do estudo original e situação do prefeito em 2016 (cap. 5).
# Ficha: FICHAS_EXTRACAO/dados_municipais.base_2016_original.md. Saídas (fora do git): DADOS/objetos/c5_situacao_2016.tsv e
# DADOS/objetos/c5_base_2016_original.rds, lidas por R/figuras/22_fig_recuperadas_cap5_cap8.R.
# Uso: Rscript R/dados/14_base_2016_original.R   (da raiz)
source("R/figuras/00_util.R"); source("R/00_tratamento.R")
if (!exists("deflator_ipca")) source("R/deflator_ipca.R")
.dir <- function(var, padrao, ...) file.path(path.expand(if (nzchar(Sys.getenv(var))) Sys.getenv(var) else padrao), ...)
.dir_municipais <- function(...) .dir("DADOS_MUNICIPAIS", "~/dados_municipais", ...)
.dir_tse <- function(...) .dir("NOVISSIMOS_DADOS_TSE", "~/novissimos_dados_tse", ...)
.carrega <- function(f, objeto) { e <- new.env(); load(f, envir = e); dplyr::ungroup(get(objeto, envir = e)) }
arquivos <- c(
  bd = .dir_municipais("REELEICAO", "bd_reeleicao.Rda"), saude = .dir_municipais("SAUDE", "BANCO_SAUDE.sav"), demo = .dir_municipais("SOCIODEMOCRAFICAS", "BANCO_DEMOGRAFICO.sav"),
  metro = .dir_municipais("SOCIODEMOCRAFICAS", "metropolitanas.csv"), educ = .dir_municipais("EDUCACAO", "BANCO_EDUCACAO.sav"), rais = .dir_municipais("EMPREGO", "vinculos_empregaticios", "RAIS_NUMERO_VINCULOS.csv"),
  cand = .dir_tse("bancos", "candidaturas", "candidaturas_2016.rds"), pref = "dados/osf/bancos_base/pref_eleitos.Rda", socio = "dados/osf/bancos_base/socioeconomicas.sav", relat = "DADOS/banco_relatorio.Rda")
if (!all(file.exists(arquivos))) stop("ausente: ", paste(arquivos[!file.exists(arquivos)], collapse = ", "))
.partidos_2016 <- c("PMDB", "DEM", "PDT", "PP", "PT", "PR", "PTB", "PSDB", "PSD", "PSB")   # os dez do estudo original; os demais são a referência

base_2016_original <- function() {
  a <- arquivos; num <- function(x) as.numeric(haven::zap_labels(x)); anos <- 2013:2016
  fator <- stats::setNames(deflator_ipca$fator_ipca, deflator_ipca$ano)[as.character(anos)]; stopifnot(!anyNA(fator))
  colunas <- function(d, prefixo, sufixos) vapply(paste0(prefixo, sufixos), function(v) num(d[[v]]), numeric(nrow(d)))
  pref <- .carrega(a[["pref"]], "pref_eleitos") |> dplyr::filter(ano_eleicao == 2012) |>
    dplyr::transmute(tse = id_municipio_tse, cpf = sprintf("%011.0f", as.numeric(cpf)), partido = dplyr::if_else(partido %in% .partidos_2016, partido, "Demais"), mulher = sexo == "FEMININO")
  cand <- readRDS(a[["cand"]]) |> tibble::as_tibble() |> dplyr::filter(CD_CARGO == "11", !suplementar, NR_TURNO == "1") |>
    dplyr::transmute(tse = as.numeric(SG_UE), cpf = NR_CPF_CANDIDATO, superior = DS_GRAU_INSTRUCAO == "SUPERIOR COMPLETO") |> dplyr::distinct(tse, cpf, .keep_all = TRUE)
  relat <- .carrega(a[["relat"]], "banco_relatorio") |> dplyr::filter(ano == 2016) |> dplyr::transmute(id_municipio, populacao, nep_2016 = Nep_PREFEITO, regiao = stats::relevel(factor(regiao), "Norte"))
  s <- haven::read_sav(a[["saude"]]); saude <- tibble::tibble(id_municipio = num(s$IBGE7), recursos_proprios = rowMeans(colunas(s, "PP_I_", anos)),
    saude_siops = as.numeric(colunas(s, "DESP_SAUDE_M_", anos) %*% fator / length(anos)))
  s <- haven::read_sav(a[["demo"]]); demo <- tibble::tibble(id_municipio = num(s$IBGE7), pib_mil = num(s$PIB_PER_2016) * fator[["2016"]] / 1000)
  s <- haven::read_sav(a[["educ"]]); educ <- tibble::tibble(id_municipio = num(s$cod07), educ_finbra = rowMeans(colunas(s, "DEF_Gasto.por.aluno.", anos - 2000)))
  s <- haven::read_sav(a[["socio"]]); socio <- tibble::tibble(id_municipio = num(s$ibge7), idhm_e_10 = num(s$idhm_e_10))
  metro <- utils::read.csv2(a[["metro"]]) |> dplyr::transmute(id_municipio = as.numeric(ibge7), metropolitana = metropolitana == 1)
  rais <- utils::read.csv(a[["rais"]]) |> dplyr::filter(ano %in% c(2013, 2016)) |> dplyr::select(id_municipio, ano, numero_vinculos) |>
    tidyr::pivot_wider(names_from = ano, values_from = numero_vinculos, names_prefix = "v") |> dplyr::transmute(id_municipio = as.numeric(id_municipio), vinculos_10pp = 10 * (v2016 - v2013) / v2013)
  d <- .carrega(a[["bd"]], "bd_reelicao") |> dplyr::filter(SIT_16 %in% 1:2) |> dplyr::transmute(id_municipio, tse = id_municipio_tse, reeleito = as.integer(SIT_16 == 1)) |>
    dplyr::left_join(pref, by = "tse", relationship = "one-to-one") |> dplyr::left_join(cand, by = c("tse", "cpf"), relationship = "one-to-one") |> dplyr::select(-cpf, -tse)
  n0 <- nrow(d); for (x in list(relat, saude, demo, educ, socio, metro, rais)) d <- dplyr::left_join(d, x[!is.na(x$id_municipio), ], by = "id_municipio", relationship = "one-to-one")
  stopifnot(nrow(d) == n0, mean(!is.na(d$superior)) > 0.99, mean(!is.na(d$partido)) == 1, mean(!is.na(d$recursos_proprios)) > 0.98, !anyNA(d$metropolitana), !anyNA(d$vinculos_10pp), !anyNA(d$pib_mil))
  dplyr::mutate(d, partido = factor(partido, c("Demais", .partidos_2016)), saude_100 = saude_siops / 100, educ_mil = educ_finbra / 1000)
}

# Âncoras: RAIS (todos os vínculos do ano, Base dos Dados) e PIB do Brasil em 2016 (IBGE, SIDRA 5938)
r <- utils::read.csv(arquivos[["rais"]]); soma <- vapply(c(2013, 2016), function(k) sum(r$numero_vinculos[r$ano == k]), 0)
if (!identical(as.numeric(soma), c(75400510, 67144598))) stop("RAIS difere do total oficial: ", paste(soma, collapse = ", "))
p <- haven::read_sav(arquivos[["demo"]]); pop <- .carrega(arquivos[["relat"]], "banco_relatorio") |> dplyr::filter(ano == 2016) |> dplyr::select(id_municipio, populacao)
pib <- dplyr::inner_join(tibble::tibble(id_municipio = as.numeric(p$IBGE7), pc = as.numeric(p$PIB_PER_2016)), dplyr::mutate(pop, id_municipio = as.numeric(id_municipio)), by = "id_municipio", relationship = "one-to-one")
razao <- sum(pib$pc * pib$populacao, na.rm = TRUE) / 6269328000e3; cat(sprintf("PIB: %d municípios, razão com o IBGE %.4f\n", nrow(pib), razao)); if (abs(razao - 1) > 0.01) stop("PIB fora da tolerância")

b <- .carrega(arquivos[["bd"]], "bd_reelicao"); stopifnot(nrow(b) == 5570, !anyDuplicated(b$id_municipio), all(b$SIT_16 %in% c(1:4, NA)))
utils::write.table(data.frame(id_municipio = b$id_municipio, situacao_2016 = b$SIT_16), "DADOS/objetos/c5_situacao_2016.tsv", sep = "\t", row.names = FALSE, quote = FALSE, na = "")
d <- base_2016_original(); stopifnot(!"cpf" %in% names(d), nrow(d) == sum(b$SIT_16 %in% 1:2)); saveRDS(d, "DADOS/objetos/c5_base_2016_original.rds"); cat("ok:", nrow(d), "municípios\n")
