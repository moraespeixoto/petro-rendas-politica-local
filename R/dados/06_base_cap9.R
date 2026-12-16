# R/dados/06_base_cap9.R
# Gerador versionado da base do cap. de impactos políticos (09-impactos-politicos.qmd),
# que substitui ANALISE/base_ch9.csv (sem gerador).
# Portado de "Impactos políticos da Petrodependencia nos municípios fluminenses.qmd"
# (projeto irmão), com três mudanças declaradas:
#   1. tratamento pela regra única do livro (R/00_tratamento.R): dependência de
#      2009-2013 pela série S3; "petrodependente" = os dois graus mais altos da
#      escala (grau_alto()), e não "média >= 25% em 2016-2022";
#   2. sem as exclusões sem justificativa do código antigo (Rio das Flores,
#      3304508, e São José de Ubá, TSE 58343);
#   3. 1º turno, eleição ordinária, e travas de unicidade por município × cargo.
# Entradas: dados/impactos/{ABS_98_24_pop_mun, nep_96_24, resultados_finais_2024_rj}.Rda
# (no MANIFESTO_DADOS) e a série S3.
# Uso: source("R/00_tratamento.R"); source("R/dados/06_base_cap9.R"); gera_base_cap9(raiz)

gera_base_cap9 <- function(raiz = ".") {
  le <- function(nome) {
    e <- new.env()
    load(file.path(raiz, "dados", "impactos", paste0(nome, ".Rda")), envir = e)
    get(ls(e)[1], envir = e)
  }
  abs <- le("ABS_98_24_pop_mun")
  nep <- le("nep_96_24")
  res <- le("resultados_finais_2024_rj")

  # --- comparecimento, brancos e nulos (1º turno, 2024) ----------------------
  abs24 <- abs |>
    dplyr::ungroup() |>
    dplyr::filter(SG_UF == "RJ", ANO_ELEICAO == 2024, NR_TURNO == 1) |>
    dplyr::mutate(DS_CARGO = toupper(DS_CARGO)) |>
    dplyr::filter(DS_CARGO %in% c("PREFEITO", "VEREADOR")) |>
    dplyr::transmute(id_municipio = as.numeric(id_municipio), SG_UE = as.character(SG_UE),
                     DS_CARGO, aptos, p_comp, p_brancos, p_nulos)
  if (anyDuplicated(abs24[c("id_municipio", "DS_CARGO")])) stop("ABS 2024 RJ: município × cargo duplicado")
  if (dplyr::n_distinct(abs24$id_municipio) != 92) stop("ABS 2024 RJ: esperados 92 municípios, há ",
                                                    dplyr::n_distinct(abs24$id_municipio))

  # --- NEP (prefeito e vereador, 2024) --------------------------------------
  nep24 <- nep |>
    dplyr::filter(COD_UF == 33, ANO_ELEICAO == 2024, NR_TURNO == 1) |>
    dplyr::transmute(SG_UE = as.character(SG_UE), DS_CARGO = toupper(DS_CARGO), nep)
  if (anyDuplicated(nep24[c("SG_UE", "DS_CARGO")])) stop("NEP 2024 RJ: município × cargo duplicado")

  # --- fragmentação da câmara (eleitos por partido, 2024) --------------------
  # Índice de Rae sobre cadeiras, 1 - Σ p², como no código de origem. A base
  # antiga (ANALISE/base_ch9.csv) trazia, com o mesmo nome, o número efetivo de
  # partidos por cadeira, 1 / Σ p²; o NEP (votos) é medida separada, de nep_96_24.
  ver <- res |> dplyr::filter(CD_CARGO == 13, NR_TURNO == 1)
  frag <- ver |>
    dplyr::group_by(SG_UE = as.character(SG_UE), NR_PARTIDO) |>
    dplyr::summarise(eleitos = sum(eleito, na.rm = TRUE), .groups = "drop_last") |>
    dplyr::summarise(fragmentacao = 1 - sum((eleitos / sum(eleitos))^2), .groups = "drop") |>
    dplyr::mutate(DS_CARGO = "VEREADOR")

  # --- mulheres: % das candidaturas e % das eleitas --------------------------
  mulheres <- res |>
    dplyr::filter(NR_TURNO == 1, DS_CARGO %in% c("PREFEITO", "VEREADOR")) |>
    dplyr::group_by(SG_UE = as.character(SG_UE), DS_CARGO) |>
    dplyr::summarise(perc_candidaturas = 100 * mean(DS_GENERO == "FEMININO"),
                     perc_candidaturas_eleitas = if (any(eleito == 1, na.rm = TRUE))
                       100 * mean(DS_GENERO[eleito %in% 1] == "FEMININO") else NA_real_,
                     .groups = "drop")

  # --- tratamento: regra única do livro --------------------------------------
  dose <- calcular_dependencia(carregar_serie_s3(raiz), .janela_tratamento) |>
    adicionar_dose() |>
    dplyr::filter(sigla_uf == "RJ") |>
    dplyr::transmute(id_municipio, municipio, sigla_uf, perc_petrodependencia,
                     categoria_dose, dose_num, alta_dependencia = grau_alto(categoria_dose))

  base <- abs24 |>
    dplyr::left_join(nep24, by = c("SG_UE", "DS_CARGO"), relationship = "one-to-one") |>
    dplyr::left_join(frag, by = c("SG_UE", "DS_CARGO"), relationship = "one-to-one") |>
    dplyr::left_join(mulheres, by = c("SG_UE", "DS_CARGO"), relationship = "one-to-one") |>
    dplyr::left_join(dose, by = "id_municipio", relationship = "many-to-one") |>
    dplyr::mutate(petro_dependente = rotulo_grau_alto(alta_dependencia))
  # Sem receita na maior parte da janela, a dependência é NA: o município fica
  # fora dos dois grupos (petro_dependente NA), listado, e nunca vai para "Outros".
  sem_dose <- unique(base$municipio[is.na(base$alta_dependencia)])
  if (length(sem_dose)) message("cap. 9: sem dose de 2009-2013 (receita ausente): ",
                                paste(sem_dose, collapse = ", "))
  if (length(sem_dose) > 3) stop("cap. 9: mais de 3 municípios sem dose")
  if (any(is.na(base$nep))) stop("cap. 9: NEP ausente em ", sum(is.na(base$nep)), " linhas")
  registrar_lista_tratados("cap9_modelos", unique(base$id_municipio[base$alta_dependencia %in% TRUE]),
                           uf = "RJ", raiz = raiz)
  if (nrow(base) != 184) stop("cap. 9: esperadas 184 linhas (92 × 2 cargos), há ", nrow(base))
  base
}
