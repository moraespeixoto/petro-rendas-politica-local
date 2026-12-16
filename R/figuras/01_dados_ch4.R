# R/figuras/01_dados_ch4.R
# Prepara TUDO que as figuras do cap. 4 leem, a partir dos dados reais:
#   DADOS/banco_relatorio.Rda, DADOS/PNUD_Atlas_municipal.Rda,
#   DADOS/DADOS/processed/*.RDS, R/00_tratamento.R, R/deflator_ipca.R.
#
# Espelha o bloco de setup do qmd do cap. 4 (mesmos filtros, mesmas sementes,
# Mesma referência de event time), para que a figura nova reproduza a mesma
# estimativa que a antiga. Nada aqui é dado inventado.
#
# Saída (cache, não versionado): saidas/cache/ch4_dados.rds
#   $painel, $painel_es, $dose_bonanca, $base_match_foco, $base_match,
#   $match_out, $match_lista, $coefs_did, $coefs_es (lista), $medias_pre,
#   $es_modelos, $did_modelos
#
# Uso: source("R/figuras/00_util.R"); source("R/figuras/01_dados_ch4.R")

# permite rodar este arquivo sozinho a partir da raiz do projeto
if (!exists("raiz_projeto", mode = "function")) {
  source(file.path("R", "figuras", "00_util.R"))
}

suppressPackageStartupMessages({
  library(fixest)
  library(MatchIt)
})

.arquivo_cache_ch4 <- .dir_cache("ch4_dados.rds")
.insumos_ch4 <- function() .insumos_tratamento("R/figuras/01_dados_ch4.R",
                                               "DADOS/ibge/populacao_censos_municipio_ano.csv",
                                               "DADOS/objetos/csap_municipio_ano.csv")


prepara_ch4 <- function(forcar = FALSE) {
  if (file.exists(.arquivo_cache_ch4) && !forcar) {
    out <- readRDS(.arquivo_cache_ch4)
    if (identical(out$insumos, .insumos_ch4())) {
      message("[01_dados_ch4] cache com os mesmos insumos, reutilizando: ", .arquivo_cache_ch4)
      return(out)
    }
    message("[01_dados_ch4] insumos mudaram: reestimando.")
  }

  .falta(c("fixest", "MatchIt", "purrr", "MatchIt"))
  raiz <- raiz_projeto()

  source(file.path(raiz, "R", "00_tratamento.R"))
  source(file.path(raiz, "R", "deflator_ipca.R"))

  # -------------------------------------------------------------------------
  # 1. Dados brutos (idêntico ao chunk carrega-dados do qmd)
  # -------------------------------------------------------------------------
  message("[01_dados_ch4] carregando PNUD 2010 e banco_relatorio...")
  load(file.path(raiz, "DADOS", "PNUD_Atlas_municipal.Rda"))
  pnud_2010 <- PNUD_Atlas_municipal |>
    dplyr::filter(ANO == 2010) |>
    dplyr::select(Codmun7, Codmun6, UF, IDHM, IDHM_E, IDHM_L, IDHM_R,
                  GINI, RDPC, PPOB, PMPOB, POP, ESPVIDA, MORT5, T_AGUA, T_LUZ) |>
    dplyr::rename(id_municipio = Codmun7, cod_ibge6 = Codmun6, sigla_uf = UF) |>
    dplyr::mutate(id_municipio = as.character(id_municipio),
                  cod_ibge6    = as.character(cod_ibge6))

  load(file.path(raiz, "DADOS", "banco_relatorio.Rda"))
  banco_relatorio <- banco_relatorio |>
    dplyr::mutate(id_municipio = as.character(id_municipio))

  proc <- file.path(raiz, "DADOS", "DADOS", "processed")
  esf      <- readRDS(file.path(proc, "egestor_atencao_basica_municipio_ano.RDS")) |>
    dplyr::mutate(id_municipio = as.character(id_municipio))
  mort_inf <- readRDS(file.path(proc, "mortalidade_infantil_municipio_ano.RDS")) |>
    dplyr::mutate(cod_ibge6 = as.character(cod_ibge6))
  # CSAP 2009-2020 da Base dos Dados (R/dados/10_csap_bd.R): contagens; a taxa
  # usa a população dos Censos, como o gasto por habitante
  csap     <- utils::read.csv(file.path(raiz, "DADOS", "objetos", "csap_municipio_ano.csv"),
                              colClasses = c(id_municipio = "character"))
  if (anyDuplicated(csap[c("id_municipio", "ano")])) stop("CSAP com município-ano duplicado")
  cnes     <- readRDS(file.path(proc, "cnes_oferta_aps_municipio_ano.RDS")) |>
    dplyr::mutate(cod_ibge6 = as.character(cod_ibge6))
  workforce <- readRDS(file.path(proc, "ieps_workforce_municipio_ano.RDS")) |>
    dplyr::mutate(id_municipio = as.character(id_municipio))

  # Cobertura vacinal: BCG, pólio e tríplice viral (1ª dose), as três vacinas do
  # calendário infantil com série contínua antes do choque. A pentavalente sai:
  # entra no calendário em 2012, no lugar da tetravalente, e deixaria o desfecho
  # sem anos pré-choque. A média só existe quando as três existem (composição fixa);
  # cobertura acima de 150% ou negativa é registro inválido e vira NA.
  vacinas_raw <- readRDS(file.path(proc, "vacinas_completas.RDS")) |>
    dplyr::mutate(cod_ibge6 = as.character(municipio)) |>
    dplyr::filter(vacina %in% c("poliomelite", "trIplice_viral_D1", "cobertura_bcg"),
                  ano >= 2009) |>
    dplyr::mutate(cobertura = dplyr::if_else(cobertura > 150 | cobertura < 0,
                                             NA_real_, cobertura)) |>
    dplyr::select(cod_ibge6, ano, vacina, cobertura) |>
    tidyr::pivot_wider(names_from = vacina, values_from = cobertura) |>
    dplyr::rename(vac_polio = poliomelite, vac_tv = trIplice_viral_D1, vac_bcg = cobertura_bcg) |>
    dplyr::mutate(cob_vac_inf = (vac_polio + vac_tv + vac_bcg) / 3)

  # -------------------------------------------------------------------------
  # 2. Tratamento único (R/00_tratamento.R) e painel principal
  # -------------------------------------------------------------------------
  message("[01_dados_ch4] construindo dose (2009-2013) e painel principal...")
  serie_s3 <- carregar_serie_s3(raiz)
  dose_bonanca <- calcular_dependencia(serie_s3, 2009:2013) |>
  dplyr::mutate(id_municipio = as.character(id_municipio)) |>   # o cap. 4 usa o código como texto
    dplyr::filter(n_anos >= 3, !is.na(perc_petrodependencia)) |>
    adicionar_dose() |>
    dplyr::rename(dep_bonanca = perc_petrodependencia)
  registrar_lista_tratados("cap4_dose_alta",
                           dose_bonanca$id_municipio[grau_alto(dose_bonanca$categoria_dose) %in% TRUE],
                           raiz = raiz, serie = serie_s3)

  # Denominador: população dos Censos 2000, 2010 e 2022, interpolada
  # (R/dados/08_populacao_censos.R). A estimativa anual do IBGE (populacao) fica
  # no painel só para a sensibilidade do apêndice: é projeção e errou mais nas
  # doses altas.
  pop_censo <- carregar_populacao_censos(raiz)
  # Validação do registro do gasto em saúde, antes do log. O FINBRA traz
  # declarações parciais (saúde de R$ 0,07 mi num ano em que o município gastou
  # dezenas de milhões) e valores impossíveis (saúde maior que a receita inteira).
  # Regra: o gasto em saúde do ano tem de ficar entre 5% e 60% da receita
  # orçamentária líquida do mesmo ano (série S3). O piso fica bem abaixo do mínimo
  # da LC 141 (15% da base de impostos e transferências, que é parte da receita);
  # o teto, acima do maior valor plausível. Sem receita no ano (2004 inteiro e
  # poucos outros), vale a razão à mediana do próprio município, de 1/5 a 5 vezes.
  # Registro inválido vira NA no ano; o município fica na amostra. A sensibilidade
  # a outras regras está no apêndice A.1b (log_saude_pc_bruto guarda a série sem
  # limpeza).
  .regra_saude <- list(razao_receita = c(0.05, 0.60), razao_mediana = c(1/5, 5))
  saude_panel <- banco_relatorio |>
    dplyr::left_join(deflator_ipca, by = "ano") |>
    dplyr::left_join(pop_censo, by = c("id_municipio", "ano"),
                     relationship = "one-to-one") |>
    # dependência, rendas e receita do ano vêm da série S3, não do FINBRA do banco
    dplyr::left_join(dependencia_anual(serie_s3) |>
    dplyr::mutate(id_municipio = as.character(id_municipio)) |>
                       dplyr::select(id_municipio, ano, perc_petro_anual,
                                     rendas_petroleo, receita_orc_liq),
                     by = c("id_municipio", "ano")) |>
    # despesa total (sem intraorçamentárias) para comparar a saúde com o resto do
    # orçamento: válida se ficar entre metade e o dobro da receita do ano
    dplyr::mutate(razao_desp_rec = despesas_exceto_intraorcamentarias / receita_orc_liq,
                  despesa_r = dplyr::if_else(!is.na(razao_desp_rec) & razao_desp_rec >= 0.5 &
                                               razao_desp_rec <= 2,
                                             despesas_exceto_intraorcamentarias * fator_ipca, NA_real_),
                  receita_r = receita_orc_liq * fator_ipca) |>
    dplyr::mutate(saude_bruto  = dplyr::if_else(saude > 0, saude * fator_ipca, NA_real_),
                  razao_receita = saude / receita_orc_liq) |>
    dplyr::group_by(id_municipio) |>
    dplyr::mutate(razao_mediana = (saude_bruto / pop_censo) /
                    stats::median(saude_bruto / pop_censo, na.rm = TRUE)) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      saude_valido = dplyr::case_when(
        is.na(saude_bruto) ~ NA,
        !is.na(razao_receita) ~ razao_receita >= .regra_saude$razao_receita[1] &
                                razao_receita <= .regra_saude$razao_receita[2],
        TRUE ~ razao_mediana >= .regra_saude$razao_mediana[1] &
               razao_mediana <= .regra_saude$razao_mediana[2]),
      saude_r       = dplyr::if_else(saude_valido %in% TRUE, saude_bruto, NA_real_),
      saude_pc      = saude_r / pop_censo,
      log_saude_tot = log(saude_r),
      log_saude_pc  = log_saude_tot - log(pop_censo),
      log_saude_pc_bruto = log(saude_bruto) - log(pop_censo),
      log_saude_pc_proj = log_saude_tot - log(populacao),
      log_pop_censo = log(pop_censo)) |>
    dplyr::select(id_municipio, ano, fator_ipca, saude_bruto, saude_valido, razao_receita,
                  razao_mediana, saude_r, saude_pc, log_saude_tot, log_saude_pc,
                  log_saude_pc_bruto, log_saude_pc_proj, log_pop_censo, pop_censo, populacao,
                  perc_petro_anual, rendas_petroleo, receita_orc_liq, despesa_r, receita_r,
                  razao_desp_rec) |>
    # primeiro estágio: petro-rendas por habitante, R$ de jan/2023
    dplyr::mutate(rendas_pc = rendas_petroleo * fator_ipca / pop_censo)
  if (any(saude_panel$saude_valido %in% FALSE & !is.na(saude_panel$saude_r)))
    stop("[01_dados_ch4] registro inválido de saúde sobreviveu à regra")

  painel <- dose_bonanca |>
    dplyr::left_join(saude_panel, by = "id_municipio") |>
    dplyr::left_join(esf |> dplyr::select(id_municipio, ano, eg_cob_esf, eg_cob_ab, eg_n_equipes_esf),
                     by = c("id_municipio", "ano")) |>
    dplyr::left_join(workforce |> dplyr::select(id_municipio, ano, tx_med, tx_enf),
                     by = c("id_municipio", "ano")) |>
    dplyr::left_join(pnud_2010 |> dplyr::select(id_municipio, cod_ibge6, POP),
                     by = "id_municipio") |>
    dplyr::left_join(mort_inf |> dplyr::select(cod_ibge6, ano, tmi, tmi_trienal),
                     by = c("cod_ibge6", "ano")) |>
    dplyr::left_join(csap, by = c("id_municipio", "ano"), relationship = "many-to-one") |>
    dplyr::mutate(tx_hosp_csap = 1e5 * n_hosp_csap / pop_censo,
                  tx_mort_csap = 1e5 * n_obitos_csap / pop_censo,
                  # equipes de saúde da família por 10 mil habitantes dos Censos: a
                  # cobertura do e-Gestor divide 3.450 pessoas por equipe pela
                  # estimativa anual do IBGE e tem teto de 100%
                  esf_eq_10k = 1e4 * eg_n_equipes_esf / pop_censo) |>
    dplyr::left_join(cnes |> dplyr::select(cod_ibge6, ano, cnes_ubs_p10k, cnes_acs_aps_p10k),
                     by = c("cod_ibge6", "ano")) |>
    dplyr::left_join(vacinas_raw, by = c("cod_ibge6", "ano")) |>
    # o preço caiu em 2014 e os pagamentos da ANP, em 2015 (cap. 3): o pós-choque
    # começa em 2015; 2014 como primeiro ano pós fica na sensibilidade
    dplyr::mutate(event_time = ano - 2013,
                  post2014   = as.integer(ano >= 2014),
                  pos2015    = as.integer(ano >= 2015)) |>
    dplyr::mutate(saude_pc_w = pmin(pmax(saude_pc,
                                         quantile(saude_pc, .01, na.rm = TRUE)),
                                    quantile(saude_pc, .99, na.rm = TRUE)))

  painel_es <- painel |>
    dplyr::filter(ano >= 2009, ano <= 2020, !is.na(dose_num))

  # -------------------------------------------------------------------------
  # 3. Matching (mesmos modelos e semente do qmd)
  # -------------------------------------------------------------------------
  message("[01_dados_ch4] matching KNN (k = 1, 2, 3, 5) e modelo final k = 3...")
  base_match_foco <- pnud_2010 |>
    dplyr::inner_join(
      dose_bonanca |> dplyr::select(id_municipio, municipio, categoria_dose,
                                    dose_num, dep_bonanca),
      by = "id_municipio") |>
    dplyr::filter(categoria_dose %in% c("Insignificante", "Alta", "Ext. Alta"),
                  !is.na(IDHM), !is.na(GINI), !is.na(RDPC), !is.na(POP),
                  !is.na(PPOB), !is.na(ESPVIDA), !is.na(MORT5)) |>
    dplyr::mutate(log_pop = log(POP), log_rdpc = log(RDPC),
                  tratado = as.integer(grau_alto(categoria_dose) %in% TRUE))

  base_match <- pnud_2010 |>
    dplyr::inner_join(dose_bonanca |> dplyr::select(id_municipio, categoria_dose,
                                                    dose_num, dep_bonanca),
                      by = "id_municipio") |>
    dplyr::filter(!is.na(IDHM), !is.na(GINI), !is.na(RDPC), !is.na(POP)) |>
    dplyr::mutate(log_pop = log(POP), log_rdpc = log(RDPC),
                  tratado = as.integer(grau_alto(categoria_dose) %in% TRUE))

  ratios_teste <- c(1, 2, 3, 5)
  set.seed(42)
  match_lista <- purrr::map(ratios_teste, \(k) {
    MatchIt::matchit(
      tratado ~ IDHM + GINI + log_rdpc + log_pop + PPOB + ESPVIDA + MORT5,
      data = base_match_foco, method = "nearest",
      distance = "mahalanobis", ratio = k)
  })
  names(match_lista) <- paste0("k", ratios_teste)

  set.seed(42)
  match_out <- MatchIt::matchit(
    tratado ~ IDHM + GINI + log_rdpc + log_pop + PPOB + ESPVIDA + MORT5,
    data = base_match, method = "nearest", distance = "mahalanobis", ratio = 3)

  # SMD por k, direto do summary() do MatchIt (não de barra inventada)
  vars_cov <- c("IDHM", "GINI", "log_rdpc", "log_pop", "PPOB", "ESPVIDA", "MORT5")
  smd_por_ratio <- purrr::imap_dfr(match_lista, \(m, nm) {
    s_mat <- summary(m)$sum.matched
    linhas <- rownames(s_mat)[rownames(s_mat) %in% vars_cov]
    tibble(
      k = as.integer(sub("\\D", "", nm)),
      n_obs = nrow(MatchIt::match.data(m)),
      smd_medio = mean(abs(s_mat[linhas, "Std. Mean Diff."]), na.rm = TRUE),
      smd_max   = max(abs(s_mat[linhas, "Std. Mean Diff."]), na.rm = TRUE),
      prop_ok   = mean(abs(s_mat[linhas, "Std. Mean Diff."]) < 0.1, na.rm = TRUE)
    )
  })

  # -------------------------------------------------------------------------
  # 4. Event studies e DiD estático (especificações do qmd, fixest)
  # -------------------------------------------------------------------------
  message("[01_dados_ch4] estimando event studies e DiD (fixest)...")

  # DESFECHO PRINCIPAL (log do gasto em saúde): usa a amostra completa
  # 2004-2020, que e a especificacao canonica da F2b/F3 do livro
  # (beta = -0,0178, p = 0,033; evento 2016-2020 de -2,3% a -2,7%).
  # O chunk antigo restringia a 2010-2020 e por isso imprimia -2,2%, divergindo
  # do texto que reporta -1,8%. O restante dos desfechos mantem a janela do qmd,
  # porque as fontes comecam depois e nao foram reestimadas na F2.
  painel_saude_full <- painel |>
    dplyr::filter(!is.na(dose_num), !is.na(log_saude_pc))

  # amostras por desfecho: mesmos filtros do qmd (e a amostra canonica do gasto)
  dados_es <- list(
    es_saude     = painel_saude_full,
    es_esf       = painel_es |> dplyr::filter(!is.na(eg_cob_esf)),
    es_vac       = painel_es |> dplyr::filter(!is.na(cob_vac_inf)),
    es_hosp      = painel_es |> dplyr::filter(!is.na(tx_hosp_csap)),
    es_mort_csap = painel_es |> dplyr::filter(!is.na(tx_mort_csap)),
    es_tmi       = painel_es |> dplyr::filter(!is.na(tmi), ano >= 2012),
    es_med       = painel_es |> dplyr::filter(!is.na(tx_med))
  )
  refs_es <- c(es_saude = -1, es_esf = -1, es_vac = -1, es_hosp = -1,
               es_mort_csap = -1, es_tmi = -1, es_med = -1)
  desfecho_es <- c(es_saude = "log_saude_pc", es_esf = "eg_cob_esf",
                   es_vac = "cob_vac_inf", es_hosp = "tx_hosp_csap",
                   es_mort_csap = "tx_mort_csap", es_tmi = "tmi",
                   es_med = "tx_med")

  # duas versões lado a lado: efeitos fixos de ano e de UF × ano (choques estaduais)
  efeitos_fixos <- c(ano = "id_municipio + ano", uf_ano = "id_municipio + sigla_uf^ano")
  .es <- function(fe) purrr::imap(dados_es, function(d, nm) {
    f <- stats::as.formula(paste0(
      desfecho_es[[nm]], " ~ i(event_time, dose_num, ref = ", refs_es[[nm]],
      ") | ", efeitos_fixos[[fe]]))
    fixest::feols(f, data = d, cluster = ~id_municipio)
  })
  es_modelos    <- .es("ano")
  es_modelos_uf <- .es("uf_ano")

  # janela amostral efetiva de cada modelo (vai na legenda/tabela)
  janelas <- purrr::imap_dfr(dados_es, function(d, nm) {
    tibble::tibble(modelo = nm, ano_min = min(d$ano), ano_max = max(d$ano),
                   n = stats::nobs(es_modelos[[nm]]),
                   n_municipios = dplyr::n_distinct(d$id_municipio))
  })

  coefs_es <- purrr::imap(es_modelos, \(m, nm) coefs_es(m, ref = refs_es[[nm]]))

  # DiD estático: mesmas amostras dos event studies (uma linha por desfecho)
  mapa_did <- c(did_saude = "es_saude", did_esf = "es_esf", did_vac = "es_vac",
                did_hosp = "es_hosp", did_mort_cs = "es_mort_csap",
                did_tmi = "es_tmi", did_med = "es_med")
  .did <- function(fe) purrr::imap(mapa_did, function(es_key, did_key) {
    f <- stats::as.formula(paste0(
      desfecho_es[[es_key]], " ~ dose_num:pos2015 | ", efeitos_fixos[[fe]]))
    fixest::feols(f, data = dados_es[[es_key]], cluster = ~id_municipio)
  })
  did_modelos    <- .did("ano")
  did_modelos_uf <- .did("uf_ano")
  janelas_did <- purrr::imap_dfr(mapa_did, function(es_key, did_key) {
    tibble::tibble(desfecho = did_key, n = stats::nobs(did_modelos[[did_key]]),
                   ano_min = min(dados_es[[es_key]]$ano),
                   ano_max = max(dados_es[[es_key]]$ano))
  })
  coefs_did_tab <- dplyr::bind_rows(
    coefs_did(did_modelos)    |> dplyr::mutate(efeitos = "ano"),
    coefs_did(did_modelos_uf) |> dplyr::mutate(efeitos = "uf_ano"))

  # -------------------------------------------------------------------------
  # 5. Médias pré-choque (para pôr as estimativas em % do nível de base)
  # -------------------------------------------------------------------------
  # nível de 2009-2013 dos municípios de dose Ext. Alta: a base em que o livro
  # lê o contraste Ext. Alta − Insignificante (a mesma de R/figuras/16_insumos.R)
  medias_pre <- painel_es |>
    dplyr::filter(ano <= 2013, dose_num == 5) |>
    dplyr::summarise(
      log_saude_pc = mean(log_saude_pc, na.rm = TRUE),
      saude_pc     = mean(saude_pc, na.rm = TRUE),
      eg_cob_esf   = mean(eg_cob_esf, na.rm = TRUE),
      cob_vac_inf  = mean(cob_vac_inf, na.rm = TRUE),
      tx_hosp_csap = mean(tx_hosp_csap, na.rm = TRUE),
      tx_mort_csap = mean(tx_mort_csap, na.rm = TRUE),
      tmi          = mean(tmi, na.rm = TRUE),
      tx_med       = mean(tx_med, na.rm = TRUE))

  # -------------------------------------------------------------------------
  # 6. Verificação contra ANALISE/base_ch4b.csv (F2a/F2b), se existir
  # -------------------------------------------------------------------------
  caminho_b <- file.path(raiz, "ANALISE", "base_ch4b.csv")
  checagem_base <- NULL
  if (file.exists(caminho_b)) {
    b <- utils::read.csv(caminho_b) |>
      dplyr::mutate(id_municipio = as.character(id_municipio))
    cmp <- b |>
      # a base da F2a dividia pela estimativa anual do IBGE: compara-se no mesmo denominador
      dplyr::inner_join(painel |> dplyr::transmute(id_municipio, ano,
                                                   saude_pc = saude_r / populacao, dose_num),
                        by = c("id_municipio", "ano")) |>
      dplyr::filter(!is.na(saude_pc_defl), !is.na(saude_pc))
    checagem_base <- tibble(
      n = nrow(cmp),
      max_abs_diff_saude_pc = max(abs(cmp$saude_pc_defl - cmp$saude_pc), na.rm = TRUE),
      dose_igual_pct = mean(as.integer(cmp$dose_num.x) == as.integer(cmp$dose_num.y),
                            na.rm = TRUE) * 100
    )
    message(sprintf("[01_dados_ch4] checagem vs base_ch4b.csv: n=%d, diff max saude_pc=%.6f, dose igual=%.1f%%",
                    checagem_base$n, checagem_base$max_abs_diff_saude_pc,
                    checagem_base$dose_igual_pct))
  }

  out <- list(
    painel = painel, painel_es = painel_es,
    dose_bonanca = dose_bonanca,
    base_match_foco = base_match_foco, base_match = base_match,
    match_out = match_out, match_lista = match_lista,
    smd_por_ratio = smd_por_ratio,
    es_modelos = es_modelos, es_modelos_uf = es_modelos_uf,
    coefs_es = coefs_es, refs_es = refs_es,
    janelas = janelas, janelas_did = janelas_did,
    painel_saude_full = painel_saude_full,
    did_modelos = did_modelos, did_modelos_uf = did_modelos_uf,
    coefs_did = coefs_did_tab,
    medias_pre = medias_pre, checagem_base = checagem_base,
    deflator = deflator_ipca, regra_saude = .regra_saude
  )
  out$insumos <- .insumos_ch4()
  saveRDS(out, .arquivo_cache_ch4)
  message("[01_dados_ch4] cache gravado: ", .arquivo_cache_ch4)
  out
}

# Execução direta: Rscript R/figuras/01_dados_ch4.R
if (sys.nframe() == 0L) {
  d <- prepara_ch4(forcar = TRUE)
  cat("\n=== inventário do cache ===\n")
  cat("painel:", nrow(d$painel), "x", ncol(d$painel), "\n")
  cat("painel_es:", nrow(d$painel_es), "linhas\n")
  cat("municípios com dose:", dplyr::n_distinct(d$dose_bonanca$id_municipio), "\n")
  cat("matching foco: tratados =", sum(d$base_match_foco$tratado),
      "| controles =", sum(!d$base_match_foco$tratado), "\n")
  cat("\nDiD (dose x pós-2014):\n"); print(d$coefs_did, n = 20)
  cat("\nEvent study log gasto (coefs):\n"); print(d$coefs_es$es_saude)
  cat("\njanelas amostrais:\n"); print(d$janelas)
  cat("\nmédias pré-choque:\n"); print(d$medias_pre)
  cat("\nchecagem base_ch4b:\n"); print(d$checagem_base)
}
