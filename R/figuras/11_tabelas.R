# R/figuras/11_tabelas.R
# Gera saidas/TABELAS.md: os números por trás de cada figura, com unidade,
# IC e N. É o complemento obrigatório do FIGURAS.md: nenhuma figura afirma um
# valor que não esteja reproduzido aqui a partir do objeto estimado.
#
# Uso: Rscript R/figuras/11_tabelas.R

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

saida <- file.path(raiz_projeto(), "saidas", "TABELAS.md")
linhas <- c(
  "# Tabelas de apoio das figuras não-mapa",
  "",
  "Gerado por `R/figuras/11_tabelas.R` a partir dos objetos estimados no cache",
  "(`saidas/cache/`). Cada número de figura sai daqui; nenhum é digitado.",
  ""
)

fmt <- function(x, d = 3) fmt_num(x, d)
fmt_ic <- function(lo, hi, d = 3) paste0("[", fmt(lo, d), "; ", fmt(hi, d), "]")
tab_md <- function(df) {
  cab <- paste0("| ", paste(names(df), collapse = " | "), " |")
  sep <- paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|")
  corpo <- apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))
  c(cab, sep, corpo)
}

# ---------------------------------------------------------------------------
# 1. DiD estático do cap. 4
# ---------------------------------------------------------------------------
arq <- .dir_cache("ch4_dados.rds")
if (file.exists(arq)) {
  d <- readRDS(arq)
  meta <- tibble::tribble(
    ~desfecho,      ~rotulo,                  ~unidade,
    "did_saude",    "Gasto em saúde (log)",   "% (log)",
    "did_esf",      "Cobertura ESF",          "p.p.",
    "did_vac",      "Cobertura vacinal",      "p.p.",
    "did_med",      "Médicos",                "médicos por mil hab.",
    "did_hosp",     "Internações por CSAP",   "por 100 mil hab.",
    "did_mort_cs",  "Óbitos por CSAP",        "por 100 mil hab.",
    "did_tmi",      "Mortalidade infantil",   "por mil nascidos vivos")
  t1 <- d$coefs_did |>
    dplyr::left_join(meta, by = "desfecho") |>
    dplyr::left_join(d$janelas_did |>
                       dplyr::rename(n_modelo = n, ano_ini = ano_min,
                                     ano_fim = ano_max),
                     by = "desfecho") |>
    dplyr::mutate(
      `β (bruto)` = fmt(estimate, 4),
      `EP` = fmt(std.error, 4),
      `IC 95% (bruto)` = fmt_ic(conf.low, conf.high, 4),
      `p` = ifelse(p.value < 0.001, "<0,001", fmt(p.value, 3)),
      `N` = format(n_modelo, big.mark = "."),
      `janela` = paste0(ano_ini, "–", ano_fim)) |>
    dplyr::select(Desfecho = rotulo, `Efeitos fixos` = efeitos, `Unidade bruta` = unidade,
                  `β (bruto)`, EP, `IC 95% (bruto)`, p, N, janela)
  linhas <- c(linhas,
    "## 1. DiD estático — `dose_num:pos2015`, efeitos de ano e de UF × ano (fig-did-coef)", "",
    "Coeficiente por **unidade** da escala de dose (0 a 5). O contraste Insignificante →",
    "Ext. Alta é 5 × β. Em log, o efeito em % é (exp(β) − 1) × 100.",
    "", tab_md(t1), "")
}

# ---------------------------------------------------------------------------
# 2. Event studies — coeficientes e teste conjunto de pré-tendência
# ---------------------------------------------------------------------------
if (file.exists(arq)) {
  d <- readRDS(arq)
  # a função .pre_tendencia vive em 02_fig_event_studies.R
  if (!exists(".pre_tendencia", mode = "function")) {
    source(file.path(raiz_projeto(), "R", "figuras", "02_fig_event_studies.R"))
  }
  pre <- purrr::imap_dfr(d$es_modelos, function(m, nm) {
    p <- .pre_tendencia(m, d$refs_es[[nm]])
    tibble::tibble(Modelo = nm, `gl` = p$df, `p (Wald pré-tendência)` = p$p)
  }) |>
    dplyr::mutate(`p (Wald pré-tendência)` =
                    ifelse(is.na(`p (Wald pré-tendência)`), "não calculável",
                           fmt(`p (Wald pré-tendência)`, 4)))
  linhas <- c(linhas,
    "## 2. Teste conjunto de pré-tendência (Wald) — apêndice A.1", "",
    "H0: todos os coeficientes pré-2014 são iguais a zero. É o teste que a caption",
    "antiga de A.1 prometia e a tabela antiga não fazia (só listava coeficientes).",
    "", tab_md(pre), "")

  es_saude <- d$coefs_es$es_saude |>
    dplyr::mutate(ano = 2013 + k,
                  `β (log)` = fmt(estimate, 4),
                  `EP` = fmt(std.error, 4),
                  `%` = fmt((exp(estimate) - 1) * 100, 2),
                  `IC 95% (%)` = paste0("[", fmt((exp(conf.low) - 1) * 100, 2), "; ",
                                        fmt((exp(conf.high) - 1) * 100, 2), "]"),
                  `p` = ifelse(is.na(p.value), "referência",
                               ifelse(p.value < 0.001, "<0,001", fmt(p.value, 3)))) |>
    dplyr::transmute(`k` = k, `ano` = ano, `β (log)` = `β (log)`, `EP`,
                     `%`, `IC 95% (%)`, `p`)
  linhas <- c(linhas,
    "## 3. Event study do gasto em saúde — fig-es-saude (amostra 2004–2020)", "",
    tab_md(es_saude), "")
}

# ---------------------------------------------------------------------------
# 3. Cap. 5 — OR dos glmer
# ---------------------------------------------------------------------------
arq5 <- .dir_cache("ch5.rds")
if (file.exists(arq5)) {
  d5 <- readRDS(arq5)
  if (!exists(".or_glmer", mode = "function")) {
    source(file.path(raiz_projeto(), "R", "figuras", "07_fig_cap5.R"))
  }
  ors <- dplyr::bind_rows(
    .or_glmer(d5$modelo_1, "petro_alta") |>
      dplyr::mutate(rotulo = "Petrodependência Alta ou Ext. Alta (>15%)", incremento = "dummy"),
    .or_glmer(d5$modelo_25, "petro_ext_alta") |>
      dplyr::mutate(rotulo = "Robustez: só Ext. Alta (>25%)", incremento = "dummy"),
    .or_glmer(d5$modelo_11, "soma_rendas_per_capita", incremento = 100) |>
      dplyr::mutate(rotulo = "Royalties per capita", incremento = "por R$ 100 no ciclo"),
    .or_glmer(d5$modelo_1, "log(populacao)") |>
      dplyr::mutate(rotulo = "Log da população", incremento = "por unidade de log"),
    .or_glmer(d5$modelo_1, "idhm_e_10") |>
      dplyr::mutate(rotulo = "IDHM-Educação", incremento = "por unidade"),
    .or_glmer(d5$modelo_1, "Iidhm_r_10") |>
      dplyr::mutate(rotulo = "IDHM-Renda", incremento = "por unidade"),
    .or_glmer(d5$modelo_1, "gini_10") |>
      dplyr::mutate(rotulo = "Índice de Gini", incremento = "por unidade"),
    .or_glmer(d5$modelo_1, "Nep_PREFEITO") |>
      dplyr::mutate(rotulo = "NEP — prefeito", incremento = "por unidade"),
    .or_glmer(d5$modelo_1, "Nep_VEREADOR") |>
      dplyr::mutate(rotulo = "NEP — vereador", incremento = "por unidade"),
    .or_glmer(d5$modelo_1, "DS_GENEROMASCULINO") |>
      dplyr::mutate(rotulo = "Candidato homem (ref.: mulher)", incremento = "dummy")
  ) |>
    dplyr::mutate(
      OR = fmt(estimate, 3), `IC 95%` = paste0("[", fmt(conf.low, 3), "; ",
                                               fmt(conf.high, 3), "]")) |>
    dplyr::transmute(`Termo` = rotulo, `Incremento` = incremento, OR, `IC 95%`)
  linhas <- c(linhas,
    "## 4. Cap. 5 — razões de chance (fig cap5-reeleicao-or)", "",
    paste0("N = ", format(d5$n, big.mark = "."), " candidaturas. IC 95% Wald."),
    "", tab_md(ors), "")
}

# ---------------------------------------------------------------------------
# 4. Cap. 9 — OLS padronizados
# ---------------------------------------------------------------------------
arq9 <- .dir_cache("ch9.rds")
if (file.exists(arq9)) {
  d9 <- readRDS(arq9)
  termo <- "petro_dependentePetro-dependente"
  t4 <- purrr::imap_dfr(d9$modelos, function(m, nm) {
    b <- stats::coef(m); se <- sqrt(diag(stats::vcov(m)))
    y <- stats::model.response(stats::model.frame(m)); dp <- stats::sd(y, na.rm = TRUE)
    tibble::tibble(modelo = nm, bruto = b[[termo]],
                   lo = b[[termo]] - 1.96 * se[[termo]],
                   hi = b[[termo]] + 1.96 * se[[termo]],
                   p = summary(m)$coefficients[termo, 4], n = stats::nobs(m), dp = dp)
  }) |>
    dplyr::mutate(
      `Coef. bruto` = fmt(bruto, 3),
      `IC 95% bruto` = paste0("[", fmt(lo, 3), "; ", fmt(hi, 3), "]"),
      `p` = ifelse(p < 0.001, "<0,001", fmt(p, 3)),
      `DP do desfecho` = fmt(dp, 3),
      `Efeito padronizado (DP)` = fmt(bruto / dp, 3),
      `N` = n) |>
    dplyr::transmute(`Modelo` = modelo, `Coef. bruto`, `IC 95% bruto`, `p`,
                     `DP do desfecho`, `Efeito padronizado (DP)`, `N`)
  linhas <- c(linhas,
    "## 5. Cap. de impactos políticos — OLS da dummy de petrodependência (fig cap9-forest-ols)", "",
    "O efeito bruto está na unidade do desfecho; o padronizado é β ÷ DP do desfecho,",
    "que é o que a figura plota (unidades diferentes não dividem o mesmo eixo).",
    "", tab_md(t4), "")
}

# ---------------------------------------------------------------------------
# 5. SMD por k (matching)
# ---------------------------------------------------------------------------
if (file.exists(arq)) {
  d <- readRDS(arq)
  t5 <- d$smd_por_ratio |>
    dplyr::mutate(k = paste0("k = ", k),
                  `SMD médio` = fmt(smd_medio, 3),
                  `SMD máximo` = fmt(smd_max, 3),
                  `% covariáveis < 0,10` = paste0(fmt(100 * prop_ok, 0), "%"),
                  `N` = format(n_obs, big.mark = ".")) |>
    dplyr::transmute(k, `SMD médio`, `SMD máximo`, `% covariáveis < 0,10`, N)
  linhas <- c(linhas,
    "## 6. Balanço pós-matching por número de pares (fig-smd-ratio)", "",
    tab_md(t5), "")
}

writeLines(linhas, saida, useBytes = TRUE)
cat("[11_tabelas] gravado:", saida, "\n")
