# R/figuras/03_fig_forest_did.R
# Forest plot do DiD estático e as duas figuras de robustez do apêndice A.
#
# Substitui:
#   fig-did-coef                 (forma e cor = especificação)
#   apx-heterogeneidade-porte    (mesmo erro de unidade)
#
# Problema central corrigido: a figura antiga punha no MESMO eixo x coeficientes
# de sete desfechos com unidades incompatíveis (log, p.p., por 100 mil, por mil).
# Comparar comprimento de barra entre unidades diferentes é leitura falsa.
# Aqui todos entram como "efeito de passar da dose 0 (Insignificante) para a
# dose 5 (Ext. Alta), em % do valor pré-choque de cada desfecho" — mesma
# métrica, transformação monotônica declarada, IC 95% transformado ponto a ponto.
#
# A significância não é codificada por cor (estrela não é incerteza): o IC 95%
# cruzando o zero é o que se lê. A cor agrupa famílias de desfecho.
#
# Uso: source(...00_util.); source(...01_dados_ch4.); source(this); faz_forest_did()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

# Famílias de desfecho: a ordem do eixo y é semântica (gasto -> insumos -> desfechos)
meta_familia <- tibble::tribble(
  ~desfecho,      ~familia,    ~rotulo_curto,            ~escala, ~unidade_bruta,  ~col_media_pre,
  "did_saude",    "gasto",     "Gasto em saúde por hab.", "log",   "%",             NA_character_,
  "did_esf",      "insumos",   "Cobertura ESF",           "nivel", "p.p.",          "eg_cob_esf",
  "did_vac",      "insumos",   "Cobertura vacinal",       "nivel", "p.p.",          "cob_vac_inf",
  "did_med",      "insumos",   "Médicos",                 "nivel", "por mil hab.",  "tx_med",
  "did_hosp",     "desfechos", "Internações por CSAP",    "nivel", "por 100 mil",   "tx_hosp_csap",
  "did_mort_cs",  "desfechos", "Óbitos por CSAP",         "nivel", "por 100 mil",   "tx_mort_csap",
  "did_tmi",      "desfechos", "Mortalidade infantil",    "nivel", "por mil nasc.", "tmi"
)

palette_familia <- c(gasto = "#222222", insumos = "#0072B2", desfechos = "#D55E00")
shapes_familia  <- c(gasto = 15, insumos = 16, desfechos = 17)

# Converte o coeficiente (por unidade de dose) em % do valor pré-choque.
# É a mesma leitura do texto do capítulo (-1,8% por unidade em log). Medias pré
# vêm do painel (01_dados_ch4).
.media_pre_desfecho <- function(desfecho, medias_pre) {
  col <- meta_familia$col_media_pre[meta_familia$desfecho == desfecho]
  if (!length(col) || is.na(col) || !col %in% names(medias_pre)) return(NA_real_)
  as.numeric(medias_pre[[col]][1])
}

.did_em_pct <- function(coefs, medias_pre) {
  coefs |>
    dplyr::left_join(meta_familia, by = "desfecho") |>
    dplyr::mutate(
      media_pre = vapply(desfecho, .media_pre_desfecho, numeric(1),
                         medias_pre = medias_pre)
    ) |>
    dplyr::mutate(
      est = dplyr::if_else(escala == "log", (exp(estimate) - 1) * 100,
                           estimate / media_pre * 100),
      lo  = dplyr::if_else(escala == "log", (exp(conf.low) - 1) * 100,
                           conf.low / media_pre * 100),
      hi  = dplyr::if_else(escala == "log", (exp(conf.high) - 1) * 100,
                           conf.high / media_pre * 100),
      cruza_zero = lo <= 0 & hi >= 0,
      familia = factor(familia, levels = c("gasto", "insumos", "desfechos")),
      rotulo_curto = factor(rotulo_curto, levels = rev(meta_familia$rotulo_curto))
    )
}

# ---------------------------------------------------------------------------
# fig-did-coef: forest plot normalizado
# ---------------------------------------------------------------------------
faz_fig_did_coef <- function(dados, salvar = TRUE) {
  # contraste Insignificante -> Ext. Alta (5 passos), nas duas especificações
  cinco <- dados$coefs_did |>
    dplyr::mutate(estimate = 5 * estimate, conf.low = 5 * conf.low, conf.high = 5 * conf.high)
  d <- .did_em_pct(cinco, dados$medias_pre) |>
    dplyr::mutate(y = as.numeric(rotulo_curto) + ifelse(efeitos == "ano", 0.17, -0.17))
  rot_fe <- c(ano = "Efeitos fixos de ano", uf_ano = "Efeitos fixos de UF × ano")
  p <- ggplot2::ggplot(d, ggplot2::aes(y = y)) +
    ggplot2::geom_vline(xintercept = 0, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::geom_hline(yintercept = c(4.5, 1.5), colour = "grey85", linewidth = 0.3) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi, colour = efeitos),
                           orientation = "y", width = 0, linewidth = 0.55) +
    ggplot2::geom_point(ggplot2::aes(x = est, colour = efeitos, shape = efeitos, fill = efeitos),
                        size = 2.2, stroke = 0.3) +
    ggplot2::scale_colour_manual(values = c(ano = "#0c3547", uf_ano = "#D55E00"), labels = rot_fe, name = NULL) +
    ggplot2::scale_fill_manual(values = c(ano = "#0c3547", uf_ano = "#D55E00"), labels = rot_fe, name = NULL) +
    ggplot2::scale_shape_manual(values = c(ano = 21, uf_ano = 24), labels = rot_fe, name = NULL) +
    ggplot2::scale_y_continuous(breaks = seq_along(levels(d$rotulo_curto)),
                                labels = levels(d$rotulo_curto)) +
    ggplot2::scale_x_continuous(labels = function(x) fmt_num(x, 0)) +
    labs_fig(x = "Diferença Ext. Alta − Insignificante depois de 2015 (% do nível pré-choque em Ext. Alta)", y = NULL) +
    tema_fig(base_size = 10) + ggplot2::ylab(NULL) +
    ggplot2::theme(legend.position = "top", panel.grid.major.y = ggplot2::element_blank())
  if (salvar) salva_fig(p, "fig-did-coef", width = 7.4, height = 4.6)
  p
}

# ---------------------------------------------------------------------------
faz_fig_porte <- function(dados, salvar = TRUE) {
  painel <- dados$painel_es |>
    dplyr::filter(!is.na(log_saude_pc), !is.na(POP)) |>
    dplyr::mutate(quartil_pop = dplyr::ntile(POP, 4))

  coefs <- purrr::map_dfr(1:4, function(q) {
    sub <- painel |> dplyr::filter(quartil_pop == q)
    m <- fixest::feols(log_saude_pc ~ dose_num:pos2015 | id_municipio + ano,
                       data = sub, cluster = ~id_municipio)
    ct <- fixest::coeftable(m)
    b <- ct["dose_num:pos2015", "Estimate"]; se <- ct["dose_num:pos2015", "Std. Error"]
    tibble::tibble(quartil = q, estimate = b,
                   lo = b - 1.96 * se, hi = b + 1.96 * se,
                   n_mun = dplyr::n_distinct(sub$id_municipio),
                   pop_mediana = stats::median(sub$POP, na.rm = TRUE))
  }) |>
    dplyr::mutate(
      quartil_rot = factor(paste0("Q", quartil, "\n", fmt_num(pop_mediana / 1000, 0), " mil hab."),
                           levels = paste0("Q", 1:4, "\n",
                                           fmt_num(sort(pop_mediana) / 1000, 0), " mil hab.")),
      est_pct = (exp(estimate) - 1) * 100,
      lo_pct = (exp(lo) - 1) * 100,
      hi_pct = (exp(hi) - 1) * 100)

  p <- ggplot2::ggplot(coefs, ggplot2::aes(x = quartil_rot, y = est_pct)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::scale_y_continuous(labels = fmt_num) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo_pct, ymax = hi_pct), width = 0.15,
                           colour = cor_contexto, linewidth = 0.5) +
    ggplot2::geom_point(shape = 21, size = 2.8, fill = cor_destaque,
                        colour = "grey20", stroke = 0.4) +
    labs_fig(
      title = "Efeito do choque sobre o gasto em saúde por habitante, por porte municipal",
      subtitle = paste0("Quartis de população (PNUD 2010); efeito por unidade de dose, ",
                        "em % do gasto pré-choque. IC 95%."),
      x = "Quartil de população (mediana do quartil)",
      y = "Efeito estimado (%)",
      caption = "Q1 = municípios menores; Q4 = maiores. Cada quartil é estimado separadamente.") +
    tema_fig(base_size = 10)
  if (salvar) salva_fig(p, "apx-heterogeneidade-porte", width = 6.1, height = 4.2)
  p
}

# ---------------------------------------------------------------------------
faz_forest_did <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch4()
  message("[03_forest_did] gerando forest plot e robustez...")
  p1 <- faz_fig_did_coef(dados, salvar)
  p3 <- faz_fig_porte(dados, salvar)
  invisible(list(did_coef = p1, porte = p3))
}

if (sys.nframe() == 0L) {
  source(file.path("R", "figuras", "01_dados_ch4.R"))
  d <- prepara_ch4()
  r <- faz_forest_did(d)
  cat("\n=== tabela de estimativas (unidade bruta e normalizada) ===\n")
  tab <- .did_em_pct(d$coefs_did, d$medias_pre) |>
    dplyr::select(desfecho, estimate, conf.low, conf.high, p.value, n,
                  unidade_bruta, est, lo, hi, cruza_zero)
  print(as.data.frame(tab), digits = 3)
}
