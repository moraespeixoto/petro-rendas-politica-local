# R/figuras/04_fig_series_dose.R
# Séries descritivas por categoria de dose e figuras descritivas associadas.
#
# Substitui:
#   fig-dist-dose                 (barras com preenchimento redundante)
#   fig-royalties-municipios-traj (4 municípios em free_y — escalas diferentes
#                                  fingem comparação onde não há)
#   fig-municipios-saude-exemplo  (barras agrupadas pré/pós com 2 anos de média)
#   fig-saude-pc-traj, fig-esf-traj, fig-vac-traj, fig-csap-traj, fig-tmi-traj
#
# Decisões:
#   * dose é ORDENADA: usa-se a rampa sequencial da casa (pal_dose), com
#     redundância cor + tipo de linha + forma e RÓTULO DIRETO no fim da linha
#     (sem legenda: em P&B o leitor segue o texto).
#   * incerteza visível: faixa de IC 95% da média para os grupos de maior
#     exposição (Alta e Ext. Alta), que são os que sustentam o argumento e os de
#     menor N; os demais ficam como linha, para não empastar 6 faixas.
#   * N de municípios por grupo declarado no subtítulo, e a janela real de
#     anos lida dos dados (nunca a janela prometida na caption antiga).
#   * royalties por município: índice base 100 no ano de referência, com escala
#     y comum. Níveis absolutos diferem em ordens de magnitude; free_y escondia
#     isso e fazia Maricá parecer igual a Quissamã.
#
# Uso: source(00_util); source(01_dados_ch4); source(this); faz_series_dose()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

# ---------------------------------------------------------------------------
# Construtor comum: média por dose e ano, com IC 95% da média
# ---------------------------------------------------------------------------
.dados_serie <- function(painel, var, ano_min, ano_max) {
  painel |>
    dplyr::filter(!is.na(.data[[var]]), !is.na(categoria_dose),
                  ano >= ano_min, ano <= ano_max) |>
    dplyr::group_by(categoria_dose, ano) |>
    dplyr::summarise(
      media = mean(.data[[var]], na.rm = TRUE),
      se    = stats::sd(.data[[var]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[var]]))),
      n     = sum(!is.na(.data[[var]])),
      .groups = "drop") |>
    dplyr::mutate(
      categoria_dose = factor(categoria_dose,
                              levels = c("Insignificante", "Independente", "Baixa",
                                         "Moderada", "Alta", "Ext. Alta")),
      lo = media - 1.96 * se, hi = media + 1.96 * se)
}

# N de municípios por grupo (constante no tempo; para o subtítulo)
.n_por_dose <- function(painel) {
  painel |>
    dplyr::filter(!is.na(categoria_dose)) |>
    dplyr::distinct(id_municipio, categoria_dose) |>
    dplyr::count(categoria_dose, name = "n") |>
    dplyr::mutate(categoria_dose = factor(categoria_dose, levels = names(palette_dose))) |>
    dplyr::arrange(categoria_dose)
}

.rotulo_n <- function(painel) {
  n <- .n_por_dose(painel)
  paste0("N de municípios: ", paste0(n$categoria_dose, " ", n$n, collapse = " · "))
}

# Rótulos diretos no fim da linha (dispensa a legenda)
.fim_linha <- function(d) {
  d |>
    dplyr::filter(!is.na(media)) |>
    dplyr::group_by(categoria_dose) |>
    dplyr::slice_max(ano, n = 1) |>
    dplyr::ungroup()
}

# Um painel de série por dose. `ylab` é a unidade declarada; `yfmt` a função de
# rótulo do eixo.
.painel_serie_dose <- function(d, xlab = "Ano", ylab, yfmt, bandas = c("Alta", "Ext. Alta"),
                               titulo = NULL, choque = 2013.5, meta_linha = NULL) {
  ends <- .fim_linha(d)
  db <- d |> dplyr::filter(categoria_dose %in% bandas)
  yr <- range(c(d$lo, d$hi, d$media), na.rm = TRUE)
  pad <- diff(yr) * 0.07

  p <- ggplot2::ggplot(d, ggplot2::aes(x = ano)) +
    ggplot2::geom_vline(xintercept = choque, linetype = "dashed",
                        colour = "grey55", linewidth = 0.35) +
    ggplot2::geom_ribbon(data = db,
                         ggplot2::aes(ymin = lo, ymax = hi, fill = categoria_dose),
                         alpha = 0.18, colour = NA, show.legend = FALSE) +
    ggplot2::geom_line(ggplot2::aes(y = media, colour = categoria_dose,
                                    linetype = categoria_dose),
                       linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(y = media, colour = categoria_dose,
                                     shape = categoria_dose),
                        size = 1.5, stroke = 0.3) +
    # 6 categorias ordenadas convergem no fim da série: rótulo direto empasta.
    # A casa entrega cor + tipo de linha + forma; legenda ordenada no rodapé.
    # uma legenda só: cor, tipo de linha e forma com o mesmo nome (viz_tema.R)
    escala_cor_dose() +
    escala_fill_dose(guide = "none") +
    scale_x_ano(quebras = scales::breaks_pretty(5)) +
    ggplot2::scale_y_continuous(labels = yfmt) +
    ggplot2::coord_cartesian(ylim = c(yr[1] - pad, yr[2] + pad)) +
    labs_fig(title = titulo, x = xlab, y = ylab) +
    tema_fig(base_size = 9) +
    .legenda_dose()
  p
}

# Legenda da dose no rodapé: título em cima e as seis categorias numa linha,
# com chave larga o bastante para mostrar o tipo de linha.
.legenda_dose <- function() {
  ggplot2::theme(legend.position = "bottom",
                 legend.title.position = "top",
                 legend.byrow = TRUE,
                 legend.key.width = grid::unit(1.8, "lines"))
}

# Figuras nomeadas: var, unidade, janela, formato do eixo (lista simples para
# aceitar funções de rótulo sem coerção de tibble)
.trajetorias <- list(
  list(arquivo = "fig-saude-pc-traj", var = "saude_pc", ano_min = 2010, ano_max = 2020,
       ylab = "Gasto em saúde per capita\n(R$ jan/2023)", yfmt = label_brl(0),
       titulo = "Gasto em saúde per capita, por dose de petrodependência"),
  list(arquivo = "fig-esf-traj", var = "eg_cob_esf", ano_min = 2007, ano_max = 2020,
       ylab = "Cobertura ESF (%)", yfmt = function(x) paste0(fmt_num(x, 0), "%"),
       titulo = "Cobertura da Estratégia Saúde da Família, por dose"),
  list(arquivo = "fig-vac-traj", var = "cob_vac_inf", ano_min = 2009, ano_max = 2020,
       ylab = "Cobertura vacinal média (%)", yfmt = function(x) paste0(fmt_num(x, 0), "%"),
       titulo = "Cobertura vacinal infantil, por dose"),
  list(arquivo = "fig-tmi-traj", var = "tmi_trienal", ano_min = 2012, ano_max = 2020,
       ylab = "TMI trienal\n(óbitos por mil nascidos vivos)", yfmt = fmt_num,
       titulo = "Mortalidade infantil (média trienal), por dose")
)

faz_series_dose <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch4()
  message("[04_series_dose] séries por dose...")
  painel <- dados$painel
  saida <- list()

  # ---- 1. distribuição dos municípios por dose ---------------------------
  nd <- .n_por_dose(painel) |>
    dplyr::mutate(pct = 100 * n / sum(n))
  p_dist <- ggplot2::ggplot(nd, ggplot2::aes(x = categoria_dose, y = n)) +
    ggplot2::geom_col(ggplot2::aes(fill = categoria_dose), width = 0.72) +
    ggplot2::geom_text(ggplot2::aes(label = paste0(fmt_num(n, 0), "\n(", fmt_num(pct, 1), "%)")),
                       vjust = -0.35, size = 2.9, colour = "grey20") +
    escala_fill_dose(guide = "none") +
    ggplot2::scale_y_continuous(labels = fmt_num, expand = expansion(mult = c(0, 0.18))) +
    labs_fig(
      x = "Categoria de dose", y = "Número de municípios",
      caption = paste0("Nota: dose = soma das receitas de royalties ÷ soma das receitas orçamentárias, ",
                       "2009–2013. Total: ", fmt_num(sum(nd$n), 0), " municípios.\n",
                       "Limiares (fechados à direita): ≤1% · 1–5% · 5–10% · 10–15% · 15–25% · >25%.")) +
    tema_fig(base_size = 10)
  if (salvar) salva_fig(p_dist, "fig-dist-dose", width = 6.1, height = 3.6)
  saida$dist_dose <- p_dist

  # ---- 2. trajetórias por dose (5 figuras) -------------------------------
  for (tr in .trajetorias) {
    d <- .dados_serie(painel, tr$var, tr$ano_min, tr$ano_max)
    anos <- range(d$ano)
    # sem título na imagem (o título é o fig-cap); tr$titulo fica só como
    # descrição da figura nesta lista
    p <- .painel_serie_dose(
      d, ylab = tr$ylab, yfmt = tr$yfmt, titulo = NULL) +
      labs_fig(
        caption = paste0("Nota: média dos municípios por categoria de dose; faixa: IC 95% da média ",
                         "em Alta e Ext. Alta; traço tracejado: choque de 2014.\n",
                         .rotulo_n(painel), "\n",
                         "Janela em que o dado existe: ", min(anos), "–", max(anos),
                         ". Médias descritivas, sem controles: não identificam efeito causal."))
    saida[[tr$arquivo]] <- p
    if (salvar) salva_fig(p, tr$arquivo, width = 6.1, height = 4.0)
  }

  # ---- 3. CSAP: internações e óbitos em dois painéis ---------------------
  d_h <- .dados_serie(painel, "tx_hosp_csap", 2009, 2020)
  d_m <- .dados_serie(painel, "tx_mort_csap", 2009, 2020)
  yint <- function(x) fmt_num(x, 0)
  p_h <- .painel_serie_dose(d_h, ylab = "Internações por CSAP\n(por 100 mil hab.)",
                            yfmt = yint, titulo = "Internações por CSAP")
  p_m <- .painel_serie_dose(d_m, ylab = "Óbitos por CSAP\n(por 100 mil hab.)",
                            yfmt = yint, titulo = "Óbitos por CSAP") +
    labs_fig(x = "Ano")
  p_csap <- patchwork::wrap_plots(p_h, p_m, ncol = 1, guides = "collect") +
    patchwork::plot_annotation(
      caption = paste0("Nota: média dos municípios por categoria de dose; faixa: IC 95% da média ",
                       "em Alta e Ext. Alta; traço tracejado: choque de 2014.\n",
                       .rotulo_n(painel), "\n",
                       "CSAP: condições sensíveis à atenção primária. Médias descritivas, sem controles.")) &
    tema_fig(base_size = 9)
  p_csap <- p_csap & .legenda_dose()
  saida$csap <- p_csap
  if (salvar) salva_fig(p_csap, "fig-csap-traj", width = 6.1, height = 7.4)

  # ---- 4. rendas do petróleo (royalties + PE, série S3) em quatro municípios, índice base 100
  municipios_ex <- c("Campos dos Goytacazes", "Rio das Ostras", "Quissamã", "Maricá")
  # usa o painel cru (inclui 2004-2020) para as 4 trajetórias
  d_mun <- painel |>
    dplyr::filter(municipio %in% municipios_ex, sigla_uf == "RJ",
                  !is.na(rendas_petroleo), !is.na(populacao), populacao > 0,
                  ano >= 2005, ano <= 2020) |>
    dplyr::distinct(id_municipio, municipio, ano, .keep_all = TRUE) |>
    dplyr::select(municipio, ano, rendas_petroleo, populacao, fator_ipca) |>
    # em R$ de jan/2023 (IPCA), como dizem o rótulo e a nota
    dplyr::mutate(roy_pc = rendas_petroleo * fator_ipca / populacao) |>
    dplyr::group_by(municipio) |>
    dplyr::mutate(idx = 100 * roy_pc / roy_pc[ano == 2013][1],
                  nivel_2013 = roy_pc[ano == 2013][1]) |>
    dplyr::ungroup() |>
    dplyr::mutate(municipio = factor(municipio, levels = municipios_ex),
                  rotulo = paste0(municipio, "\n(2013: ", fmt_brl_curto(nivel_2013), "/hab.)"))
  ends_mun <- d_mun |> dplyr::group_by(municipio) |>
    dplyr::slice_max(ano, n = 1) |> dplyr::ungroup()
  p_mun <- ggplot2::ggplot(d_mun, ggplot2::aes(x = ano)) +
    ggplot2::geom_hline(yintercept = 100, colour = "grey75", linewidth = 0.3) +
    ggplot2::geom_vline(xintercept = 2013.5, linetype = "dashed",
                        colour = "grey55", linewidth = 0.35) +
    ggplot2::geom_line(ggplot2::aes(y = idx, colour = municipio, linetype = municipio),
                       linewidth = 0.65) +
    ggplot2::geom_point(ggplot2::aes(y = idx, colour = municipio, shape = municipio),
                        size = 1.5, stroke = 0.3) +
    ggrepel::geom_text_repel(seed = 42,
      data = ends_mun, ggplot2::aes(y = idx, label = rotulo, colour = municipio),
      size = 2.2, direction = "y", hjust = 0, nudge_x = 0.5, lineheight = 0.9,
      segment.size = 0.2, segment.colour = "grey65", min.segment.length = 0,
      box.padding = 0.08, max.overlaps = 20, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(
      "Campos dos Goytacazes" = "#222222", "Rio das Ostras" = "#0072B2",
      "Quissamã" = "#D55E00", "Maricá" = "#009E73"), guide = "none") +
    ggplot2::scale_linetype_manual(values = c(
      "Campos dos Goytacazes" = "solid", "Rio das Ostras" = "dashed",
      "Quissamã" = "dotdash", "Maricá" = "longdash"), guide = "none") +
    ggplot2::scale_shape_manual(values = c(
      "Campos dos Goytacazes" = 15, "Rio das Ostras" = 17,
      "Quissamã" = 18, "Maricá" = 16), guide = "none") +
    scale_x_ano(quebras = seq(2005, 2020, 5)) +
    ggplot2::scale_y_continuous(labels = fmt_num) +
    labs_fig(
      x = "Ano", y = "Royalties per capita (índice, 2013 = 100)",
      caption = paste0("Nota: índice 2013 = 100, escala comum (a comparação é de forma, não de nível).\n",
                       "Níveis de 2013 nos rótulos, em R$ jan/2023 por habitante. Traço tracejado: choque de 2014.")) +
    ggplot2::coord_cartesian(xlim = c(2005, 2024.5)) +
    tema_fig(base_size = 10)
  saida$royalties_municipios <- p_mun
  if (salvar) salva_fig(p_mun, "fig-royalties-municipios-traj", width = 6.1, height = 4.4)

  # ---- 5. pré x pós em municípios selecionados (dumbbell, não barra) -----
  municipios_compara <- c("Campos dos Goytacazes", "Rio das Ostras", "Quissamã",
                          "Maricá", "Macaé", "Niterói", "Duque de Caxias")
  d_pp <- painel |>
    dplyr::filter(municipio %in% municipios_compara, sigla_uf == "RJ",
                  ano %in% c(2012, 2013, 2016, 2017), !is.na(saude_pc)) |>
    dplyr::mutate(periodo = dplyr::if_else(ano <= 2013, "pré-choque (2012–13)",
                                           "pós-choque (2016–17)")) |>
    dplyr::group_by(municipio, periodo) |>
    dplyr::summarise(media = mean(saude_pc, na.rm = TRUE), .groups = "drop") |>
    tidyr::pivot_wider(names_from = periodo, values_from = media) |>
    dplyr::mutate(ordem = `pré-choque (2012–13)`) |>
    dplyr::arrange(ordem) |>
    dplyr::mutate(municipio = factor(municipio, levels = municipio))
  p_pp <- d_pp |>
    ggplot2::ggplot(ggplot2::aes(y = municipio)) +
    ggplot2::geom_segment(ggplot2::aes(x = `pré-choque (2012–13)`, xend = `pós-choque (2016–17)`,
                                       yend = municipio), colour = "grey60", linewidth = 0.5) +
    ggplot2::geom_point(ggplot2::aes(x = `pré-choque (2012–13)`, colour = "pré-choque"),
                        shape = 16, size = 2.6) +
    ggplot2::geom_point(ggplot2::aes(x = `pós-choque (2016–17)`, colour = "pós-choque"),
                        shape = 17, size = 2.8) +
    ggplot2::geom_text(ggplot2::aes(x = `pós-choque (2016–17)`,
                                    label = paste0(" ", fmt_brl(`pós-choque (2016–17)`))),
                       hjust = 0, size = 2.4, colour = "grey25", nudge_x = 0) +
    ggplot2::scale_colour_manual(values = c("pré-choque" = palette_pre_post[[1]],
                                            "pós-choque" = palette_pre_post[[2]]),
                                 labels = c("pré-choque" = "Pré-choque (média 2012–13)",
                                            "pós-choque" = "Pós-choque (média 2016–17)"),
                                 name = NULL) +
    ggplot2::scale_x_continuous(labels = label_brl(0),
                                expand = expansion(mult = c(0.05, 0.16))) +
    labs_fig(
      x = "Gasto per capita em saúde (R$ jan/2023)", y = NULL,
      caption = paste0("Nota: municípios fluminenses selecionados; cada ponto é a média municipal de ",
                       "dois anos em cada período\n(cor e forma distinguem os períodos). ",
                       "Descrição, não estimativa causal: municípios escolhidos para ilustrar o mecanismo.")) +
    tema_fig(base_size = 9) +
    ggplot2::ylab(NULL) +   # labs_fig() descarta y = NULL
    ggplot2::theme(legend.position = "top",
                   panel.grid.major.y = ggplot2::element_blank())
  saida$pre_post_municipios <- p_pp
  if (salvar) salva_fig(p_pp, "fig-municipios-saude-exemplo", width = 6.1, height = 4.0)

  invisible(saida)
}

if (sys.nframe() == 0L) {
  source(file.path("R", "figuras", "01_dados_ch4.R"))
  d <- prepara_ch4()
  faz_series_dose(d)
  cat("\nN por dose:\n"); print(.n_por_dose(d$painel))
  cat("janela de anos no painel:", range(d$painel$ano), "\n")
}
