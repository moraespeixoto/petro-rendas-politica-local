# R/figuras/05_fig_love.R
# Love plots do matching do cap. 4, de cobalt::love.plot() para ggplot2.
#
# Substitui:
#   fig-love-ratio  (4 love.plot() do cobalt, cores vermelho/verde)
#   fig-smd-ratio   (barra + "errorbar" que ia da média ao MÁXIMO: não é IC e
#                    sugere incerteza que não existe)
#   fig-love-plot   (love.plot() do modelo final k = 3)
#
# Decisões:
#   * SMD é absoluto (diferença padronizada), sem unidade; eixo honesto começa
#     em 0 e o limiar de 0,10 é a referência declarada.
#   * antes x depois por cor (2 níveis da mesma matiz) E forma; sobrevive a P&B.
#   * covariáveis ordenadas pelo desequilíbrio PRÉ-matching (maior primeiro).
#   * no experimento de ratios, a variação do SMD com k é mostrada como
#     média e máximo observados, nunca como intervalo de confiança.
#
# Uso: source(00_util); source(01_dados_ch4); source(this); faz_love_plots()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

vars_cov <- c("IDHM", "GINI", "log_rdpc", "log_pop", "PPOB", "ESPVIDA", "MORT5")

.rotulos_cov <- c(
  IDHM    = "IDHM",
  GINI    = "Gini",
  log_rdpc = "Log da renda per capita",
  log_pop  = "Log da população",
  PPOB     = "Taxa de pobreza",
  ESPVIDA  = "Expectativa de vida",
  MORT5    = "Mortalidade até 5 anos"
)

# SMD antes/depois por covariável, a partir do summary() do MatchIt
# (mesma fonte do love.plot, sem reimplementar o cálculo).
.smd_tidy <- function(m) {
  s <- summary(m)
  a <- s$sum.all
  b <- s$sum.matched
  linhas <- intersect(vars_cov, rownames(b))
  dplyr::bind_rows(
    tibble::tibble(cov = linhas, periodo = "Antes",
                   smd = abs(a[linhas, "Std. Mean Diff."])),
    tibble::tibble(cov = linhas, periodo = "Depois",
                   smd = abs(b[linhas, "Std. Mean Diff."]))
  )
}

plot_love <- function(m, titulo = NULL, subtitulo = NULL, compacto = FALSE) {
  d <- .smd_tidy(m)
  ordem <- d |> dplyr::filter(periodo == "Antes") |>
    dplyr::arrange(smd) |> dplyr::pull(cov)
  d <- d |>
    dplyr::mutate(
      cov = factor(cov, levels = ordem, labels = unname(.rotulos_cov[ordem])),
      periodo = factor(periodo, levels = c("Antes", "Depois")))
  d_largo <- d |>
    tidyr::pivot_wider(names_from = periodo, values_from = smd) |>
    dplyr::mutate(cov = factor(as.character(cov), levels = levels(d$cov)))
  max_x <- max(d$smd, 0.1, na.rm = TRUE) * 1.22

  p <- ggplot2::ggplot(d, ggplot2::aes(y = cov)) +
    ggplot2::geom_vline(xintercept = 0, colour = cor_referencia, linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = 0.1, linetype = "dashed",
                        colour = cor_contexto, linewidth = 0.4) +
    ggplot2::geom_segment(data = d_largo,
                          ggplot2::aes(x = Antes, xend = Depois, y = cov, yend = cov),
                          colour = "grey70", linewidth = 0.4) +
    ggplot2::geom_point(ggplot2::aes(x = smd, colour = periodo, shape = periodo),
                        size = if (compacto) 2.0 else 2.6, stroke = 0.4) +
    ggplot2::scale_colour_manual(values = c(
      "Antes"  = unname(palette_pre_post[1]),
      "Depois" = unname(palette_pre_post[2])), name = NULL) +
    ggplot2::scale_shape_manual(values = c("Antes" = 16, "Depois" = 17), name = NULL) +
    ggplot2::scale_x_continuous(labels = fmt_num) +
    ggplot2::coord_cartesian(xlim = c(0, max_x)) +
    labs_fig(
      title = titulo,   # só rótulo curto de painel (figura composta); nunca subtítulo
      x = if (compacto) "SMD, em valor absoluto" else "Diferença padronizada de médias (SMD, valor absoluto)",
      y = NULL,
      caption = if (compacto) NULL else paste0(
        if (!is.null(subtitulo)) paste0("Nota: ", subtitulo, "\n") else "",
        "Linha tracejada: limiar convencional de 0,10. SMD = diferença de médias ÷ desvio-padrão agrupado:\n0,10 é o limite usual de desequilíbrio aceitável; abaixo dele o par tratado-controle é comparável.")) +
    tema_fig(base_size = if (compacto) 8.5 else 10) +
    ggplot2::ylab(NULL) +
    ggplot2::theme(legend.position = "top",
                   panel.grid.major.y = ggplot2::element_blank())
  p
}

# ---------------------------------------------------------------------------
# fig-love-ratio: um painel por k
# ---------------------------------------------------------------------------
faz_fig_love_ratio <- function(dados, salvar = TRUE) {
  ks <- names(dados$match_lista)
  paineis <- lapply(ks, function(nm) {
    m <- dados$match_lista[[nm]]
    s <- summary(m)
    smd_med <- mean(abs(s$sum.matched[vars_cov, "Std. Mean Diff."]), na.rm = TRUE)
    # rótulo curto de painel; o SMD médio entra nele (antes era subtítulo)
    plot_love(m, titulo = paste0("k = ", sub("k", "", nm), " por tratado · SMD médio ",
                                 fmt_num(smd_med, 3)),
              compacto = TRUE)
  })
  p <- patchwork::wrap_plots(paineis, ncol = 2) +
    patchwork::plot_annotation(
      caption = paste0("Nota: cada ponto é a SMD de uma covariável antes (círculo, azul claro)\ne depois ",
                       "(triângulo, azul escuro) do matching; k = pares de controle por tratado;\n",
                       "SMD médio pós-matching no rótulo do painel. Escalas idênticas nos quatro painéis.\n",
                       "Linha tracejada: limiar convencional de 0,10."),
      theme = tema_fig())
  if (salvar) salva_fig(p, "fig-love-ratio", width = 7.4, height = 8.6)
  p
}

# ---------------------------------------------------------------------------
# fig-smd-ratio: média e máximo observados por k (o que a "errorbar" fingia ser)
# ---------------------------------------------------------------------------
faz_fig_smd_ratio <- function(dados, salvar = TRUE) {
  d <- dados$smd_por_ratio |>
    dplyr::mutate(k = factor(k))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = k)) +
    ggplot2::geom_hline(yintercept = 0.1, linetype = "dashed",
                        colour = cor_contexto, linewidth = 0.4) +
    ggplot2::geom_segment(ggplot2::aes(xend = k, y = smd_medio, yend = smd_max),
                          colour = "grey65", linewidth = 0.6) +
    ggplot2::geom_point(ggplot2::aes(y = smd_medio, shape = "Média"), size = 2.8,
                        colour = palette_pre_post[[2]]) +
    ggplot2::geom_point(ggplot2::aes(y = smd_max, shape = "Máximo"), size = 2.8,
                        colour = palette_pre_post[[1]]) +
    ggplot2::scale_shape_manual(values = c("Média" = 16, "Máximo" = 17), name = NULL) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 3), limits = c(0, NA)) +
    ggplot2::scale_x_discrete(labels = function(x) paste0("k = ", x)) +
    labs_fig(
      x = "Número de pares de controle por tratado", y = "SMD absoluto (pós-matching)",
      caption = paste0("Nota: cada traço liga a SMD média à SMD máxima entre as sete covariáveis; ",
                       "não é intervalo de confiança.\nLinha tracejada: limiar de 0,10. ",
                       "Quanto menor, melhor o balanço.")) +
    tema_fig(base_size = 10)
  if (salvar) salva_fig(p, "fig-smd-ratio", width = 6.1, height = 4.0)
  p
}

# ---------------------------------------------------------------------------
# fig-love-plot: modelo final (k = 3, pool completo)
# ---------------------------------------------------------------------------
faz_fig_love_plot <- function(dados, salvar = TRUE) {
  m <- dados$match_out
  s <- summary(m)
  smd_med <- mean(abs(s$sum.matched[vars_cov, "Std. Mean Diff."]), na.rm = TRUE)
  smd_max <- max(abs(s$sum.matched[vars_cov, "Std. Mean Diff."]), na.rm = TRUE)
  p <- plot_love(
    m, titulo = NULL,
    subtitulo = paste0("k = 3 pares por tratado, pool completo. SMD médio pós-matching ",
                       fmt_num(smd_med, 3), "; máximo ", fmt_num(smd_max, 3), "."))
  if (salvar) salva_fig(p, "fig-love-plot", width = 6.1, height = 4.4)
  p
}

faz_love_plots <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch4()
  message("[05_love] love plots...")
  p1 <- faz_fig_love_ratio(dados, salvar)
  p2 <- faz_fig_smd_ratio(dados, salvar)
  p3 <- faz_fig_love_plot(dados, salvar)
  invisible(list(love_ratio = p1, smd_ratio = p2, love_plot = p3))
}

if (sys.nframe() == 0L) {
  source(file.path("R", "figuras", "01_dados_ch4.R"))
  d <- prepara_ch4()
  faz_love_plots(d)
  cat("\nSMD por k (pós-matching):\n"); print(as.data.frame(d$smd_por_ratio), digits = 3)
}
