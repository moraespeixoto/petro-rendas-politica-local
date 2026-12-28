# R/figuras/02_fig_event_studies.R
# Event studies do cap. 4, de iplot()/base R para ggplot2 com IC 95% visível.
#
# Substitui:
#   fig-es-saude  (iplot de es_saude_pc, log do gasto em saúde)
#   fig-es-painel (par(mfrow=3,2) com 6 iplot())
#
# Decisões de codificação (skill visualizacao-cientifica):
#   * x no ANO civil, não em "anos ao choque": o leitor não precisa converter
#     k em ano de calendário, e a referência (2012) fica nomeada.
#   * unidade = EFEITO POR UNIDADE DA ESCALA DE DOSE, que é a leitura do texto
#     do capítulo (-1,8% em log; -2,3% a -2,7% em 2016-2020). No desfecho em
#     log, converte-se para % por (exp(beta) - 1) x 100; nos demais, o
#     coeficiente já está na unidade do desfecho (p.p., por 100 mil, por mil).
#     Para o contraste Insignificante -> Ext. Alta, multiplicar por 5.
#   * incerteza sempre: IC 95% clusterizado por município (o mesmo do modelo).
#   * teste conjunto de pré-tendência (Wald) declarado: o apêndice A.1 promete
#     um "teste formal" e a tabela antiga só listava coeficientes.
#   * P&B/daltonismo: pré x pós por cor E forma (círculo x triângulo).
#
# Uso: source("R/figuras/00_util.R"); source("R/figuras/01_dados_ch4.R");
#      source("R/figuras/02_fig_event_studies.R"); faz_event_studies()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

# Metadados dos desfechos: unidade, escala (log/nivel) e família.
meta_desfechos <- tibble::tribble(
  ~modelo,        ~rotulo,                              ~unidade,                     ~escala,
  "es_saude",     "Gasto em saúde",        "% (log)",      "log",
  "es_esf",       "Cobertura ESF",        "p.p.",         "nivel",
  "es_vac",       "Cobertura vacinal",    "p.p.",         "nivel",
  "es_med",       "Médicos",              "por mil hab.", "nivel",
  "es_hosp",      "Internações por CSAP", "por 100 mil",  "nivel",
  "es_mort_csap", "Óbitos por CSAP",      "por 100 mil",  "nivel",
  "es_tmi",       "Mortalidade infantil", "por mil nasc.", "nivel"
)

# Cor/forma por período: nomes curtos (a legenda não pode estourar o painel).
.periodo_curto <- c("pré-choque (até 2014)" = "pré-choque",
                    "pós-choque (2015+)"    = "pós-choque")

# Converte o coeficiente (por unidade de dose) para a unidade de leitura.
.es_em_unidade <- function(d, escala) {
  if (escala == "log") {
    d |> dplyr::mutate(
      est = (exp(estimate) - 1) * 100,
      lo  = (exp(conf.low) - 1) * 100,
      hi  = (exp(conf.high) - 1) * 100)
  } else {
    d |> dplyr::mutate(est = estimate, lo = conf.low, hi = conf.high)
  }
}

# p-valor do teste conjunto de que todos os coeficientes PRÉ-choque são zero.
# fixest::wald() devolve uma lista com $stat e $p (não usar fixest::pvalue()).
.pre_tendencia <- function(modelo, ref) {
  ct <- fixest::coeftable(modelo)
  termos <- rownames(ct)
  m <- regmatches(termos, regexec("^event_time::(-?[0-9]+):", termos))
  tem <- vapply(m, length, integer(1)) == 2
  if (!any(tem)) return(list(p = NA_real_, stat = NA_real_, df = NA_integer_))
  k <- as.numeric(vapply(m[tem], `[`, character(1), 2))
  # k = 0 é 2013, ainda pré-choque de 2014; k < 0 exclui o ano de referência
  pre <- unique(termos[tem][(k <= 0) & (k != ref)])
  if (!length(pre)) return(list(p = NA_real_, stat = NA_real_, df = NA_integer_))
  w <- tryCatch({
    invisible(capture.output(w <- fixest::wald(modelo, keep = pre)))
    w
  }, error = function(e) NULL)
  if (is.null(w)) return(list(p = NA_real_, stat = NA_real_, df = NA_integer_))
  list(p = as.numeric(w$p), stat = as.numeric(w$stat), df = as.integer(w$df1))
}

# Data frame pronto para plotar um event study: ano civil, unidade, período.
.event_study_df <- function(dados, nm) {
  meta <- meta_desfechos[meta_desfechos$modelo == nm, ]
  ref  <- dados$refs_es[[nm]]
  d <- .es_em_unidade(dados$coefs_es[[nm]], meta$escala) |>
    dplyr::mutate(
      ano = 2013 + k,
      referencia = k == ref,
      periodo = factor(unname(.periodo_curto[ifelse(ano <= 2014,
                                                    "pré-choque (até 2014)",
                                                    "pós-choque (2015+)")]),
                       levels = c("pré-choque", "pós-choque")))
  attr(d, "meta") <- meta
  attr(d, "ref")  <- ref
  attr(d, "pre")  <- .pre_tendencia(dados$es_modelos[[nm]], ref)
  attr(d, "janela") <- dados$janelas[dados$janelas$modelo == nm, ]
  d
}

.p_texto_pre <- function(pre) {
  if (is.na(pre$p)) return("pré-tendência conjunta: não calculável (sem período pré)")
  paste0("pré-tendência conjunta (Wald, ", pre$df, " gl): p = ",
         fmt_num(pre$p, 2))
}

# Rótulo curto de PAINEL (figura composta): desfecho + p da pré-tendência.
# Não é título de figura: o título é o fig-cap do capítulo.
.rotulo_painel_es <- function(meta, pre) {
  if (is.na(pre$p)) return(paste0(meta$rotulo, " · pré-tendência: n/c"))
  paste0(meta$rotulo, " · pré-tendência p = ", fmt_num(pre$p, 2), " (", pre$df, " gl)")
}

# Painel único de event study (reutilizado no painel 6x e na versão isolada).
# mostrar_titulo = TRUE só põe o rótulo curto do painel; nenhum subtítulo.
.painel_es <- function(d, mostrar_titulo = TRUE, texto_choque = TRUE, base_size = NULL) {
  meta  <- attr(d, "meta")
  pre   <- attr(d, "pre")
  ylim  <- range(c(d$lo, d$hi, 0), na.rm = TRUE)
  pad   <- diff(ylim) * 0.07
  # cores posicionais: os levels do fator são "pré-choque", "pós-choque"
  cores_periodo <- c(unname(palette_pre_post[1]), unname(palette_pre_post[2]))

  p <- ggplot2::ggplot(d, ggplot2::aes(x = ano, y = est)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = 2014.5, linetype = "dashed",
                        colour = "grey60", linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi, colour = periodo),
                           width = 0.18, linewidth = 0.45) +
    ggplot2::geom_point(ggplot2::aes(fill = periodo, shape = periodo),
                        size = 2.0, colour = "white", stroke = 0.4) +
    ggplot2::scale_colour_manual(values = cores_periodo, guide = "none") +
    ggplot2::scale_fill_manual(values = cores_periodo, name = NULL) +
    ggplot2::scale_shape_manual(values = c(21, 24), name = NULL) +
    scale_x_ano(quebras = scales::breaks_pretty(5)) +
    ggplot2::coord_cartesian(ylim = c(ylim[1] - pad, ylim[2] + pad)) +
    labs_fig(
      title = if (mostrar_titulo) .rotulo_painel_es(meta, pre) else NULL,
      x = "Ano",
      y = paste0("Efeito por dose\n(", meta$unidade, ")")) +
    tema_fig(base_size = if (!is.null(base_size)) base_size else if (mostrar_titulo) 9.5 else 8.6) +
    ggplot2::theme(legend.position = "top",
                   legend.margin = ggplot2::margin(0, 0, -4, 0))
  p
}

# ---------------------------------------------------------------------------
# fig-es-saude: o event study principal, isolado
# ---------------------------------------------------------------------------
faz_fig_es_saude <- function(dados, salvar = TRUE) {
  d <- .event_study_df(dados, "es_saude")
  pre <- attr(d, "pre")
  jan <- attr(d, "janela")
  ultimo <- d[d$ano == max(d$ano), ]
  fora <- d |> dplyr::filter(ano >= 2014, lo > 0 | hi < 0)
  txt_achado <- if (nrow(fora)) {
    paste0("IC 95% fora do zero a partir de ", min(fora$ano), "; em ", ultimo$ano,
           ": ", fmt_num(ultimo$est, 1), "% (", fmt_num(ultimo$lo, 1), " a ",
           fmt_num(ultimo$hi, 1), ").")
  } else {
    paste0("Nenhum ano pós-2014 com IC 95% fora do zero; em ", ultimo$ano,
           ": ", fmt_num(ultimo$est, 1), "% (", fmt_num(ultimo$lo, 1), " a ",
           fmt_num(ultimo$hi, 1), ").")
  }
  # Figura isolada: sem título nem subtítulo na imagem (o título é o fig-cap);
  # o que ensina a ler vai para a nota. O achado (txt_achado) não vai para a figura.
  p <- .painel_es(d, mostrar_titulo = FALSE, texto_choque = TRUE, base_size = 9.5) +
    labs_fig(
      caption = paste0("Nota: modelo dose × ano, efeitos fixos de município e de ano; IC 95%, erro-padrão ",
                       "clusterizado por município; referência 2012; ", .p_texto_pre(pre), ".\n",
                       "Amostra: ", jan$n_municipios, " municípios, ", jan$ano_min, "–",
                       jan$ano_max, " (", fmt_num(jan$n, 0), " obs. município-ano). ",
                       "Efeito em % do gasto por unidade de dose; ×5 para Insignificante → Ext. Alta.\n",
                       "Gasto deflacionado a jan/2023 (IPCA). Traço tracejado: choque de 2014."))
  if (salvar) salva_fig(p, "fig-es-saude", width = 6.1, height = 4.6)
  p
}

# ---------------------------------------------------------------------------
# fig-es-painel: seis desfechos, sem misturar unidades no mesmo eixo
# ---------------------------------------------------------------------------
faz_fig_es_painel <- function(dados, salvar = TRUE) {
  ordem <- c("es_esf", "es_vac", "es_med", "es_hosp", "es_mort_csap", "es_tmi")
  paineis <- lapply(ordem, function(nm) {
    .painel_es(.event_study_df(dados, nm), mostrar_titulo = TRUE)
  })
  p <- patchwork::wrap_plots(paineis, ncol = 2) +
    patchwork::plot_annotation(
      caption = paste0("Nota: efeito por unidade da escala de dose (×5 para Insignificante → Ext. Alta);\ncada painel ",
                       "tem sua unidade no eixo y, sem comparação entre painéis. IC 95%, erro-padrão\nclusterizado ",
                       "por município; referência 2012; traço tracejado: choque de 2014.\n",
                       "p = teste de Wald conjunto da pré-tendência (gl = coeficientes pré-choque); ",
                       "n/c = não calculável."),
      theme = tema_fig())
  if (salvar) salva_fig(p, "fig-es-painel", width = 7.4, height = 9.0)
  p
}

# ---------------------------------------------------------------------------
faz_event_studies <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch4()
  message("[02_event_studies] gerando event studies...")
  p1 <- faz_fig_es_saude(dados, salvar)
  p2 <- faz_fig_es_painel(dados, salvar)
  invisible(list(es_saude = p1, es_painel = p2))
}

if (sys.nframe() == 0L) {
  source(file.path("R", "figuras", "01_dados_ch4.R"))
  d <- prepara_ch4()
  faz_event_studies(d)
  cat("\npré-tendência (Wald) por desfecho:\n")
  for (nm in names(d$es_modelos)) {
    pr <- .pre_tendencia(d$es_modelos[[nm]], d$refs_es[[nm]])
    cat(sprintf("  %-14s p = %s\n", nm,
                ifelse(is.na(pr$p), "não calculável", fmt_num(pr$p, 4))))
  }
}
