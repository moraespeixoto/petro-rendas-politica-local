# R/figuras/06_fig_sintese_cs.R
# Síntese dose-resposta e figuras de Callaway-Sant'Anna (cap. 4).
#
# Substitui:
#   fig-sintese-doses  (barras sem incerteza, facet free_y, três unidades
#                       incompatíveis no mesmo desenho)
#   fig-cs-esf         (ggdid do pacote did, sem controle de tema)
#   fig-cs-painel      (dois ggdid empilhados)
#
# Decisões:
#   * síntese: o efeito por categoria é β × dose_num, uma RETA por construção do
#     modelo. Plota-se ponto + IC 95% em cada categoria, com as três séries na
#     MESMA unidade (% do valor pré-choque), para que a comparação de inclinação
#     seja legítima. A reta é do modelo, não um ajuste novo.
#   * Callaway-Sant'Anna reestimado com o tratamento binário da regra do livro que o
#     capítulo declara; ATT por ano relativo, com a banda do pacote did
#     (crítica uniforme) ou IC 95% normal, declarado.
#   * nos desfechos em log, ATT convertido para %.
#
# Uso: source(00_util); source(01_dados_ch4); source(this);
#      faz_sintese_cs()   (a parte CS é cacheada em saidas/cache/ch4_cs.rds)

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists(".limites_petro")) source(file.path(raiz_projeto(), "R", "00_tratamento.R"))

# ---------------------------------------------------------------------------
# 1. Síntese dose-resposta
# ---------------------------------------------------------------------------
# β e IC por unidade de dose vêm do DiD (cache 01). O efeito na categoria c é
# c × β. Em log: (exp(c β) − 1) × 100; em nível: c β ÷ média pré-choque × 100.
faz_fig_sintese <- function(dados, salvar = TRUE) {
  doses <- tibble::tibble(
    categoria = c("Insignificante", "Independente", "Baixa", "Moderada", "Alta", "Ext. Alta"),
    dose_num = 0:5)
  alvos <- c(did_saude = "Gasto em saúde", did_esf = "Cobertura ESF",
             did_vac = "Cobertura vacinal")
  escala <- c(did_saude = "log", did_esf = "nivel", did_vac = "nivel")
  col_pre <- c(did_saude = NA, did_esf = "eg_cob_esf", did_vac = "cob_vac_inf")

  d <- purrr::imap_dfr(alvos, function(rotulo, chave) {
    b  <- dados$coefs_did[dados$coefs_did$desfecho == chave & dados$coefs_did$efeitos == "ano", ]
    if (!nrow(b)) stop("desfecho ausente no cache: ", chave, call. = FALSE)
    m <- if (!is.na(col_pre[[chave]])) dados$medias_pre[[col_pre[[chave]]]][1] else NA_real_
    if (escala[[chave]] == "log") {
      doses |> dplyr::mutate(
        desfecho = rotulo,
        est = (exp(dose_num * b$estimate) - 1) * 100,
        lo  = (exp(dose_num * b$conf.low) - 1) * 100,
        hi  = (exp(dose_num * b$conf.high) - 1) * 100)
    } else {
      doses |> dplyr::mutate(
        desfecho = rotulo,
        est = dose_num * b$estimate / m * 100,
        lo  = dose_num * b$conf.low / m * 100,
        hi  = dose_num * b$conf.high / m * 100)
    }
  }) |>
    dplyr::mutate(
      categoria = factor(categoria, levels = doses$categoria),
      desfecho  = factor(desfecho, levels = unname(alvos)))

  cores3 <- c("Gasto em saúde"     = .cor_nomeada(pal_categorica, c("Azul", "azul"), 2),
              "Cobertura ESF"      = .cor_nomeada(pal_categorica, c("Vermelho", "vermelho"), 3),
              "Cobertura vacinal"  = .cor_nomeada(pal_categorica, c("Verde", "verde"), 4))
  formas3 <- c("Gasto em saúde" = 16, "Cobertura ESF" = 17, "Cobertura vacinal" = 15)

  p <- ggplot2::ggplot(d, ggplot2::aes(x = dose_num, y = est, colour = desfecho,
                                       shape = desfecho, linetype = desfecho)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::geom_line(linewidth = 0.55) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0.12, linewidth = 0.4) +
    ggplot2::geom_point(size = 2.2, fill = "white", stroke = 0.4) +
    ggplot2::scale_colour_manual(values = cores3, name = NULL) +
    ggplot2::scale_shape_manual(values = formas3, name = NULL) +
    ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotdash"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = 0:5,
                                labels = c("Insig.", "Indep.", "Baixa", "Moderada",
                                           "Alta", "Ext. Alta")) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(fmt_num(x, 1), "%")) +
    labs_fig(
      title = "Gradiente dose-resposta para três desfechos de saúde",
      subtitle = paste0("Efeito estimado por categoria, relativo a Insignificante (0), em % do ",
                        "valor pré-choque. IC 95%.\nCada reta é do modelo DiD (β × dose_num), ",
                        "não um ajuste aos pontos."),
      x = "Categoria de dose de petrodependência",
      y = "Efeito estimado (% do valor pré-choque)",
      caption = paste0("Em log, (exp(cβ) − 1) × 100; nos demais, cβ ÷ média pré-choque × 100. ",
                       "Insignificante = 0 por construção.\n",
                       "A unidade é % por passo da escala: não há fator de conversão pendente.")) +
    tema_fig(base_size = 10) +
    ggplot2::theme(legend.position = "top")
  if (salvar) salva_fig(p, "fig-sintese-doses", width = 6.1, height = 4.4)
  p
}

# ---------------------------------------------------------------------------
# 2. Callaway-Sant'Anna (reestimado; cache próprio)
# ---------------------------------------------------------------------------
.arquivo_cache_cs <- .dir_cache("ch4_cs.rds")

prepara_cs <- function(dados = NULL, forcar = FALSE) {
  if (file.exists(.arquivo_cache_cs) && !forcar) {
    out <- readRDS(.arquivo_cache_cs)
    if (identical(out$insumos, .insumos_tratamento("R/figuras/06_fig_sintese_cs.R", "R/figuras/01_dados_ch4.R"))) {
      message("[06_sintese_cs] cache CS com os mesmos insumos, reutilizando.")
      return(out)
    }
    message("[06_sintese_cs] insumos mudaram: reestimando.")
  }
  .falta("did")
  if (is.null(dados)) dados <- prepara_ch4()
  message("[06_sintese_cs] estimando Callaway-Sant'Anna (pode levar minutos)...")

  painel <- dados$painel
  # tratamento escalonado: primeiro ano com dependência anual acima do limite
  # do grau Alta (regra do livro, .limites_petro[4]) na série S3
  first <- primeiro_ano_acima(carregar_serie_s3(raiz_projeto()), corte = .limites_petro[4]) |>
    dplyr::mutate(id_municipio = as.character(id_municipio))
  pc <- painel |>
    dplyr::left_join(first, by = "id_municipio") |>
    dplyr::mutate(g = tidyr::replace_na(g, 0L))

  estima <- function(var, ano_min, ano_max, g_min, g_max, rotulo) {
    d <- pc |>
      dplyr::filter(ano >= ano_min, ano <= ano_max, !is.na(.data[[var]]),
                    g == 0 | (g >= g_min & g <= g_max)) |>
      dplyr::mutate(id_num = as.integer(as.factor(id_municipio)))
    set.seed(42)
    cs <- did::att_gt(yname = var, tname = "ano", idname = "id_num", gname = "g",
                      data = d, control_group = "nevertreated",
                      est_method = "reg", clustervars = "id_num")
    dyn <- did::aggte(cs, type = "dynamic")
    list(rotulo = rotulo, var = var, n = nrow(d), n_unid = dplyr::n_distinct(d$id_num),
         egt = dyn$egt, att = dyn$att.egt, se = dyn$se.egt,
         crit = if (!is.null(dyn$crit.val.egt)) dyn$crit.val.egt else 1.96,
         crit_tipo = if (!is.null(dyn$crit.val.egt)) "banda simultânea (did)" else "IC 95% normal",
         g_grupos = sort(unique(d$g)))
  }

  out <- list(
    esf    = estima("eg_cob_esf", 2010, 2020, 2011, 2019, "Cobertura ESF"),
    saude  = estima("log_saude_pc", 2010, 2020, 2011, 2019, "Gasto em saúde (log)"),
    vac    = estima("cob_vac_inf", 2013, 2020, 2014, 2019, "Cobertura vacinal")
  )
  out$insumos <- .insumos_tratamento("R/figuras/06_fig_sintese_cs.R", "R/figuras/01_dados_ch4.R")
  saveRDS(out, .arquivo_cache_cs)
  out
}

# Plota um objeto CS: ATT por ano relativo, com IC, linha do zero e do evento.
.painel_cs <- function(cs, escala = c("nivel", "log"), ylab, titulo = NULL,
                       mostrar_titulo = TRUE) {
  escala <- match.arg(escala)
  d <- tibble::tibble(k = cs$egt, att = cs$att, se = cs$se) |>
    dplyr::mutate(
      lo = att - cs$crit * se,
      hi = att + cs$crit * se)
  if (escala == "log") {
    d <- d |> dplyr::mutate(att = (exp(att) - 1) * 100,
                            lo = (exp(lo) - 1) * 100,
                            hi = (exp(hi) - 1) * 100)
  }
  d <- d |>
    dplyr::mutate(periodo = factor(ifelse(k < 0, "pré-tratamento", "pós-tratamento"),
                                   levels = c("pré-tratamento", "pós-tratamento")))
  cores <- c(unname(palette_pre_post[1]), unname(palette_pre_post[2]))
  yr <- range(c(d$lo, d$hi, 0), na.rm = TRUE)
  pad <- diff(yr) * 0.08
  ggplot2::ggplot(d, ggplot2::aes(x = k, y = att)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = -0.5, linetype = "dashed",
                        colour = "grey60", linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi, colour = periodo),
                           width = 0.2, linewidth = 0.45) +
    ggplot2::geom_point(ggplot2::aes(fill = periodo, shape = periodo),
                        size = 2.0, colour = "white", stroke = 0.4) +
    ggplot2::scale_colour_manual(values = cores, guide = "none") +
    ggplot2::scale_fill_manual(values = cores, name = NULL) +
    ggplot2::scale_shape_manual(values = c(21, 24), name = NULL) +
    ggplot2::scale_x_continuous(breaks = d$k) +
    ggplot2::scale_y_continuous(labels = fmt_num) +
    ggplot2::coord_cartesian(ylim = c(yr[1] - pad, yr[2] + pad)) +
    labs_fig(
      title = if (mostrar_titulo) titulo else NULL,
      subtitle = paste0("ATT por ano relativo ao primeiro ano com royalties acima de ", .limites_petro[4], "% da receita. ",
                        cs$crit_tipo, "."),
      x = "Anos em relação ao início do tratamento",
      y = ylab) +
    tema_fig(base_size = if (mostrar_titulo) 9.5 else 8.8) +
    ggplot2::theme(legend.position = "top")
}

faz_fig_cs_esf <- function(cs, salvar = TRUE) {
  p <- .painel_cs(cs$esf, escala = "nivel",
                  ylab = "ATT (p.p. de cobertura ESF)",
                  titulo = "Callaway-Sant'Anna: efeito sobre a cobertura ESF") +
    labs_fig(caption = paste0("Amostra: ", fmt_num(cs$esf$n_unid, 0), " municípios, ",
                              fmt_num(cs$esf$n, 0), " observações município-ano. ",
                              "Grupos de tratamento (ano de entrada): ",
                              paste(cs$esf$g_grupos[cs$esf$g_grupos != 0], collapse = ", "),
                              ".\nControle: municípios que nunca cruzaram o limiar de ", .limites_petro[4], "%. ",
                              "Referência: k = −1."))
  if (salvar) salva_fig(p, "fig-cs-esf", width = 6.1, height = 4.2)
  p
}

faz_fig_cs_painel <- function(cs, salvar = TRUE) {
  p1 <- .painel_cs(cs$saude, escala = "log",
                   ylab = "ATT (% do gasto)",
                   titulo = "Gasto em saúde per capita")
  p2 <- .painel_cs(cs$vac, escala = "nivel",
                   ylab = "ATT (p.p. de cobertura vacinal)",
                   titulo = "Cobertura vacinal")
  p <- patchwork::wrap_plots(p1, p2, ncol = 1) +
    patchwork::plot_annotation(
      title = "Callaway-Sant'Anna: efeitos dinâmicos",
      subtitle = paste0("Estimador robusto a tratamento escalonado; controle = nunca tratados ",
                        "(limiar de ", .limites_petro[4], "% da receita em royalties)."),
      caption = paste0("Gasto em saúde convertido para % (log). Referência: k = −1. ",
                       "Traço tracejado: início do tratamento.\n",
                       "Estimador exploratório: usa tratamento binário distinto do DiD de dose ",
                       "contínua e não é diretamente comparável a ele."))
  if (salvar) salva_fig(p, "fig-cs-painel", width = 6.4, height = 7.6)
  p
}

faz_sintese_cs <- function(dados = NULL, salvar = TRUE, estimar_cs = TRUE) {
  if (is.null(dados)) dados <- prepara_ch4()
  message("[06_sintese_cs] síntese dose-resposta...")
  p_sint <- faz_fig_sintese(dados, salvar)
  out <- list(sintese = p_sint)
  if (estimar_cs) {
    cs <- tryCatch(prepara_cs(dados), error = function(e) {
      warning("Callaway-Sant'Anna não estimado: ", conditionMessage(e), call. = FALSE)
      NULL
    })
    if (!is.null(cs)) {
      out$cs_esf   <- faz_fig_cs_esf(cs, salvar)
      out$cs_painel <- faz_fig_cs_painel(cs, salvar)
    }
  }
  invisible(out)
}

if (sys.nframe() == 0L) {
  source(file.path("R", "figuras", "01_dados_ch4.R"))
  d <- prepara_ch4()
  r <- faz_sintese_cs(d)
  cat("\nsíntese gerada.\n")
  if (!is.null(r$cs_esf)) {
    cs <- prepara_cs(d)
    cat("CS ESF: anos relativos", paste(cs$esf$egt, collapse = ","), "\n")
    cat("CS saude ATT(log):", paste(round(cs$saude$att, 4), collapse = ", "), "\n")
  }
}
