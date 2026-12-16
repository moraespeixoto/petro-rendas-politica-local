# R/figuras/08_fig_cap9.R
# Cap. 8 do livro (arquivo 09-impactos-politicos.qmd) — impactos políticos.
# Remodela as TRÊS figuras não-mapa (o mapa é da task-3).
#
# Substitui:
#   1. boxplot de comparecimento por ciclo/ nível/ petrodependência
#      (ciclo rotulado errado: "2020-2022" agrupava 2018 e 2020)
#   2. dispersão votos brancos × nulos por cargo e petrodependência
#      (sem rótulo de município, sem medida de associação)
#   3. sjPlot::plot_models de 10 OLS, com 10 cores e ylim manual (−6 a 11),
#      empilhando desfechos de unidades diferentes (NEP, %, p.p.)
#
# Decisões:
#   * comparecimento: x = ciclo eleitoral ROTULADO PELOS ANOS PRESENTES na base
#     (não pelo nome do ciclo), fill = nível (nacional x local), faceta por
#     grupo. Caixas mostram distribuição, não só média.
#   * brancos × nulos: pontos + médias estaduais por cargo, r de Pearson
#     declarado, rótulo direto dos municípios petrodependentes.
#   * OLS: efeito da dummy padronizado pelo desvio-padrão do desfecho, porque
#     NEP, % e p.p. não dividem a mesma escala; IC 95% em todos. A unidade bruta
#     de cada modelo sai na tabela do FIGURAS.md.
#   * petrodependência: definição ÚNICA do livro (R/00_tratamento.R, série S3,
#     2009-2013, graus Alta e Ext. Alta via grau_alto()).
#
# Dados: base gerada por R/dados/06_base_cap9.R (substitui ANALISE/base_ch9.csv,
# que não tinha gerador) e, só para a série longa de comparecimento,
# ABS_98_24_pop_mun.Rda.
#
# Uso: source(00_util); source(this); faz_cap9()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists(".limites_petro")) source(file.path(raiz_projeto(), "R", "00_tratamento.R"))

.caminho_abs <- function() {
  candidatos <- c(
    file.path(raiz_projeto(), "DADOS", "DADOS", "processed", "ABS_98_24_pop_mun.Rda"),
    "dados/impactos/ABS_98_24_pop_mun.Rda")
  candidatos[file.exists(candidatos)][1]
}

# Impressão digital dos insumos: o cache só vale se a série S3 e os scripts do
# tratamento e da base forem os mesmos de quando ele foi gravado.
.insumos_ch9 <- function() {
  r <- raiz_projeto()
  unname(tools::md5sum(c(file.path(r, "DADOS", "serie_s3", "serie_s3.csv"),
                         file.path(r, "R", "00_tratamento.R"),
                         file.path(r, "R", "dados", "06_base_cap9.R"),
                         file.path(r, "R", "figuras", "08_fig_cap9.R"))))
}

prepara_ch9 <- function(forcar = FALSE) {
  arq <- .dir_cache("ch9.rds")
  if (file.exists(arq) && !forcar) {
    out <- readRDS(arq)
    if (identical(out$insumos, .insumos_ch9())) {
      message("[08_cap9] cache com os mesmos insumos, reutilizando.")
      return(out)
    }
    message("[08_cap9] cache de insumos diferentes: refazendo.")
  }
  # Base gerada por script versionado (R/dados/06_base_cap9.R), com o
  # tratamento da regra única do livro; nomes vêm do ponte de municípios.
  if (!exists("gera_base_cap9", mode = "function"))
    source(file.path(raiz_projeto(), "R", "dados", "06_base_cap9.R"))
  base <- gera_base_cap9(raiz_projeto()) |>
    dplyr::filter(!is.na(petro_dependente)) |>
    dplyr::mutate(
      id_municipio = as.integer(id_municipio),
      DS_CARGO = factor(DS_CARGO, levels = c("PREFEITO", "VEREADOR")),
      petro_dependente = factor(petro_dependente,
                                levels = c("Outros", "Petro-dependente")))

  # --- modelos OLS bivariados (mesmas especificações do qmd) ---------------
  ajusta <- function(formula, dados) stats::lm(formula, data = dados)
  modelos <- list(
    nep_vereador = ajusta(nep ~ log(aptos) + petro_dependente,
                          subset(base, DS_CARGO == "VEREADOR")),
    nep_prefeito = ajusta(nep ~ log(aptos) + petro_dependente,
                          subset(base, DS_CARGO == "PREFEITO")),
    frag_vereador = ajusta(fragmentacao ~ log(aptos) + petro_dependente,
                           subset(base, DS_CARGO == "VEREADOR")),
    comparecimento = ajusta(p_comp ~ log(aptos) + petro_dependente,
                            subset(base, DS_CARGO == "VEREADOR")),
    brancos_vereador = ajusta(p_brancos ~ log(aptos) + petro_dependente,
                              subset(base, DS_CARGO == "VEREADOR")),
    brancos_prefeito = ajusta(p_brancos ~ log(aptos) + petro_dependente,
                              subset(base, DS_CARGO == "PREFEITO")),
    nulos_vereador = ajusta(p_nulos ~ log(aptos) + petro_dependente,
                            subset(base, DS_CARGO == "VEREADOR")),
    nulos_prefeito = ajusta(p_nulos ~ log(aptos) + petro_dependente,
                            subset(base, DS_CARGO == "PREFEITO")),
    candidaturas_fem = ajusta(perc_candidaturas ~ log(aptos) + petro_dependente,
                              subset(base, DS_CARGO == "VEREADOR")),
    eleitas_fem = ajusta(perc_candidaturas_eleitas ~ log(aptos) + petro_dependente,
                         subset(base, DS_CARGO == "VEREADOR"))
  )

  # --- série longa de comparecimento (ABS) --------------------------------
  abs_rj <- NULL
  ca <- .caminho_abs()
  if (!is.na(ca)) {
    e <- new.env()
    load(ca, envir = e)
    obj <- ls(e)[grepl("^ABS", ls(e))][1]
    if (!is.na(obj)) {
      a <- get(obj, envir = e)
      lookup <- base |>
        dplyr::distinct(id_municipio, alta_dependencia)
      abs_rj <- a |>
        dplyr::filter(SG_UF == "RJ", CD_CARGO %in% c(1, 11), NR_TURNO == 1) |>
        dplyr::mutate(id_municipio = as.integer(id_municipio)) |>
        dplyr::left_join(lookup, by = "id_municipio") |>
        dplyr::mutate(
          nivel = dplyr::if_else(cargo == "PRESIDENTE", "Nacional", "Local"),
          # rotulo_grau_alto() e não isTRUE(): isTRUE() de um vetor é sempre
          # FALSE e mandava todos os municípios para "Outros"; sem dose fica NA.
          petro_dependente = rotulo_grau_alto(alta_dependencia),
          # rótulo do ciclo pelos ANOS DE ELEIÇÃO que ele contém (o nome antigo
          # "2020-2022" agrupava 2018 e 2020 e enganava a leitura)
          ciclo_rot = NA_character_) |>
        dplyr::filter(!is.na(petro_dependente))   # sem dose: fora dos dois grupos
      lim <- abs_rj |>
        dplyr::group_by(ciclo) |>
        dplyr::summarise(rot = paste0(min(ANO_ELEICAO), "/", max(ANO_ELEICAO)),
                         ordem = min(ANO_ELEICAO), .groups = "drop") |>
        dplyr::arrange(ordem)
      abs_rj$ciclo_rot <- lim$rot[match(abs_rj$ciclo, lim$ciclo)]
      abs_rj$ciclo_rot <- factor(abs_rj$ciclo_rot, levels = lim$rot)
    }
  }

  out <- list(base = base, modelos = modelos, abs_rj = abs_rj,
              tem_abs = !is.null(abs_rj))
  out$insumos <- .insumos_ch9()
  saveRDS(out, arq)
  message("[08_cap9] cache gravado; ABS disponível: ", out$tem_abs)
  out
}

# ---------------------------------------------------------------------------
# 1. Comparecimento por ciclo, nível e petrodependência
# ---------------------------------------------------------------------------
faz_fig_comparecimento <- function(dados, salvar = TRUE) {
  if (!dados$tem_abs) {
    warning("ABS_98_24_pop_mun.Rda indisponível: figura de comparecimento não gerada.",
            call. = FALSE)
    return(NULL)
  }
  a <- dados$abs_rj |>
    dplyr::filter(!is.na(p_comp), !is.na(petro_dependente))
  n_mun <- a |> dplyr::distinct(id_municipio, petro_dependente) |>
    dplyr::count(petro_dependente)
  sub_n <- paste0(n_mun$petro_dependente, ": ", n_mun$n, " municípios", collapse = " · ")

  p <- ggplot2::ggplot(a, ggplot2::aes(x = ciclo_rot, y = p_comp, fill = nivel)) +
    ggplot2::geom_boxplot(linewidth = 0.3, outlier.size = 0.5, outlier.colour = "grey55",
                          width = 0.68) +
    ggplot2::facet_wrap(~petro_dependente) +
    ggplot2::scale_fill_manual(values = c(
      "Nacional" = .cor_nomeada(pal_categorica, c("Azul", "azul"), 2),
      "Local"    = .cor_nomeada(pal_categorica, c("Vermelho", "vermelho"), 3)), name = NULL) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(fmt_num(x, 0), "%")) +
    labs_fig(
      title = "Comparecimento eleitoral por ciclo, nível da eleição e petrodependência",
      subtitle = paste0("Municípios do Rio de Janeiro, 1998–2024. Cada caixa é a distribuição ",
                        "municipal; x = ciclo eleitoral rotulado pelos anos de eleição contidos.\n",
                        sub_n, "."),
      x = NULL, y = "Comparecimento (%)",
      caption = paste0("Caixa: quartis e mediana; traço: mediana; pontos: valores extremos. ",
                       "Petrodependente = graus Alta e Ext. Alta da regra do livro (acima de ",
                       .limites_petro[4], "% da receita em royalties, 2009–2013).\nA eleição municipal e a nacional alternam-se no ",
                       "tempo; comparar nível entre anos exige olhar a cor da caixa.")) +
    tema_fig(base_size = 9) +
    ggplot2::theme(legend.position = "top",
                   axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
  if (salvar) salva_fig(p, "cap9-comparecimento", width = 7.0, height = 4.4)
  p
}

# ---------------------------------------------------------------------------
# 2. Votos brancos × nulos (2024)
# ---------------------------------------------------------------------------
faz_fig_brancos_nulos <- function(dados, salvar = TRUE) {
  b <- dados$base |>
    dplyr::filter(!is.na(p_brancos), !is.na(p_nulos))
  medias <- b |>
    dplyr::group_by(DS_CARGO) |>
    dplyr::summarise(m_nulos = mean(p_nulos, na.rm = TRUE),
                     m_brancos = mean(p_brancos, na.rm = TRUE),
                     r = stats::cor(p_nulos, p_brancos, use = "complete.obs"),
                     .groups = "drop") |>
    dplyr::mutate(rot = paste0("r = ", fmt_num(r, 2)),
                  x = max(b$p_nulos, na.rm = TRUE) * 0.98,
                  y = max(b$p_brancos, na.rm = TRUE) * 0.98)
  # rótulos de município vêm do cache do cap. 4; se ele não existir (render
  # limpo sem o cap. 4), a figura sai sem rótulos em vez de quebrar
  tem_nome <- "municipio" %in% names(b)
  rot_petro <- if (tem_nome) b |>
    dplyr::filter(petro_dependente == "Petro-dependente", !is.na(municipio)) |>
    dplyr::mutate(municipio = ifelse(is.na(municipio), "", municipio))
  else tibble::tibble()

  p <- ggplot2::ggplot(b, ggplot2::aes(x = p_nulos, y = p_brancos)) +
    ggplot2::geom_vline(data = medias, ggplot2::aes(xintercept = m_nulos),
                        linetype = "dashed", colour = cor_contexto, linewidth = 0.35) +
    ggplot2::geom_hline(data = medias, ggplot2::aes(yintercept = m_brancos),
                        linetype = "dashed", colour = cor_contexto, linewidth = 0.35) +
    ggplot2::geom_point(ggplot2::aes(colour = petro_dependente,
                                     shape = petro_dependente),
                        size = 2.0, alpha = 0.9) +
    ggplot2::geom_text(data = medias,
                       ggplot2::aes(x = x, y = y, label = rot),
                       hjust = 1, vjust = 1, size = 2.6, colour = "grey35",
                       inherit.aes = FALSE) +
    ggplot2::facet_wrap(~DS_CARGO) +
    ggplot2::scale_colour_manual(values = c(
      "Outros" = cor_contexto,
      "Petro-dependente" = .cor_nomeada(pal_categorica, c("Vermelho", "vermelho"), 3)),
      name = NULL) +
    ggplot2::scale_shape_manual(values = c("Outros" = 16, "Petro-dependente" = 17),
                                name = NULL) +
    ggplot2::scale_x_continuous(labels = function(x) paste0(fmt_num(x, 0), "%")) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(fmt_num(x, 1), "%")) +
    labs_fig(
      title = "Votos brancos e nulos nos municípios fluminenses (2024)",
      subtitle = paste0("Cada ponto é um município. Linhas tracejadas: média do estado no cargo. ",
                        "Círculo = não petrodependente; triângulo = petrodependente."),
      x = "Votos nulos (%)", y = "Votos brancos (%)",
      caption = paste0("r = correlação de Pearson entre brancos e nulos dentro do cargo, ",
                       "declarada no painel. Petrodependente = acima de ", .limites_petro[4],
                       "% da receita em royalties (2009–2013).\nMunicípios petrodependentes rotulados; os demais ficam ",
                       "sem rótulo para não poluir.")) +
    tema_fig(base_size = 9) +
    ggplot2::theme(legend.position = "top")
  if (tem_nome && nrow(rot_petro)) {
    p <- p + ggrepel::geom_text_repel(seed = 42,
      data = rot_petro,
      ggplot2::aes(label = municipio, colour = petro_dependente),
      size = 1.9, segment.size = 0.15, segment.colour = "grey70",
      min.segment.length = 0, box.padding = 0.1, max.overlaps = 30,
      show.legend = FALSE)
  }
  if (salvar) salva_fig(p, "cap9-brancos-nulos", width = 7.0, height = 4.6)
  p
}

# ---------------------------------------------------------------------------
# 3. Forest plot dos OLS, padronizado
# ---------------------------------------------------------------------------
meta_ols <- tibble::tribble(
  ~modelo,              ~bloco,          ~rotulo,
  "nep_vereador",       "Competição",    "NEP — vereador",
  "nep_prefeito",       "Competição",    "NEP — prefeito",
  "frag_vereador",      "Competição",    "Fragmentação da câmara",
  "comparecimento",     "Participação",  "Comparecimento",
  "brancos_vereador",   "Participação",  "Votos brancos — vereador",
  "brancos_prefeito",   "Participação",  "Votos brancos — prefeito",
  "nulos_vereador",     "Participação",  "Votos nulos — vereador",
  "nulos_prefeito",     "Participação",  "Votos nulos — prefeito",
  "candidaturas_fem",   "Gênero",        "Candidaturas femininas",
  "eleitas_fem",        "Gênero",        "Vereadoras eleitas"
)

faz_fig_ols <- function(dados, salvar = TRUE) {
  termo <- "petro_dependentePetro-dependente"
  d <- purrr::imap_dfr(dados$modelos, function(m, nm) {
    b  <- stats::coef(m)
    se <- sqrt(diag(stats::vcov(m)))
    y  <- stats::model.response(stats::model.frame(m))
    dp <- stats::sd(y, na.rm = TRUE)
    tibble::tibble(modelo = nm, estimate = b[[termo]], std.error = se[[termo]],
                   conf.low = b[[termo]] - 1.96 * se[[termo]],
                   conf.high = b[[termo]] + 1.96 * se[[termo]],
                   p.value = summary(m)$coefficients[termo, 4],
                   n = stats::nobs(m), dp_desfecho = dp,
                   bruto = b[[termo]],
                   bruto_lo = b[[termo]] - 1.96 * se[[termo]],
                   bruto_hi = b[[termo]] + 1.96 * se[[termo]])
  }) |>
    dplyr::left_join(meta_ols, by = "modelo") |>
    dplyr::mutate(
      est = estimate / dp_desfecho,
      lo  = conf.low / dp_desfecho,
      hi  = conf.high / dp_desfecho,
      bloco = factor(bloco, levels = c("Competição", "Participação", "Gênero")),
      rotulo = factor(rotulo, levels = rev(meta_ols$rotulo)),
      sig = !(lo <= 0 & hi >= 0))

  cores_bloco <- c("Competição"  = .cor_nomeada(pal_categorica, c("Preto", "preto"), 1),
                   "Participação" = .cor_nomeada(pal_categorica, c("Azul", "azul"), 2),
                   "Gênero"      = .cor_nomeada(pal_categorica, c("Verde", "verde"), 4))
  formas_bloco <- c(Competição = 15, Participação = 16, Gênero = 17)
  xr <- range(c(d$lo, d$hi, 0), na.rm = TRUE)
  off <- diff(xr) * 0.03
  xmax <- xr[2] + diff(xr) * 0.55

  p <- ggplot2::ggplot(d, ggplot2::aes(y = rotulo)) +
    ggplot2::geom_vline(xintercept = 0, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::geom_hline(yintercept = c(7.5, 3.5), colour = "grey88", linewidth = 0.3) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi, colour = bloco),
                           orientation = "y", width = 0.18, linewidth = 0.5) +
    ggplot2::geom_point(ggplot2::aes(x = est, colour = bloco, shape = bloco),
                        size = 2.6, fill = "white", stroke = 0.4) +
    ggplot2::geom_text(ggplot2::aes(x = hi + off,
                                    label = paste0(fmt_num(est, 2), " (",
                                                   fmt_num(lo, 2), " a ",
                                                   fmt_num(hi, 2), ")")),
                       hjust = 0, size = 2.6, colour = "grey25") +
    ggplot2::scale_colour_manual(values = cores_bloco, name = NULL) +
    ggplot2::scale_shape_manual(values = formas_bloco, name = NULL) +
    ggplot2::scale_x_continuous(labels = fmt_num) +
    ggplot2::coord_cartesian(xlim = c(min(xr[1] - off, -0.5), xmax)) +
    labs_fig(
      title = "Efeito da petrodependência sobre indicadores políticos (2024)",
      subtitle = paste0("Modelos OLS com controle de log(aptos); efeito da dummy padronizado pelo ",
                        "desvio-padrão do desfecho. IC 95%.\n",
                        "Desfechos têm unidades diferentes (NEP, %, p.p.); por isso a escala é ",
                        "comum em desvios-padrão, não em unidades brutas."),
      x = "Efeito padronizado (desvios-padrão do desfecho)",
      y = NULL,
      caption = paste0("Abaixo de zero: petrodependência reduz o indicador; acima: amplia. ",
                       "O intervalo cruzando o zero = efeito não distinguível de zero a 5%.\n",
                       "N e coeficiente bruto de cada modelo na tabela do FIGURAS.md. ",
                       "Linhas horizontais separam blocos temáticos.")) +
    tema_fig(base_size = 9.5) +
    ggplot2::ylab(NULL) +
    ggplot2::theme(legend.position = "top",
                   panel.grid.major.y = ggplot2::element_blank())
  if (salvar) salva_fig(p, "cap9-forest-ols", width = 7.2, height = 5.2)
  p
}

faz_cap9 <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch9()
  message("[08_cap9] figuras do capítulo de impactos políticos...")
  p1 <- faz_fig_comparecimento(dados, salvar)
  p2 <- faz_fig_brancos_nulos(dados, salvar)
  p3 <- faz_fig_ols(dados, salvar)
  invisible(list(comparecimento = p1, brancos_nulos = p2, forest_ols = p3))
}

if (sys.nframe() == 0L) {
  d <- prepara_ch9(forcar = TRUE)
  r <- faz_cap9(d)
  cat("\nMunicípios petrodependentes na base do capítulo:",
      dplyr::n_distinct(d$base$id_municipio[d$base$alta_dependencia]), "\n")
  cat("ABS disponível:", d$tem_abs, "\n")
}
