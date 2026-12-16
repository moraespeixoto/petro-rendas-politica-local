# R/figuras/07_fig_cap5.R
# Cap. 5 — Royalties, gastos públicos e reeleição.
#
# Decisões (S6 do plano da correção 2, aceitas pelo autor em 13/12/2026):
#   * duas margens, estimadas em separado: tentar a reeleição (venceu ou perdeu,
#     contra não tentou), entre os prefeitos que podiam concorrer; e vencer, entre
#     os que concorreram. O desfecho de "reeleito entre todos" (o antigo) fica
#     como comparação, porque é o produto das duas margens.
#   * exposição medida nos anos do mandato antes do ano da eleição (t-3 a t-1,
#     .ciclos_pre_eleicao em R/00_tratamento.R) e NEP da eleição anterior: o NEP da mesma eleição é resultado conjunto com a reeleição.
#   * tratamento do livro (graus Alta e Ext. Alta, >15%, grau_alto()); robustez
#     única pelo grau Ext. Alta (>25%, grau_ext_alto()); versão contínua (rendas
#     per capita, OR por R$ 100) só na margem de vencer.
#   * OR em escala log, linha de referência em 1; IC 95% Wald.
#   * todos os modelos passam por .ajusta_ch5() (uma chamada de glmer).
#
# Uso: source(00_util); source(this); faz_fig_cap5()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists("rotulo_grau_alto", mode = "function")) source(file.path(raiz_projeto(), "R", "00_tratamento.R"))

.arquivo_cache_ch5 <- .dir_cache("ch5.rds")

.controles_ch5 <- paste("log(populacao) + idhm_e_10 + Iidhm_r_10 + gini_10 +",
                        "Nep_PREFEITO_ant + Nep_VEREADOR_ant + DS_GENERO")

.ajusta_ch5 <- function(y, x, dados, ciclo = FALSE) {
  fo <- if (ciclo) {
    sprintf("%s ~ %s:ciclo + ciclo + %s + (1 | uf)", y, x, .controles_ch5)
  } else {
    sprintf("%s ~ %s + %s + (1 | ciclo/uf)", y, x, .controles_ch5)
  }
  lme4::glmer(stats::as.formula(fo), data = dados,
              family = stats::binomial(link = "logit"),
              control = lme4::glmerControl(optimizer = "bobyqa"))
}

prepara_ch5 <- function(forcar = FALSE) {
  if (file.exists(.arquivo_cache_ch5) && !forcar) {
    out <- readRDS(.arquivo_cache_ch5)
    if (identical(out$insumos, .insumos_tratamento("DADOS/banco_modelo.Rda", "R/figuras/07_fig_cap5.R"))) {
      message("[07_cap5] cache com os mesmos insumos, reutilizando.")
      return(out)
    }
    message("[07_cap5] insumos mudaram: reestimando.")
  }
  .falta(c("lme4"))
  raiz <- raiz_projeto()
  caminho <- file.path(raiz, "DADOS", "banco_modelo.Rda")
  if (!file.exists(caminho)) stop("DADOS/banco_modelo.Rda ausente: rode reconstrucao/construir_banco_modelo.R", call. = FALSE)
  load(caminho)
  for (v in c("concorreu", "petro_alta_pre", "petro_ext_alta_pre", "Nep_PREFEITO_ant"))
    if (!v %in% names(banco_modelo)) stop("banco_modelo sem ", v, ": rode reconstrucao/construir_banco_modelo.R", call. = FALSE)

  # prefeitos que podiam concorrer (venceu, perdeu ou não tentou; impedidos fora)
  d <- subset(banco_modelo,
              situacao_candidato %in% c(1, 2, 3) &
                DS_GENERO %in% c("MASCULINO", "FEMININO"))
  dc <- subset(d, concorreu == 1)

  modelos <- list(
    tenta      = .ajusta_ch5("concorreu", "petro_alta_pre", d),
    tenta_ext  = .ajusta_ch5("concorreu", "petro_ext_alta_pre", d),
    vence      = .ajusta_ch5("reeleito", "petro_alta_pre", dc),
    vence_ext  = .ajusta_ch5("reeleito", "petro_ext_alta_pre", dc),
    vence_cont = .ajusta_ch5("reeleito", "soma_rendas_per_capita_pre", dc),
    incond     = .ajusta_ch5("reeleito", "petro_alta_pre", d),
    incond_ext = .ajusta_ch5("reeleito", "petro_ext_alta_pre", d))
  # por ciclo: interação tratamento × ciclo, efeito aleatório de UF
  modelos_ciclo <- list(
    tenta     = .ajusta_ch5("concorreu", "petro_alta_pre", d, ciclo = TRUE),
    vence     = .ajusta_ch5("reeleito", "petro_alta_pre", dc, ciclo = TRUE),
    vence_ext = .ajusta_ch5("reeleito", "petro_ext_alta_pre", dc, ciclo = TRUE))

  # taxas brutas por grau (dose pré-eleitoral) e ciclo: reeleitos entre os que
  # podiam concorrer, proporção que tentou e vitória entre os que tentaram
  resume <- function(x) dplyr::summarise(x,
    taxa = 100 * mean(reeleito), tentou = 100 * mean(concorreu),
    venceu = 100 * mean(reeleito[concorreu == 1]), n = dplyr::n(), .groups = "drop")
  taxas <- d |>
    dplyr::mutate(grau = as.character(categoria_dose_pre)) |>
    dplyr::filter(!is.na(grau)) |>
    dplyr::group_by(grau, ciclo) |> resume() |>
    dplyr::bind_rows(d |> dplyr::group_by(ciclo) |> resume() |>
                       dplyr::mutate(grau = "Todos"))
  margens <- d |>
    dplyr::filter(!is.na(petro_alta_pre)) |>
    dplyr::mutate(grupo = rotulo_grau_alto(as.logical(petro_alta_pre))) |>
    dplyr::group_by(grupo, ciclo) |> resume()

  out <- list(modelos = modelos, modelos_ciclo = modelos_ciclo,
              taxas = taxas, margens = margens,
              n = as.integer(stats::nobs(modelos$tenta)),
              n_concorreu = as.integer(stats::nobs(modelos$vence)),
              # municípios com ao menos um ciclo no grau (contagem para a prosa)
              n_alta = dplyr::n_distinct(d$id_municipio[d$petro_alta_pre %in% 1]),
              n_ext_alta = dplyr::n_distinct(d$id_municipio[d$petro_ext_alta_pre %in% 1]),
              royalties = dc$soma_rendas_per_capita_pre)
  out$insumos <- .insumos_tratamento("DADOS/banco_modelo.Rda", "R/figuras/07_fig_cap5.R")
  saveRDS(out, .arquivo_cache_ch5)
  message("[07_cap5] cache gravado.")
  out
}

# OR + IC 95% Wald para um termo exato de um glmer
.or_glmer <- function(m, termo, incremento = 1) {
  b  <- lme4::fixef(m)
  se <- sqrt(diag(as.matrix(stats::vcov(m))))
  if (!termo %in% names(b)) stop("Termo ausente: ", termo, call. = FALSE)
  est <- exp(b[[termo]] * incremento)
  lo  <- exp((b[[termo]] - 1.96 * se[[termo]]) * incremento)
  hi  <- exp((b[[termo]] + 1.96 * se[[termo]]) * incremento)
  tibble::tibble(termo = termo, estimate = unname(est),
                 conf.low = unname(lo), conf.high = unname(hi))
}

# OR por ciclo (IC 95% Wald) dos modelos com interação tratamento × ciclo
or_por_ciclo <- function(dados = NULL) {
  if (is.null(dados)) dados <- prepara_ch5()
  purrr::imap_dfr(dados$modelos_ciclo, function(m, nome) {
    b <- lme4::fixef(m); se <- sqrt(diag(as.matrix(stats::vcov(m))))
    k <- grep("^petro_.*_pre:ciclo", names(b))
    if (length(k) != 4L) stop("or_por_ciclo: esperava 4 ciclos em ", nome, call. = FALSE)
    tibble::tibble(modelo = nome, ciclo = sub(".*:ciclo", "", names(b)[k]),
                   or = exp(b[k]), lo = exp(b[k] - 1.96 * se[k]),
                   hi = exp(b[k] + 1.96 * se[k]))
  })
}

# Mediana do gasto em saúde per capita (R$ de jan/2023) dos municípios dos graus
# Alta e Ext. Alta (dose 2009–2013) contra os demais, por ano; painel do cap. 4
gasto_saude_grupos <- function(painel) {
  painel |>
    dplyr::mutate(alta = grau_alto(categoria_dose) %in% TRUE) |>
    dplyr::group_by(ano) |>
    dplyr::summarise(petro = stats::median(saude_pc[alta], na.rm = TRUE),
                     outros = stats::median(saude_pc[!alta], na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::mutate(razao = petro / outros)
}

# Números do capítulo lidos dos modelos (a prosa do livro lê daqui, via
# R/00_numeros.R): OR e IC 95% Wald de cada margem, da robustez e dos controles.
numeros_cap5 <- function(dados = NULL) {
  if (is.null(dados)) dados <- prepara_ch5()
  m <- dados$modelos
  ic <- function(t) c(t$conf.low, t$conf.high)
  t <- list(
    tenta  = .or_glmer(m$tenta, "petro_alta_pre"),
    tenta_ext = .or_glmer(m$tenta_ext, "petro_ext_alta_pre"),
    vence  = .or_glmer(m$vence, "petro_alta_pre"),
    vence_ext = .or_glmer(m$vence_ext, "petro_ext_alta_pre"),
    incond = .or_glmer(m$incond, "petro_alta_pre"),
    incond_ext = .or_glmer(m$incond_ext, "petro_ext_alta_pre"))
  out <- list()
  for (k in names(t)) {
    out[[paste0("reel_", k, "_or")]] <- t[[k]]$estimate
    out[[paste0("reel_", k, "_ic")]] <- ic(t[[k]])
  }
  # controles, no modelo de vencer (e o NEP também no de tentar)
  ctl <- list(populacao = .or_glmer(m$vence, "log(populacao)"),
              genero = .or_glmer(m$vence, "DS_GENEROMASCULINO"),
              gini = .or_glmer(m$vence, "gini_10"),
              nep_pref = .or_glmer(m$vence, "Nep_PREFEITO_ant"),
              nep_ver = .or_glmer(m$vence, "Nep_VEREADOR_ant"),
              nep_pref_tenta = .or_glmer(m$tenta, "Nep_PREFEITO_ant"),
              genero_tenta = .or_glmer(m$tenta, "DS_GENEROMASCULINO"),
              vence_cont = .or_glmer(m$vence_cont, "soma_rendas_per_capita_pre", incremento = 100))
  for (k in names(ctl)) {
    out[[paste0(k, "_or")]] <- ctl[[k]]$estimate
    out[[paste0(k, "_ic")]] <- ic(ctl[[k]])
  }
  c(out, list(
    reeleicao_n = dados$n, reeleicao_n_concorreu = dados$n_concorreu,
    reeleicao_mun_alta = dados$n_alta, reeleicao_mun_ext = dados$n_ext_alta))
}

faz_fig_cap5 <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch5()
  m <- dados$modelos

  interesse <- tibble::tribble(
    ~modelo,      ~termo,                        ~incr, ~rotulo,
    "tenta",      "petro_alta_pre",              1,     "Tentar: Alta ou Ext. Alta (>15%)",
    "tenta_ext",  "petro_ext_alta_pre",          1,     "Tentar: só Ext. Alta (>25%)",
    "vence",      "petro_alta_pre",              1,     "Vencer, se tentou: Alta ou Ext. Alta (>15%)",
    "vence_ext",  "petro_ext_alta_pre",          1,     "Vencer, se tentou: só Ext. Alta (>25%)",
    "vence_cont", "soma_rendas_per_capita_pre",  100,   "Vencer, se tentou: rendas per capita (por R$ 100)")
  controles <- c(
    `log(populacao)`   = "Log da população",
    idhm_e_10          = "IDHM-Educação",
    Iidhm_r_10         = "IDHM-Renda",
    gini_10            = "Índice de Gini",
    Nep_PREFEITO_ant   = "NEP — prefeito (eleição anterior)",
    Nep_VEREADOR_ant   = "NEP — vereador (eleição anterior)",
    DS_GENEROMASCULINO = "Prefeito homem (ref.: mulher)")

  d_int <- purrr::pmap_dfr(interesse, function(modelo, termo, incr, rotulo)
    dplyr::mutate(.or_glmer(m[[modelo]], termo, incremento = incr),
                  rotulo = rotulo, casas = ifelse(incr == 100, 3L, 2L), destaque = TRUE))
  d_ctl <- purrr::imap_dfr(controles, function(rot, t)
    dplyr::mutate(.or_glmer(m$vence, t), rotulo = rot, casas = 2L, destaque = FALSE))
  d <- dplyr::bind_rows(d_int, d_ctl) |>
    dplyr::mutate(rotulo = factor(rotulo, levels = rev(c(interesse$rotulo, unname(controles)))))

  # distribuição da variável contínua, para o leitor dimensionar R$ 100
  q <- stats::quantile(dados$royalties, c(.5, .9, .95), na.rm = TRUE)
  txt_roy <- paste0("Rendas do petróleo per capita (anos do mandato antes da eleição): mediana ",
                    fmt_brl(q[[1]]), "; p90 ", fmt_brl(q[[2]]), "; p95 ", fmt_brl(q[[3]]), ".")
  f <- function(x, k) ifelse(k == 3L, fmt_num(x, 3), fmt_num(x, 2))

  xr <- range(c(d$conf.low, d$conf.high, 1), na.rm = TRUE)
  p <- ggplot2::ggplot(d, ggplot2::aes(y = rotulo)) +
    ggplot2::geom_vline(xintercept = 1, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::geom_hline(yintercept = length(controles) + 0.5, colour = "grey88", linewidth = 0.3) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = conf.low, xmax = conf.high, colour = destaque),
                           orientation = "y", width = 0.18, linewidth = 0.5) +
    ggplot2::geom_point(ggplot2::aes(x = estimate, colour = destaque, shape = destaque),
                        size = 2.6, fill = "white", stroke = 0.4) +
    ggplot2::geom_text(ggplot2::aes(x = conf.high * 1.03,
                                    label = paste0(f(estimate, casas), " (", f(conf.low, casas),
                                                   "–", f(conf.high, casas), ")")),
                       hjust = 0, size = 2.3, colour = "grey25") +
    ggplot2::scale_colour_manual(values = c(`TRUE` = cor_destaque, `FALSE` = cor_contexto),
                                 guide = "none") +
    ggplot2::scale_shape_manual(values = c(`TRUE` = 18, `FALSE` = 16), guide = "none") +
    ggplot2::scale_x_log10(labels = function(x) fmt_num(x, 2)) +
    ggplot2::coord_cartesian(xlim = c(xr[1] * 0.9, xr[2] * 1.9)) +
    labs_fig(
      title = "Royalties e reeleição: razões de chance das duas margens",
      subtitle = paste0("OR (escala log) com IC 95% Wald; efeitos aleatórios por ciclo e UF. ",
                        "Tentar: N = ", fmt_num(dados$n, 0), " prefeitos que podiam concorrer; ",
                        "vencer: N = ", fmt_num(dados$n_concorreu, 0), " que concorreram.\n",
                        "Linha em 1 = ausência de efeito. Controles do modelo de vencer pela regra do livro."),
      x = "Razão de chance (OR, escala logarítmica)", y = NULL,
      caption = paste0("Dose medida nos anos do mandato antes do ano da eleição. ", txt_roy,
                       "\nLinha horizontal separa os coeficientes de interesse (acima) dos controles.")) +
    tema_fig(base_size = 10) +
    ggplot2::ylab(NULL) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  if (salvar) salva_fig(p, "cap5-reeleicao-or", width = 6.8, height = 5.2)
  p
}

if (sys.nframe() == 0L) {
  d <- prepara_ch5(forcar = TRUE)
  p <- faz_fig_cap5(d)
  str(numeros_cap5(d))
  print(or_por_ciclo(d), n = 20)
  print(d$margens)
}
