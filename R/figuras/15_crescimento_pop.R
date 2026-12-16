# R/figuras/15_crescimento_pop.R — crescimento populacional dos municípios de dose alta
# (cap. 4). Lê os objetos gravados por R/dados/09_crescimento_populacional.R:
#   DADOS/objetos/crescimento_amc.csv, DADOS/objetos/eleitorado_municipio.csv
# e o cache da S4 (R/figuras/14_s4_gasto.R) para as petro-rendas por habitante.
#
# Três perguntas:
#  1. As AMCs de dose alta (graus Alta e Ext. Alta) crescem mais que o resto do estado,
#     que as AMCs vizinhas e que o resto do litoral do estado? Em que período?
#  2. Entre os 62 municípios de dose alta, quem perdeu menos petro-renda cresceu mais?
#  3. O eleitorado, observado a cada dois anos, continuou a crescer depois do choque?

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists(".limites_petro")) source(file.path(raiz_projeto(), "R", "00_tratamento.R"))

.periodos_pop <- c(c9100 = "1991–2000", c0010 = "2000–2010", c1022 = "2010–2022")
.refs_pop <- c(uf = "Resto do estado", viz = "AMCs vizinhas", costa_uf = "Resto do litoral do estado")

prepara_pop <- function(s4) {
  r <- raiz_projeto()
  f_amc <- file.path(r, "DADOS", "objetos", "crescimento_amc.csv")
  f_ele <- file.path(r, "DADOS", "objetos", "eleitorado_municipio.csv")
  for (f in c(f_amc, f_ele)) if (!file.exists(f)) stop("rode R/dados/09_crescimento_populacional.R: falta ", f)
  amc <- utils::read.csv(f_amc, colClasses = c(code_amc = "character")) |>
    dplyr::mutate(categoria = factor(categoria, levels = .categorias_petro),
                  alta = grau_alto(categoria))
  stopifnot(nrow(amc) == 4298L)

  # 1. crescimento a mais (p.p. ao ano): alta contra as demais AMCs com dose
  exc <- purrr::map_dfr(names(.periodos_pop), function(k) purrr::map_dfr(names(.refs_pop), function(rf) {
    d <- amc |> dplyr::filter(!is.na(categoria)) |>
      dplyr::mutate(y = .data[[k]] - .data[[paste0(k, "_", rf)]]) |>
      dplyr::filter(!is.na(y))
    if (rf == "costa_uf") d <- dplyr::filter(d, costeira)
    m <- fixest::feols(y ~ alta, d, vcov = "hetero")
    ct <- fixest::coeftable(m)["altaTRUE", ]
    tibble::tibble(periodo = k, ref = rf, est = unname(ct[1]), se = unname(ct[2]),
                   n_alta = sum(d$alta), n = nrow(d),
                   med_alta = stats::median(d$y[d$alta]))
  })) |> dplyr::mutate(lo = est - 1.96 * se, hi = est + 1.96 * se)

  # 2. petro-rendas e crescimento entre os municípios de dose alta
  mm <- as.data.frame(lapply(s4$medias_mun, unname)) |>
    dplyr::mutate(id_municipio = as.character(id_municipio))
  le <- function(f) { d <- jsonlite::fromJSON(file.path(r, "DADOS", "ibge", f))[-1, ]
    tibble::tibble(id_municipio = d$D1C, ano = d$D3C, pop = suppressWarnings(as.numeric(d$V))) }
  cen <- dplyr::bind_rows(le("t202_n6.json"), le("t4709_n6.json")) |>
    tidyr::pivot_wider(names_from = ano, values_from = pop, names_prefix = "p")
  uf <- amc_uf <- NULL
  cod <- utils::read.delim(file.path(r, "R", "dados", "ponte_municipios.tsv"),
                           colClasses = "character")[c("id_municipio", "sigla_uf")]
  stopifnot(nrow(cod) == 5570L, !anyDuplicated(cod$id_municipio))
  mun <- mm |> dplyr::inner_join(cen, by = "id_municipio") |>
    dplyr::inner_join(cod, by = "id_municipio") |>
    dplyr::filter(!is.na(p2010), !is.na(p2022)) |>
    dplyr::group_by(sigla_uf) |>
    dplyr::mutate(c_uf = 100 * (((sum(p2022) - p2022) / (sum(p2010) - p2010))^(1 / 12) - 1)) |>
    dplyr::ungroup() |>
    dplyr::mutate(c1022 = 100 * ((p2022 / p2010)^(1 / 12) - 1), exc = c1022 - c_uf,
                  var_rendas = pos - pre)
  alta_mun <- dplyr::filter(mun, grau_alto(factor(as.character(categoria_dose), levels = .categorias_petro)))
  stopifnot(nrow(alta_mun) == 62L)
  ct <- stats::cor.test(alta_mun$var_rendas, alta_mun$exc, method = "spearman", exact = FALSE)

  # 3. eleitorado: estudo de evento, ref. 2012
  dose <- mm |> dplyr::select(id_municipio, dose_num)
  ele <- utils::read.csv(f_ele, colClasses = c(id_municipio = "character")) |>
    dplyr::inner_join(dose, by = "id_municipio") |>
    dplyr::inner_join(cod, by = "id_municipio") |>
    dplyr::filter(!is.na(dose_num), aptos > 0)
  es <- function(d, fe) {
    m <- fixest::feols(stats::as.formula(paste("log(aptos) ~ i(ano, dose_num, ref = 2012) |", fe)),
                       d, cluster = ~id_municipio)
    ctb <- fixest::coeftable(m)
    tibble::tibble(ano = as.integer(sub(".*::(\\d{4}):.*", "\\1", rownames(ctb))),
                   b = unname(ctb[, 1]), se = unname(ctb[, 2]))
  }
  ele_es <- dplyr::bind_rows(
    es(ele, "id_municipio + ano") |> dplyr::mutate(versao = "ano"),
    es(ele, "id_municipio + sigla_uf^ano") |> dplyr::mutate(versao = "uf_ano"),
    es(dplyr::filter(ele, !id_municipio %in% s4$subiram), "id_municipio + ano") |>
      dplyr::mutate(versao = "sem_subiram")) |>
    dplyr::mutate(est = 100 * (exp(5 * b) - 1), lo = 100 * (exp(5 * (b - 1.96 * se)) - 1),
                  hi = 100 * (exp(5 * (b + 1.96 * se)) - 1))

  # o eleitorado acompanha a população dos censos em 2010-2022? (contraste de 5 passos)
  cen_ele <- cen |> dplyr::select(id_municipio, p2010, p2022) |>
    dplyr::inner_join(ele |> dplyr::filter(ano %in% c(2010L, 2022L)) |>
                        dplyr::select(id_municipio, ano, aptos, dose_num) |>
                        tidyr::pivot_wider(names_from = ano, values_from = aptos, names_prefix = "e"),
                      by = "id_municipio") |>
    dplyr::filter(!is.na(p2010), !is.na(p2022), !is.na(e2010), !is.na(e2022)) |>
    dplyr::mutate(dpop = log(p2022 / p2010), dele = log(e2022 / e2010))
  contr <- function(v) { m <- fixest::feols(stats::as.formula(paste(v, "~ dose_num")), cen_ele, vcov = "hetero")
    100 * (exp(5 * unname(stats::coef(m)["dose_num"])) - 1) }
  pop_vs_ele <- c(pop = contr("dpop"), ele = contr("dele"))

  list(amc = amc, exc = exc, alta_mun = alta_mun, pop_vs_ele = pop_vs_ele,
       cor_rendas = list(rho = unname(ct$estimate), p = ct$p.value, n = nrow(alta_mun)),
       ele_es = ele_es, n_mun_ele = dplyr::n_distinct(ele$id_municipio))
}

faz_fig_crescimento_pop <- function(pop, salvar = TRUE) {
  d <- pop$exc |>
    dplyr::mutate(periodo = factor(.periodos_pop[periodo], levels = .periodos_pop),
                  ref = factor(.refs_pop[ref], levels = .refs_pop))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = periodo, y = est, colour = ref, shape = ref)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0,
                           position = ggplot2::position_dodge(width = 0.5), linewidth = 0.55) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.5), size = 2.2) +
    ggplot2::scale_colour_manual(values = c("#0c3547", "#D55E00", "#009E73"), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15), name = NULL) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 1)) +
    labs_fig(x = "Período intercensitário",
             y = "Crescimento a mais, dose alta − demais (p.p. ao ano)") +
    tema_fig(base_size = 10) +
    ggplot2::theme(legend.position = "top")
  if (salvar) salva_fig(p, "fig-crescimento-pop", width = 7, height = 4.2)
  p
}

faz_fig_eleitorado <- function(pop, salvar = TRUE) {
  rot <- c(ano = "Efeitos fixos de ano", uf_ano = "Efeitos fixos de UF × ano",
           sem_subiram = "Sem os 20 com petro-rendas em alta")
  base <- tibble::tibble(ano = 2012L, est = 0, lo = 0, hi = 0)
  d <- dplyr::bind_rows(lapply(names(rot), function(v)
    dplyr::bind_rows(dplyr::filter(pop$ele_es, versao == v), dplyr::mutate(base, versao = v)))) |>
    dplyr::mutate(versao = factor(rot[versao], levels = rot))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = ano, y = est, colour = versao, shape = versao)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = 2014.5, linetype = "dashed", colour = "grey55") +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0,
                           position = ggplot2::position_dodge(width = 0.9), linewidth = 0.5) +
    ggplot2::geom_point(position = ggplot2::position_dodge(width = 0.9), size = 2) +
    ggplot2::scale_colour_manual(values = c("#0c3547", "#D55E00", "#009E73"), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15), name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(2004, 2024, 4)) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 0)) +
    labs_fig(x = "Ano da eleição", y = "Ext. Alta − Insignificante, em relação a 2012 (%)") +
    tema_fig(base_size = 10) +
    ggplot2::theme(legend.position = "top")
  if (salvar) salva_fig(p, "fig-eleitorado", width = 7, height = 4.2)
  p
}

# nomes c4_cres_* e c4_ele_* do objeto numeros
numeros_pop <- function(pop) {
  ex <- function(k, rf, col = "est") {
    v <- pop$exc[[col]][pop$exc$periodo == k & pop$exc$ref == rf]
    stopifnot(length(v) == 1L); v
  }
  amc_nome <- function(padrao) {
    i <- grep(padrao, pop$amc$nomes)
    if (length(i) != 1L) stop("AMC não única para ", padrao)
    pop$amc[i, ]
  }
  ee <- function(v, a, col = "est") {
    x <- pop$ele_es[[col]][pop$ele_es$versao == v & pop$ele_es$ano == a]
    stopifnot(length(x) == 1L); x
  }
  out <- list()
  for (k in names(.periodos_pop)) for (rf in names(.refs_pop)) for (col in c("est", "lo", "hi")) {
    out[[paste0("c4_cres_", k, "_", rf, if (col != "est") paste0("_", col) else "")]] <- ex(k, rf, col)
  }
  out$c4_cres_n_alta_costa <- pop$exc$n_alta[pop$exc$periodo == "c1022" & pop$exc$ref == "costa_uf"]
  out$c4_cres_n_alta       <- pop$exc$n_alta[pop$exc$periodo == "c1022" & pop$exc$ref == "uf"]
  out$c4_cres_n_costeiras  <- sum(pop$amc$costeira)
  for (nm in c(campos = "Campos dos Goytacazes", rostras = "Rio das Ostras", macae = "Macaé",
               cabofrio = "Cabo Frio", saquarema = "^Saquarema$", marica = "^Maricá$", sjb = "São João da Barra")) {
    a <- amc_nome(nm)
    key <- names(which(c(campos = "Campos dos Goytacazes", rostras = "Rio das Ostras", macae = "Macaé",
                         cabofrio = "Cabo Frio", saquarema = "^Saquarema$", marica = "^Maricá$",
                         sjb = "São João da Barra") == nm))
    out[[paste0("c4_cres_", key, "_0010")]] <- a$c0010
    out[[paste0("c4_cres_", key, "_1022")]] <- a$c1022
  }
  out$c4_cres_rho   <- pop$cor_rendas$rho
  out$c4_cres_rho_n <- pop$cor_rendas$n
  ro <- pop$alta_mun[grepl("^Rio das Ostras$", pop$alta_mun$municipio), ]
  stopifnot(nrow(ro) == 1L)
  out$c4_cres_ro_perda <- 100 * (1 - ro$pos / ro$pre)
  out$c4_cres_ro_exc   <- ro$exc
  for (a in c(2014L, 2016L, 2020L, 2024L)) out[[paste0("c4_ele_", a)]] <- ee("ano", a)
  out$c4_ele_2024_lo <- ee("ano", 2024L, "lo"); out$c4_ele_2024_hi <- ee("ano", 2024L, "hi")
  out$c4_ele_2024_uf <- ee("uf_ano", 2024L); out$c4_ele_2024_sem <- ee("sem_subiram", 2024L)
  out$c4_ele_2004 <- ee("ano", 2004L)
  out$c4_ele_n_mun <- pop$n_mun_ele
  out$c4_ele_vs_pop_censo <- unname(pop$pop_vs_ele["pop"])
  out$c4_ele_vs_pop_ele   <- unname(pop$pop_vs_ele["ele"])
  out <- lapply(out, unname)
  if (any(vapply(out, function(x) length(x) != 1L || is.na(x), logical(1)))) stop("numeros_pop: valor ausente")
  out
}
