# 16_insumos.R
# Cap. 4, insumos de atenção básica e desfechos de saúde: o contraste entre as
# doses extremas (Ext. Alta − Insignificante = 5 passos de dose) depois de 2015,
# por desfecho, nas duas especificações (efeitos de ano; de UF × ano), sem 2020
# (pandemia), como desvio da tendência pré-choque por dose, com o teste conjunto
# dos anos anteriores ao choque, o efeito mínimo detectável e a correção de
# multiplicidade (Holm e Benjamini-Hochberg) como informação, não como corte.
#
# Entrada: o cache de R/figuras/01_dados_ch4.R (prepara_ch4()).
# Uso no livro: 04-gastos-sociais-sus.qmd, seção "Insumos e desfechos de saúde";
# números por numeros_ins() em R/00_numeros.R.

.efeitos_ins <- c(ano = "id_municipio + ano", uf_ano = "id_municipio + sigla_uf^ano")

# desfechos: variável, rótulo, unidade, se entra na família de multiplicidade
.desfechos_ins <- tibble::tribble(
  ~var,           ~rotulo,                                        ~unidade,           ~familia,
  "eg_cob_esf",   "Cobertura da ESF (e-Gestor)",                  "p.p.",             TRUE,
  "esf_eq_10k",   "Equipes de saúde da família por 10 mil hab.",  "equipes",          FALSE,
  "cob_vac_inf",  "Cobertura vacinal (BCG, pólio, tríplice viral)", "p.p.",           TRUE,
  "vac_bcg",      "Cobertura de BCG",                             "p.p.",             FALSE,
  "vac_polio",    "Cobertura de pólio",                           "p.p.",             FALSE,
  "vac_tv",       "Cobertura de tríplice viral (1ª dose)",        "p.p.",             FALSE,
  "tx_med",       "Médicos por mil hab.",                         "médicos",          TRUE,
  "tx_hosp_csap", "Internações por CSAP por 100 mil hab.",        "internações",      TRUE,
  "tx_mort_csap", "Óbitos por CSAP por 100 mil hab.",             "óbitos",           TRUE,
  "tmi",          "Mortalidade infantil por mil nascidos vivos",  "óbitos",           TRUE)

.passos <- 5

.wald_pre_ins <- function(m) {
  termos <- names(stats::coef(m))
  k <- suppressWarnings(as.integer(sub("^event_time::(-?[0-9]+):.*", "\\1", termos)))
  pre <- termos[!is.na(k) & k <= 0]           # anos até 2013, sem a referência (2012)
  if (!length(pre)) return(c(p = NA_real_, n = 0))
  w <- NULL
  invisible(utils::capture.output(w <- fixest::wald(m, keep = paste0("^\\Q", pre, "\\E$"))))
  c(p = as.numeric(w$p), n = length(pre))
}

prepara_ins <- function(dados) {
  .falta(c("fixest", "purrr"))
  p <- dados$painel_es
  falta_var <- setdiff(.desfechos_ins$var, names(p))
  if (length(falta_var)) stop("insumos: variável ausente do painel: ", paste(falta_var, collapse = ", "))
  p <- p |> dplyr::mutate(t = ano - 2013L, ep = ifelse(ano >= 2014L, ano, 0L))

  linha <- function(v, fe, esp, dd) {
    m <- fixest::feols(stats::as.formula(paste0(v, " ~ dose_num:pos2015 | ", .efeitos_ins[[fe]])),
                       data = dd, cluster = ~id_municipio)
    tibble::tibble(var = v, efeitos = fe, especificacao = esp,
                   b = stats::coef(m)[["dose_num:pos2015"]],
                   se = fixest::se(m)[["dose_num:pos2015"]],
                   p = fixest::pvalue(m)[["dose_num:pos2015"]],
                   n = stats::nobs(m), ano_min = min(dd$ano), ano_max = max(dd$ano))
  }
  tendencia <- function(v, fe, dd) {
    m <- fixest::feols(stats::as.formula(paste0(v, " ~ dose_num:t + i(ep, dose_num, ref = 0) | ",
                                                .efeitos_ins[[fe]])), data = dd, cluster = ~id_municipio)
    nm <- grep("^ep::20(1[5-9]|20):dose_num$", names(stats::coef(m)), value = TRUE)
    if (length(nm) != 6L) stop("desvio da tendência (", v, "): anos pós esperados 2015-2020")
    w <- rep(1 / 6, 6)
    b <- sum(stats::coef(m)[nm] * w); se <- sqrt(drop(t(w) %*% stats::vcov(m)[nm, nm] %*% w))
    tibble::tibble(var = v, efeitos = fe, especificacao = "Desvio da tendência pré-choque",
                   b = b, se = se, p = 2 * stats::pnorm(-abs(b / se)), n = stats::nobs(m),
                   ano_min = min(dd$ano), ano_max = max(dd$ano))
  }

  res <- list(); pre <- list(); base <- list()
  for (v in .desfechos_ins$var) {
    dd <- p |> dplyr::filter(!is.na(.data[[v]]))
    if (!nrow(dd)) stop("insumos: sem observações para ", v)
    b0 <- mean(dd[[v]][dd$ano <= 2013 & dd$dose_num == 5])
    if (is.na(b0)) stop("insumos: média pré-choque do grau Ext. Alta ausente para ", v)
    base[[v]] <- tibble::tibble(var = v, media_pre_ext = b0,
                                n_mun = dplyr::n_distinct(dd$id_municipio))
    for (fe in names(.efeitos_ins)) {
      res[[length(res) + 1]] <- linha(v, fe, "Principal", dd)
      res[[length(res) + 1]] <- linha(v, fe, "Sem 2020", dd |> dplyr::filter(ano <= 2019))
      res[[length(res) + 1]] <- tendencia(v, fe, dd)
      es <- fixest::feols(stats::as.formula(paste0(v, " ~ i(event_time, dose_num, ref = -1) | ",
                                                   .efeitos_ins[[fe]])), data = dd, cluster = ~id_municipio)
      wp <- .wald_pre_ins(es)
      ct <- fixest::coeftable(es)
      k <- as.integer(sub("^event_time::(-?[0-9]+):.*", "\\1", rownames(ct)))
      pre[[length(pre) + 1]] <- tibble::tibble(var = v, efeitos = fe, p_pre = wp[["p"]],
                                               n_pre = wp[["n"]],
                                               es = list(tibble::tibble(ano = 2013L + k,
                                                                        b = ct[, 1], se = ct[, 2])))
    }
  }
  base <- dplyr::bind_rows(base)
  tab <- dplyr::bind_rows(res) |>
    dplyr::left_join(base, by = "var") |>
    dplyr::mutate(contraste = .passos * b, lo = .passos * (b - 1.96 * se), hi = .passos * (b + 1.96 * se),
                  pct = 100 * contraste / media_pre_ext, pct_lo = 100 * lo / media_pre_ext,
                  pct_hi = 100 * hi / media_pre_ext,
                  mde_pct = 100 * .passos * 2.8 * se / media_pre_ext)
  pre <- dplyr::bind_rows(pre)

  # família de multiplicidade: gasto por habitante (principal do cap.) e os seis
  # desfechos de insumo e resultado, na especificação com efeitos de ano
  fam <- tab |>
    dplyr::filter(especificacao == "Principal", efeitos == "ano",
                  var %in% .desfechos_ins$var[.desfechos_ins$familia]) |>
    dplyr::select(var, p)
  g <- dados$did_modelos$did_saude
  fam <- dplyr::bind_rows(tibble::tibble(var = "log_saude_pc",
                                         p = fixest::pvalue(g)[["dose_num:pos2015"]]), fam)
  if (nrow(fam) != 7L) stop("família de multiplicidade: esperados 7 desfechos")
  fam <- fam |> dplyr::mutate(p_holm = stats::p.adjust(p, "holm"), p_bh = stats::p.adjust(p, "BH"))

  list(tab = tab, pre = pre, fam = fam, base = base)
}

numeros_ins <- function(ins) {
  g <- function(v, esp, fe, campo) {
    r <- ins$tab[ins$tab$var == v & ins$tab$especificacao == esp & ins$tab$efeitos == fe, ]
    if (nrow(r) != 1) stop("insumos: linha ausente: ", v, " / ", esp, " / ", fe)
    r[[campo]]
  }
  curto <- c(eg_cob_esf = "esf", esf_eq_10k = "eq", cob_vac_inf = "vac", vac_bcg = "bcg",
             vac_polio = "polio", vac_tv = "tv", tx_med = "med", tx_hosp_csap = "hosp",
             tx_mort_csap = "mort", tmi = "tmi")
  esp <- c(Principal = "", `Sem 2020` = "_s20", `Desvio da tendência pré-choque` = "_tend")
  out <- list()
  for (v in names(curto)) for (e in names(esp)) for (fe in names(.efeitos_ins)) {
    nm <- paste0("c4_ins_", curto[[v]], esp[[e]], "_", fe)
    out[[nm]] <- g(v, e, fe, "contraste")
    out[[paste0(nm, "_lo")]] <- g(v, e, fe, "lo")
    out[[paste0(nm, "_hi")]] <- g(v, e, fe, "hi")
    out[[paste0(nm, "_pct")]] <- g(v, e, fe, "pct")
  }
  for (v in names(curto)) {
    out[[paste0("c4_ins_", curto[[v]], "_mde")]] <- g(v, "Principal", "ano", "mde_pct")
    out[[paste0("c4_ins_", curto[[v]], "_base")]] <- ins$base$media_pre_ext[ins$base$var == v]
    for (fe in names(.efeitos_ins)) {
      r <- ins$pre[ins$pre$var == v & ins$pre$efeitos == fe, ]
      if (nrow(r) != 1) stop("insumos: teste pré ausente: ", v, " / ", fe)
      out[[paste0("c4_ins_", curto[[v]], "_ppre_", fe)]] <- if (r$n_pre > 0) r$p_pre else -1
    }
  }
  # caminho do event study (Ext. Alta − Insignificante, 5 passos) em anos citados
  es <- function(v, fe, a) {
    r <- ins$pre[ins$pre$var == v & ins$pre$efeitos == fe, ]$es[[1]]
    x <- r$b[r$ano == a]
    if (length(x) != 1) stop("insumos: ano do event study ausente: ", v, " ", a)
    .passos * x
  }
  out$c4_ins_hosp_es_2009 <- es("tx_hosp_csap", "ano", 2009L)
  out$c4_ins_hosp_es_2016 <- es("tx_hosp_csap", "ano", 2016L)
  out$c4_ins_hosp_es_2019 <- es("tx_hosp_csap", "ano", 2019L)
  out$c4_ins_vac_es_2014 <- es("cob_vac_inf", "ano", 2014L)
  out$c4_ins_vac_es_2019 <- es("cob_vac_inf", "ano", 2019L)
  out$c4_ins_vac_es_2020 <- es("cob_vac_inf", "ano", 2020L)
  out$c4_ins_esf_es_2014 <- es("eg_cob_esf", "ano", 2014L)
  out$c4_ins_esf_es_2019 <- es("eg_cob_esf", "ano", 2019L)
  f <- ins$fam
  fp <- function(v, campo) { x <- f[[campo]][f$var == v]; if (length(x) != 1) stop("família: ", v); x }
  out$c4_ins_holm_gasto <- fp("log_saude_pc", "p_holm"); out$c4_ins_bh_gasto <- fp("log_saude_pc", "p_bh")
  out$c4_ins_holm_hosp <- fp("tx_hosp_csap", "p_holm"); out$c4_ins_holm_vac <- fp("cob_vac_inf", "p_holm")
  out$c4_ins_holm_esf <- fp("eg_cob_esf", "p_holm"); out$c4_ins_holm_med <- fp("tx_med", "p_holm")
  out$c4_ins_holm_mort <- fp("tx_mort_csap", "p_holm")
  if (any(vapply(out, function(x) length(x) != 1 || is.na(x), logical(1))))
    stop("numeros_ins: valor ausente")
  out
}

if (sys.nframe() == 0L) {
  source("R/figuras/00_util.R"); source("R/figuras/01_dados_ch4.R")
  ins <- prepara_ins(prepara_ch4())
  print(ins$tab |> dplyr::select(var, efeitos, especificacao, contraste, lo, hi, pct, mde_pct, p),
        n = 80, width = 160)
  print(ins$pre |> dplyr::select(-es)); print(ins$fam)
}
