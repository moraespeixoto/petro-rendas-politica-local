# R/figuras/14_s4_gasto.R
# O resultado do gasto em saúde do cap. 4: o que ele é e o que sobrevive.
#
#   * componentes: gasto total (log), população dos Censos (log) e gasto por
#     habitante (log) = total - população, em event study por passo de dose;
#   * duas especificações lado a lado: efeitos fixos de ano e de UF × ano;
#   * primeiro estágio: a dose prevê a queda das petro-rendas por habitante?
#   * contraste das doses extremas (Insignificante -> Ext. Alta, 5 passos), com
#     intervalo, em quatro sensibilidades: pós desde 2014, sem os tratados cujas
#     petro-rendas por habitante subiram, desvio da tendência pré-choque por dose,
#     e (só por habitante) a estimativa anual do IBGE como denominador;
#   * estimativas por categoria de dose (sem impor reta);
#   * contdid (dose contínua), como sensibilidade, no suporte dos tratados.
#
# Lê o cache do cap. 4 (prepara_ch4()) e grava o seu: saidas/cache/ch4_s4.rds.
# Uso: source(00_util); source(01_dados_ch4); source(this); s4 <- prepara_s4(prepara_ch4())

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists(".limites_petro")) source(file.path(raiz_projeto(), "R", "00_tratamento.R"))

.arquivo_cache_s4 <- .dir_cache("ch4_s4.rds")
.efeitos_s4 <- c(ano = "id_municipio + ano", uf_ano = "id_municipio + sigla_uf^ano")
.rot_efeitos <- c(ano = "Efeitos fixos de ano", uf_ano = "Efeitos fixos de UF × ano")
.anos_pos_media <- 2016:2020    # anos pós-choque das médias municipais (primeiro estágio)
.anos_pre_media <- .janela_tratamento

# termos de event study -> tibble (k, est, se), com a referência em zero
.es_tab <- function(m, ref = -1, padrao = "^event_time::(-?[0-9]+):") {
  ct <- fixest::coeftable(m)
  k <- suppressWarnings(as.integer(sub(paste0(padrao, ".*"), "\\1", rownames(ct))))
  tem <- grepl(padrao, rownames(ct))
  dplyr::bind_rows(
    tibble::tibble(k = k[tem], b = ct[tem, 1], se = ct[tem, 2]),
    tibble::tibble(k = ref, b = 0, se = 0)) |>
    dplyr::arrange(k)
}

# teste conjunto dos coeficientes pré-choque (2004-2013, sem a referência)
.wald_pre <- function(m) {
  termos <- names(stats::coef(m))
  k <- suppressWarnings(as.integer(sub("^event_time::(-?[0-9]+):.*", "\\1", termos)))
  pre <- termos[!is.na(k) & k <= 0]
  if (!length(pre)) return(NA_real_)
  w <- NULL
  invisible(utils::capture.output(w <- fixest::wald(m, keep = paste0("^\\Q", pre, "\\E$"))))
  as.numeric(w$p)
}

# 5 passos de dose em %: 100 * (exp(5 b) - 1), com o IC transformado
.contraste <- function(b, se, passos = 5) {
  tibble::tibble(est = 100 * (exp(passos * b) - 1),
                 lo  = 100 * (exp(passos * (b - 1.96 * se)) - 1),
                 hi  = 100 * (exp(passos * (b + 1.96 * se)) - 1),
                 b = b, se = se)
}

prepara_s4 <- function(dados, forcar = FALSE) {
  insumos <- c(.insumos_ch4(), unname(tools::md5sum(file.path(raiz_projeto(), "R", "figuras", "14_s4_gasto.R"))))
  if (file.exists(.arquivo_cache_s4) && !forcar) {
    out <- readRDS(.arquivo_cache_s4)
    if (identical(out$insumos, insumos)) {
      message("[14_s4] cache com os mesmos insumos, reutilizando.")
      return(out)
    }
  }
  .falta(c("fixest", "contdid"))
  message("[14_s4] estimando componentes, primeiro estágio e sensibilidades do gasto...")
  p <- dados$painel |>
    dplyr::filter(!is.na(dose_num), ano >= 2004, ano <= 2020) |>
    dplyr::mutate(t = ano - 2013L)
  amostra <- p |> dplyr::filter(!is.na(log_saude_pc))
  if (!nrow(amostra)) stop("amostra do gasto vazia")

  # ---- 1. componentes, duas especificações --------------------------------
  comp <- c(log_saude_tot = "Gasto total em saúde",
            log_pop_censo = "População (Censos)",
            log_saude_pc  = "Gasto por habitante")
  es <- list(); coefs_comp <- list(); wald <- list()
  for (y in names(comp)) for (fe in names(.efeitos_s4)) {
    f <- stats::as.formula(paste0(y, " ~ i(event_time, dose_num, ref = -1) | ", .efeitos_s4[[fe]]))
    m <- fixest::feols(f, data = amostra, cluster = ~id_municipio)
    es[[paste(y, fe)]] <- m
    coefs_comp[[paste(y, fe)]] <- .es_tab(m) |>
      dplyr::mutate(componente = comp[[y]], var = y, efeitos = fe, ano = 2013L + k,
                    est = 100 * (exp(b) - 1),
                    lo = 100 * (exp(b - 1.96 * se) - 1), hi = 100 * (exp(b + 1.96 * se) - 1))
    wald[[paste(y, fe)]] <- tibble::tibble(var = y, efeitos = fe, p_pre = .wald_pre(m))
  }
  coefs_comp <- dplyr::bind_rows(coefs_comp) |>
    dplyr::mutate(componente = factor(componente, levels = unname(comp)))
  wald <- dplyr::bind_rows(wald)

  # ---- 2. primeiro estágio --------------------------------------------------
  pf <- p |> dplyr::filter(!is.na(rendas_pc))
  fs_es <- purrr::imap_dfr(.efeitos_s4, function(fe_txt, fe) {
    m <- fixest::feols(stats::as.formula(paste0("rendas_pc ~ i(event_time, dose_num, ref = -1) | ", fe_txt)),
                       data = pf, cluster = ~id_municipio)
    .es_tab(m) |> dplyr::mutate(efeitos = fe, ano = 2013L + k,
                                lo = b - 1.96 * se, hi = b + 1.96 * se)
  })
  medias_mun <- pf |>
    dplyr::group_by(id_municipio, municipio, categoria_dose, dose_num) |>
    dplyr::summarise(pre = mean(rendas_pc[ano %in% .anos_pre_media]),
                     pos = mean(rendas_pc[ano %in% .anos_pos_media]), .groups = "drop")
  if (anyNA(medias_mun$pre) || anyNA(medias_mun$pos)) stop("primeiro estágio: município sem petro-rendas em algum ano")
  fs_lm <- stats::lm(I(pos - pre) ~ dose_num, data = medias_mun)
  fs_coef <- summary(fs_lm)$coefficients["dose_num", ]
  fs_cat <- medias_mun |>
    dplyr::group_by(categoria_dose) |>
    dplyr::summarise(n = dplyr::n(), pre = mean(pre), pos = mean(pos),
                     razao_mediana = stats::median(pos / pre), .groups = "drop")
  tratados <- medias_mun |> dplyr::filter(grau_alto(categoria_dose) %in% TRUE)
  subiram <- tratados$id_municipio[tratados$pos > tratados$pre]

  # ---- 3. contraste das doses extremas ------------------------------------
  linha <- function(y, fe, rotulo, dd = amostra, termo = "dose_num:pos2015", rhs = termo) {
    m <- fixest::feols(stats::as.formula(paste0(y, " ~ ", rhs, " | ", .efeitos_s4[[fe]])),
                       data = dd, cluster = ~id_municipio)
    .contraste(stats::coef(m)[[termo]], fixest::se(m)[[termo]]) |>
      dplyr::mutate(especificacao = rotulo, var = y, efeitos = fe, n = stats::nobs(m),
                    n_mun = dplyr::n_distinct(dd$id_municipio[!is.na(dd[[y]])]))
  }
  # desvio da tendência pré-choque por dose: tendência linear dose × t estimada
  # com dummies dose × ano só nos anos 2014+, e média dos desvios de 2015-2020
  tendencia <- function(y, fe) {
    dd <- amostra |> dplyr::mutate(ep = ifelse(ano >= 2014L, ano, 0L))
    m <- fixest::feols(stats::as.formula(paste0(y, " ~ dose_num:t + i(ep, dose_num, ref = 0) | ",
                                                .efeitos_s4[[fe]])), data = dd, cluster = ~id_municipio)
    nm <- grep("^ep::20(1[5-9]|20):dose_num$", names(stats::coef(m)), value = TRUE)
    if (length(nm) != 6L) stop("desvio da tendência: anos pós esperados 2015-2020")
    w <- rep(1 / length(nm), length(nm))
    b <- sum(stats::coef(m)[nm] * w); se <- sqrt(drop(t(w) %*% stats::vcov(m)[nm, nm] %*% w))
    .contraste(b, se) |>
      dplyr::mutate(especificacao = "Desvio da tendência pré-choque por dose", var = y, efeitos = fe,
                    n = stats::nobs(m), n_mun = dplyr::n_distinct(dd$id_municipio[!is.na(dd[[y]])]),
                    tendencia_pre = stats::coef(m)[["dose_num:t"]])
  }
  contr <- list()
  for (y in c("log_saude_tot", "log_saude_pc")) for (fe in names(.efeitos_s4)) {
    contr[[length(contr) + 1]] <- linha(y, fe, "Principal: pós-choque desde 2015")
    contr[[length(contr) + 1]] <- linha(y, fe, "Pós-choque desde 2014", termo = "dose_num:post2014")
    contr[[length(contr) + 1]] <- linha(y, fe, "Sem os tratados com petro-rendas em alta",
                                        dd = amostra |> dplyr::filter(!id_municipio %in% subiram))
    contr[[length(contr) + 1]] <- tendencia(y, fe)
  }
  for (fe in names(.efeitos_s4))
    contr[[length(contr) + 1]] <- linha("log_saude_pc_proj", fe,
                                        "Denominador: estimativa anual do IBGE",
                                        dd = amostra |> dplyr::filter(!is.na(log_saude_pc_proj)))
  contraste <- dplyr::bind_rows(contr)

  # ---- 4. por categoria de dose -------------------------------------------
  categorias <- purrr::map_dfr(c("log_saude_tot", "log_saude_pc"), function(y) {
    purrr::imap_dfr(.efeitos_s4, function(fe_txt, fe) {
      m <- fixest::feols(stats::as.formula(paste0(
        y, " ~ i(categoria_dose, pos2015, ref = 'Insignificante') | ", fe_txt)),
        data = amostra, cluster = ~id_municipio)
      ct <- fixest::coeftable(m)
      cat_ <- sub("^categoria_dose::(.*):pos2015$", "\\1", rownames(ct))
      dplyr::bind_rows(tibble::tibble(categoria = "Insignificante", b = 0, se = 0),
                       tibble::tibble(categoria = cat_, b = ct[, 1], se = ct[, 2])) |>
        dplyr::mutate(var = y, efeitos = fe, est = 100 * (exp(b) - 1),
                      lo = 100 * (exp(b - 1.96 * se) - 1), hi = 100 * (exp(b + 1.96 * se) - 1))
    })
  }) |>
    dplyr::mutate(categoria = factor(categoria, levels = levels(amostra$categoria_dose)))
  n_cat <- amostra |> dplyr::distinct(id_municipio, categoria_dose) |> dplyr::count(categoria_dose)

  # ---- 5. contdid (dose contínua), sensibilidade --------------------------
  # Painel balanceado 2004-2020; tratados = dependência >= 1% (limite inferior
  # da escala), choque em 2015; comparação = dependência < 1% (never treated).
  # Pressuposto: tendências paralelas fortes (o efeito em cada dose é o que os
  # municípios com outras doses teriam tido com ela). A curva só se lê no
  # suporte dos tratados.
  pc <- amostra |>
    dplyr::filter(!is.na(log_saude_tot), !is.na(dep_bonanca)) |>
    dplyr::group_by(id_municipio) |>
    dplyr::filter(dplyr::n() == length(2004:2020)) |>
    dplyr::ungroup() |>
    dplyr::mutate(id_num = as.integer(id_municipio),
                  g = dplyr::if_else(dep_bonanca >= .limites_petro[1], 2015L, 0L))
  set.seed(42)
  cd <- suppressWarnings(contdid::cont_did(
    yname = "log_saude_tot", dname = "dep_bonanca", gname = "g", tname = "ano",
    idname = "id_num", data = as.data.frame(pc), target_parameter = "level",
    aggregation = "dose", treatment_type = "continuous", dose_est_method = "parametric",
    control_group = "nevertreated", allow_unbalanced_panel = FALSE, biters = 200,
    print_details = FALSE))
  doses_trat <- pc$dep_bonanca[pc$g > 0 & pc$ano == 2004L]
  curva <- tibble::tibble(dose = cd$dose, att = cd$att.d, se = cd$att.d_se) |>
    dplyr::filter(is.finite(dose), is.finite(att), is.finite(se),
                  dose >= min(doses_trat), dose <= max(doses_trat))
  contdid_res <- list(curva = curva, att = cd$overall_att, att_se = cd$overall_att_se,
                      acrt = cd$overall_acrt, acrt_se = cd$overall_acrt_se,
                      n_mun = dplyr::n_distinct(pc$id_municipio),
                      n_trat = length(doses_trat),
                      dose_p90 = stats::quantile(doses_trat, 0.9, names = FALSE),
                      n_trat_total = sum(amostra$dep_bonanca[amostra$ano == 2013L] >= .limites_petro[1], na.rm = TRUE))

  # Sensibilidade da forma da curva ao grau do polinômio: o ATT(d) em
  # três doses dos tratados (percentis 25, 50 e 90), com graus 1, 2 e 3 (o 3 é o
  # padrão do contdid e o da figura).
  doses_ref <- stats::quantile(doses_trat, c(.25, .5, .9), names = FALSE)
  graus <- purrr::map_dfr(1:3, function(gr) {
    set.seed(42)
    cg <- suppressWarnings(contdid::cont_did(
      yname = "log_saude_tot", dname = "dep_bonanca", gname = "g", tname = "ano",
      idname = "id_num", data = as.data.frame(pc), target_parameter = "level",
      aggregation = "dose", treatment_type = "continuous", dose_est_method = "parametric",
      degree = gr, control_group = "nevertreated", allow_unbalanced_panel = FALSE,
      biters = 200, print_details = FALSE))
    i <- vapply(doses_ref, function(x) which.min(abs(cg$dose - x)), integer(1))
    tibble::tibble(grau = gr, percentil = c(25L, 50L, 90L), dose = doses_ref,
                   att = unname(100 * (exp(cg$att.d[i]) - 1)), se = unname(100 * cg$att.d_se[i]))
  })
  contdid_res$graus <- graus

  # erro da estimativa anual do IBGE frente aos Censos, por categoria de dose (2020)
  erro_proj <- p |>
    dplyr::filter(ano == 2020L, !is.na(pop_censo), populacao > 0) |>
    dplyr::group_by(categoria_dose) |>
    dplyr::summarise(erro_mediano = 100 * stats::median(populacao / pop_censo - 1), .groups = "drop")

  # Validação do registro (regra em 01_dados_ch4.R) e forma funcional: o contraste do gasto por habitante sob outras regras de limpeza e em
  # nível. A regra principal é a de dados$regra_saude; as demais são sensibilidade.
  rg <- dados$regra_saude
  valida <- function(rr, rm) dplyr::if_else(!is.na(p$razao_receita),
    p$razao_receita >= rr[1] & p$razao_receita <= rr[2],
    p$razao_mediana >= rm[1] & p$razao_mediana <= rm[2])
  p_reg <- p |> dplyr::mutate(
    y_bruto   = log_saude_pc_bruto,
    y_estrita = dplyr::if_else(valida(c(0.10, 0.50), c(1/2, 2)) %in% TRUE, log_saude_pc_bruto, NA_real_),
    y_mediana = dplyr::if_else(razao_mediana >= rg$razao_mediana[1] & razao_mediana <= rg$razao_mediana[2],
                               log_saude_pc_bruto, NA_real_))
  q <- stats::quantile(p_reg$saude_pc, c(.01, .99), na.rm = TRUE)
  p_reg <- p_reg |> dplyr::mutate(nivel_w = pmin(pmax(saude_pc, q[1]), q[2]))
  base_nivel <- mean(p_reg$saude_pc[p_reg$dose_num == 5 & p_reg$ano %in% 2009:2013], na.rm = TRUE)
  variantes <- tibble::tribble(
    ~chave,     ~y,             ~rotulo,                                                         ~escala,
    "principal","log_saude_pc", "Log, regra principal (saúde entre 5% e 60% da receita)",      "log",
    "bruto",    "y_bruto",      "Log, sem validação do registro",                               "log",
    "estrita",  "y_estrita",    "Log, regra estrita (10% a 50% da receita)",                    "log",
    "mediana",  "y_mediana",    "Log, razão à mediana do município (1/5 a 5 vezes)",            "log",
    "nivel",    "saude_pc",     "Nível (R$ de jan/2023 por habitante), regra principal",        "nivel",
    "nivel_w",  "nivel_w",      "Nível winsorizado a 1% e 99%, regra principal",                "nivel")
  registro <- purrr::pmap_dfr(variantes, function(chave, y, rotulo, escala) {
    dd <- p_reg |> dplyr::filter(!is.na(.data[[y]]))
    m <- fixest::feols(stats::as.formula(paste(y, "~ dose_num:pos2015 | id_municipio + ano")),
                       data = dd, cluster = ~id_municipio)
    b <- stats::coef(m)[["dose_num:pos2015"]]; se <- sqrt(stats::vcov(m)[1, 1])
    r <- if (escala == "log") .contraste(b, se) else
      tibble::tibble(est = 100 * 5 * b / base_nivel, lo = 100 * 5 * (b - 1.96 * se) / base_nivel,
                     hi = 100 * 5 * (b + 1.96 * se) / base_nivel, b = b, se = se)
    dplyr::mutate(r, chave = chave, rotulo = rotulo, escala = escala, n = stats::nobs(m),
                  reais = if (escala == "nivel") 5 * b else NA_real_)
  })
  # Saúde contra o resto do orçamento: receita (série S3, conceito
  # homogêneo), despesa total e gasto em saúde, em log, e a participação da saúde
  # na despesa, em pontos percentuais; amostra comum às quatro, 2005-2020 (a
  # receita S3 começa em 2005).
  p_rub <- p |>
    dplyr::filter(ano >= 2005L, !is.na(despesa_r), !is.na(saude_r), receita_r > 0) |>
    dplyr::mutate(l_rec = log(receita_r), l_desp = log(despesa_r), l_sau = log(saude_r),
                  part = 100 * saude_r / despesa_r)
  rub_vars <- c(l_rec = "log", l_desp = "log", l_sau = "log", part = "pp")
  rubricas <- purrr::map_dfr(names(rub_vars), function(y) purrr::map_dfr(names(.efeitos_s4), function(fe) {
    m <- fixest::feols(stats::as.formula(paste(y, "~ dose_num:pos2015 |", .efeitos_s4[[fe]])),
                       data = p_rub, cluster = ~id_municipio)
    b <- stats::coef(m)[["dose_num:pos2015"]]; se <- sqrt(stats::vcov(m)[1, 1])
    r <- if (rub_vars[[y]] == "log") .contraste(b, se) else
      tibble::tibble(est = 5 * b, lo = 5 * (b - 1.96 * se), hi = 5 * (b + 1.96 * se), b = b, se = se)
    dplyr::mutate(r, var = y, efeitos = fe, n = stats::nobs(m))
  }))
  rub_extra <- list(part_base = mean(p_rub$part[p_rub$dose_num == 5 & p_rub$ano %in% 2009:2013]),
                    desp_fora = sum(p$ano >= 2005L & !is.na(p$razao_desp_rec) & is.na(p$despesa_r)),
                    n = nrow(p_rub))

  invalidos <- p |> dplyr::filter(saude_valido %in% FALSE) |>
    dplyr::summarise(n = dplyr::n(), n_mun = dplyr::n_distinct(id_municipio),
                     n_dose_alta = sum(grau_alto(categoria_dose) %in% TRUE), n_pos = sum(pos2015 == 1L),
                     n_sem_receita = sum(is.na(razao_receita)))

  out <- list(coefs_comp = coefs_comp, erro_proj = erro_proj, wald = wald, fs_es = fs_es, fs_coef = fs_coef,
              fs_cat = fs_cat, medias_mun = medias_mun, subiram = subiram,
              n_tratados = nrow(tratados), contraste = contraste,
              categorias = categorias, n_cat = n_cat, contdid = contdid_res,
              n_amostra = nrow(amostra), n_mun = dplyr::n_distinct(amostra$id_municipio),
              anos = range(amostra$ano), registro = registro, invalidos = invalidos,
              base_nivel = base_nivel, rubricas = rubricas, rub_extra = rub_extra,
              insumos = insumos)
  saveRDS(out, .arquivo_cache_s4)
  out
}

# ---------------------------------------------------------------------------
# Figuras
# ---------------------------------------------------------------------------
.cores_fe <- c(ano = "#0c3547", uf_ano = "#D55E00")
.formas_fe <- c(ano = 21, uf_ano = 24)

faz_fig_gasto_componentes <- function(s4, salvar = FALSE) {
  d <- s4$coefs_comp |>
    dplyr::mutate(x = ano + ifelse(efeitos == "ano", -0.15, 0.15))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = est, colour = efeitos)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = 2014.5, linetype = "dashed", colour = "grey60", linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.45) +
    ggplot2::geom_point(ggplot2::aes(shape = efeitos, fill = efeitos), size = 1.8, colour = "white", stroke = 0.3) +
    ggplot2::scale_colour_manual(values = .cores_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_fill_manual(values = .cores_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_shape_manual(values = .formas_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::facet_wrap(~componente, ncol = 1, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = seq(2004, 2020, 2)) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 1)) +
    labs_fig(x = "Ano", y = "Diferença por passo de dose (%), relativa a 2012") +
    tema_fig(base_size = 9.5) +
    ggplot2::theme(legend.position = "top")
  if (salvar) salva_fig(p, "fig-gasto-componentes", width = 6.1, height = 6.6)
  p
}

faz_fig_primeiro_estagio <- function(s4, salvar = FALSE) {
  d <- s4$fs_es |> dplyr::mutate(x = ano + ifelse(efeitos == "ano", -0.15, 0.15))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = b, colour = efeitos)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.35) +
    ggplot2::geom_vline(xintercept = 2014.5, linetype = "dashed", colour = "grey60", linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.45) +
    ggplot2::geom_point(ggplot2::aes(shape = efeitos, fill = efeitos), size = 1.9, colour = "white", stroke = 0.3) +
    ggplot2::scale_colour_manual(values = .cores_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_fill_manual(values = .cores_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_shape_manual(values = .formas_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_x_continuous(breaks = seq(2005, 2020, 3)) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 0)) +
    labs_fig(x = "Ano", y = "R$ por habitante por passo de dose,\nrelativo a 2012") +
    tema_fig(base_size = 10) +
    ggplot2::theme(legend.position = "top")
  if (salvar) salva_fig(p, "fig-primeiro-estagio", width = 6.1, height = 3.8)
  p
}

faz_fig_gasto_categorias <- function(s4, salvar = FALSE) {
  rot <- c(log_saude_tot = "Gasto total em saúde", log_saude_pc = "Gasto por habitante")
  d <- s4$categorias |>
    dplyr::mutate(painel = factor(rot[var], levels = unname(rot)),
                  x = as.integer(categoria) + ifelse(efeitos == "ano", -0.12, 0.12))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = est, colour = efeitos)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.35) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0, linewidth = 0.45) +
    ggplot2::geom_point(ggplot2::aes(shape = efeitos, fill = efeitos), size = 2, colour = "white", stroke = 0.3) +
    ggplot2::scale_colour_manual(values = .cores_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_fill_manual(values = .cores_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_shape_manual(values = .formas_fe, labels = .rot_efeitos, name = NULL) +
    ggplot2::scale_x_continuous(breaks = 1:6, labels = c("Insig.", "Indep.", "Baixa", "Moder.", "Alta", "Ext. Alta")) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 0)) +
    ggplot2::facet_wrap(~painel, ncol = 2) +
    labs_fig(x = "Categoria de dose", y = "Diferença pós-2015 relativa a Insignificante (%)") +
    tema_fig(base_size = 9.5) +
    ggplot2::theme(legend.position = "top")
  if (salvar) salva_fig(p, "fig-sintese-doses", width = 7.0, height = 4.0)
  p
}

faz_fig_contdid <- function(s4, salvar = FALSE) {
  d <- s4$contdid$curva |>
    dplyr::mutate(est = 100 * (exp(att) - 1), lo = 100 * (exp(att - 1.96 * se) - 1),
                  hi = 100 * (exp(att + 1.96 * se) - 1))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = dose, y = est)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.35) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = "#0c3547", alpha = 0.15) +
    ggplot2::geom_line(colour = "#0c3547", linewidth = 0.8) +
    ggplot2::scale_x_log10(labels = function(x) fmt_num(x, 0)) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 0)) +
    labs_fig(x = "Petro-rendas na receita, 2009–2013 (%, escala log)",
             y = "ATT(d), gasto total em saúde (%)") +
    tema_fig(base_size = 10)
  if (salvar) salva_fig(p, "apx-contdid", width = 6.1, height = 4.0)
  p
}

# Tabela do contraste das doses extremas (Insignificante -> Ext. Alta)
tabela_contraste <- function(s4) {
  fmt_c <- function(e, l, h) sprintf("%s [%s; %s]", fmt_num(e, 1), fmt_num(l, 1), fmt_num(h, 1))
  ordem <- c("Principal: pós-choque desde 2015", "Pós-choque desde 2014",
             "Sem os tratados com petro-rendas em alta",
             "Desvio da tendência pré-choque por dose", "Denominador: estimativa anual do IBGE")
  s4$contraste |>
    dplyr::mutate(var = ifelse(var == "log_saude_pc_proj", "log_saude_pc", var),
                  col = paste(var, efeitos), cel = fmt_c(est, lo, hi)) |>
    dplyr::select(especificacao, col, cel) |>
    tidyr::pivot_wider(names_from = col, values_from = cel) |>
    dplyr::mutate(especificacao = factor(especificacao, levels = ordem)) |>
    dplyr::arrange(especificacao) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), \(x) ifelse(is.na(x), "—", as.character(x)))) |>
    dplyr::select(especificacao, `log_saude_tot ano`, `log_saude_tot uf_ano`,
                  `log_saude_pc ano`, `log_saude_pc uf_ano`)
}

# Números do cap. 4 que a prosa lê (nomes estáveis; o registro os confere)
# Objetos que conferem as frases sobre a forma do efeito. Gravados fora do git, em DADOS/objetos/.
grava_objetos_pa <- function(s4) {
  dir <- file.path(raiz_projeto(), "DADOS", "objetos")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  cat_ <- as.data.frame(lapply(s4$categorias, unname))
  for (v in unique(cat_$var)) for (e in unique(cat_$efeitos)) {
    d <- cat_[cat_$var == v & cat_$efeitos == e, ]
    # as linhas vêm na ordem da escala; a coluna é a posição, conferida contra os níveis
    stopifnot(nrow(d) == 6, identical(as.character(d$categoria), levels(cat_$categoria)))
    utils::write.csv(data.frame(posicao = seq_len(nrow(d)), est = d$est),
                     file.path(dir, sprintf("ch4_categorias_%s_%s.csv", v, e)), row.names = FALSE)
  }
  cv <- as.data.frame(s4$contdid$curva)
  stopifnot(nrow(cv) >= 3)
  utils::write.csv(data.frame(dose = cv$dose, att = cv$att),
                   file.path(dir, "ch4_contdid_curva.csv"), row.names = FALSE)
  invisible(dir)
}

numeros_cap4 <- function(s4) {
  ct <- function(esp, v, fe, campo = "est") {
    r <- s4$contraste[s4$contraste$especificacao == esp & s4$contraste$var == v &
                        s4$contraste$efeitos == fe, ]
    if (nrow(r) != 1) stop("contraste ausente: ", esp, " / ", v, " / ", fe)
    r[[campo]]
  }
  es <- function(v, fe, a, campo = "est") {
    r <- s4$coefs_comp[s4$coefs_comp$var == v & s4$coefs_comp$efeitos == fe & s4$coefs_comp$ano == a, ]
    if (nrow(r) != 1) stop("event study ausente: ", v, " / ", fe, " / ", a)
    unname(r[[campo]])
  }
  wp <- function(v, fe) s4$wald$p_pre[s4$wald$var == v & s4$wald$efeitos == fe]
  fc <- function(cat, campo) s4$fs_cat[[campo]][s4$fs_cat$categoria_dose == cat]
  P <- "Principal: pós-choque desde 2015"
  out <- list(
    c4_n_mun = s4$n_mun, c4_ano_ini = s4$anos[1], c4_ano_fim = s4$anos[2],
    c4_tot_ano = ct(P, "log_saude_tot", "ano"), c4_tot_ano_lo = ct(P, "log_saude_tot", "ano", "lo"),
    c4_tot_ano_hi = ct(P, "log_saude_tot", "ano", "hi"),
    c4_tot_uf = ct(P, "log_saude_tot", "uf_ano"), c4_tot_uf_lo = ct(P, "log_saude_tot", "uf_ano", "lo"),
    c4_tot_uf_hi = ct(P, "log_saude_tot", "uf_ano", "hi"),
    c4_pc_ano = ct(P, "log_saude_pc", "ano"), c4_pc_ano_lo = ct(P, "log_saude_pc", "ano", "lo"),
    c4_pc_ano_hi = ct(P, "log_saude_pc", "ano", "hi"),
    c4_pc_uf = ct(P, "log_saude_pc", "uf_ano"), c4_pc_uf_lo = ct(P, "log_saude_pc", "uf_ano", "lo"),
    c4_pc_uf_hi = ct(P, "log_saude_pc", "uf_ano", "hi"),
    c4_pc_proj_ano = ct("Denominador: estimativa anual do IBGE", "log_saude_pc_proj", "ano"),
    c4_pc_ano_b = ct(P, "log_saude_pc", "ano", "b"), c4_pc_ano_se = ct(P, "log_saude_pc", "ano", "se"),
    c4_tot_ano_b = ct(P, "log_saude_tot", "ano", "b"), c4_tot_ano_se = ct(P, "log_saude_tot", "ano", "se"),
    c4_tend_tot_ano = ct("Desvio da tendência pré-choque por dose", "log_saude_tot", "ano"),
    c4_tend_tot_ano_lo = ct("Desvio da tendência pré-choque por dose", "log_saude_tot", "ano", "lo"),
    c4_tend_tot_ano_hi = ct("Desvio da tendência pré-choque por dose", "log_saude_tot", "ano", "hi"),
    c4_tend_tot_uf = ct("Desvio da tendência pré-choque por dose", "log_saude_tot", "uf_ano"),
    c4_tend_tot_uf_lo = ct("Desvio da tendência pré-choque por dose", "log_saude_tot", "uf_ano", "lo"),
    c4_tend_tot_uf_hi = ct("Desvio da tendência pré-choque por dose", "log_saude_tot", "uf_ano", "hi"),
    c4_sem_tot_ano = ct("Sem os tratados com petro-rendas em alta", "log_saude_tot", "ano"),
    c4_sem_tot_ano_lo = ct("Sem os tratados com petro-rendas em alta", "log_saude_tot", "ano", "lo"),
    c4_sem_tot_ano_hi = ct("Sem os tratados com petro-rendas em alta", "log_saude_tot", "ano", "hi"),
    c4_sem_tot_uf = ct("Sem os tratados com petro-rendas em alta", "log_saude_tot", "uf_ano"),
    c4_sem_tot_uf_lo = ct("Sem os tratados com petro-rendas em alta", "log_saude_tot", "uf_ano", "lo"),
    c4_sem_tot_uf_hi = ct("Sem os tratados com petro-rendas em alta", "log_saude_tot", "uf_ano", "hi"),
    c4_pop_2004 = es("log_pop_censo", "ano", 2004L), c4_pop_2020 = es("log_pop_censo", "ano", 2020L),
    c4_tot_2004 = es("log_saude_tot", "ano", 2004L),
    c4_wald_tot_ano = wp("log_saude_tot", "ano"), c4_wald_pc_ano = wp("log_saude_pc", "ano"),
    c4_wald_tot_uf = wp("log_saude_tot", "uf_ano"), c4_wald_pc_uf = wp("log_saude_pc", "uf_ano"),
    c4_fs_passo = unname(s4$fs_coef["Estimate"]), c4_fs_passo_se = unname(s4$fs_coef["Std. Error"]),
    c4_fs_ext_pre = fc("Ext. Alta", "pre"), c4_fs_ext_pos = fc("Ext. Alta", "pos"),
    c4_fs_alta_pre = fc("Alta", "pre"), c4_fs_alta_pos = fc("Alta", "pos"),
    c4_fs_ext_razao = fc("Ext. Alta", "razao_mediana"), c4_fs_alta_razao = fc("Alta", "razao_mediana"),
    c4_tratados = s4$n_tratados, c4_subiram = length(s4$subiram),
    c4_cd_att = 100 * (exp(s4$contdid$att) - 1), c4_cd_att_se = 100 * s4$contdid$att_se,
    c4_cd_acrt = 100 * s4$contdid$acrt, c4_cd_acrt_se = 100 * s4$contdid$acrt_se,
    c4_cd_n_mun = s4$contdid$n_mun, c4_cd_n_trat = s4$contdid$n_trat,
    c4_cd_n_trat_total = s4$contdid$n_trat_total)
  gg <- s4$contdid$graus
  for (i in seq_len(nrow(gg))) {
    out[[sprintf("c4_cd_g%d_p%d", gg$grau[i], gg$percentil[i])]] <- gg$att[i]
    out[[sprintf("c4_cd_g%d_p%d_se", gg$grau[i], gg$percentil[i])]] <- gg$se[i]
  }
  for (pc in c(25L, 50L, 90L)) out[[sprintf("c4_cd_dose_p%d", pc)]] <- gg$dose[gg$grau == 3L & gg$percentil == pc]
  rv <- function(k, col = "est") unname(s4$registro[[col]][s4$registro$chave == k])
  for (k in s4$registro$chave) for (col in c("est", "lo", "hi"))
    out[[paste0("c4_reg_", k, if (col == "est") "" else paste0("_", col))]] <- rv(k, col)
  out$c4_reg_nivel_reais <- rv("nivel", "reais"); out$c4_reg_nivel_w_reais <- rv("nivel_w", "reais")
  out$c4_reg_base_nivel <- s4$base_nivel
  rb <- s4$rubricas
  for (i in seq_len(nrow(rb))) for (col in c("est", "lo", "hi"))
    out[[paste0("c4_rub_", sub("^l_", "", rb$var[i]), "_", rb$efeitos[i], if (col == "est") "" else paste0("_", col))]] <- rb[[col]][i]
  out$c4_rub_part_base <- s4$rub_extra$part_base; out$c4_rub_desp_fora <- s4$rub_extra$desp_fora
  for (k in names(s4$invalidos)) out[[paste0("c4_inval_", k)]] <- s4$invalidos[[k]]
  ep <- function(cat) s4$erro_proj$erro_mediano[s4$erro_proj$categoria_dose == cat]
  out$c4_proj_erro_insig <- ep("Insignificante"); out$c4_proj_erro_ext <- ep("Ext. Alta")
  out$c4_proj_erro_alta <- ep("Alta")
  fs <- s4$fs_es
  fsv <- function(fe, a) unname(fs$b[fs$efeitos == fe & fs$ano == a])
  out$c4_fs_es_2016 <- fsv("ano", 2016L); out$c4_fs_es_2017 <- fsv("ano", 2017L)
  out$c4_fs_es_2008 <- fsv("ano", 2008L); out$c4_fs_es_2005 <- fsv("ano", 2005L)
  if (any(vapply(out, function(x) length(x) != 1 || is.na(x), logical(1))))
    stop("numeros_cap4: valor ausente em ", paste(names(out)[vapply(out, function(x) length(x) != 1 || is.na(x), logical(1))], collapse = ", "))
  out
}

if (sys.nframe() == 0L) {
  source(file.path("R", "figuras", "01_dados_ch4.R"))
  s4 <- prepara_s4(prepara_ch4(), forcar = TRUE)
  print(as.data.frame(s4$contraste[, c("especificacao", "var", "efeitos", "est", "lo", "hi", "n_mun")]), digits = 3)
  print(s4$wald); print(s4$fs_coef); print(s4$fs_cat)
  str(numeros_cap4(s4))
}
