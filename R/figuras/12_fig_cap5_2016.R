# R/figuras/12_fig_cap5_2016.R
# Cap. 5 — a eleição de 2016: reeleição, gasto em saúde e gasto em educação.
#
# Substitui três imagens sem código (Imagens/cap_5_grafico_3.png, _4.png e _5.png;
# F16 da correção 2). Decisões:
#   * amostra do modelo: prefeitos que concorreram à reeleição em 2016 (situação
#     1 venceu, 2 perdeu, de bd_reeleicao via DADOS/banco_modelo.Rda);
#   * gasto do mandato: média de 2013 a 2016, em R$ de jan/2023 (R/deflator_ipca.R),
#     da despesa municipal na função Saúde por habitante e da despesa na função
#     Educação por aluno da rede municipal (DADOS/banco_relatorio.Rda, FINBRA/SICONFI);
#     anos com registro ausente ou zero ficam fora da média; exige 2 dos 4 anos;
#   * os dois gastos entram em log; a razão de chances é lida para um gasto 10%
#     maior, e a diferença saúde × educação é estimada (razão das duas razões de
#     chances, IC 95% pela covariância do modelo);
#   * controles do modelo de vencer do cap. 5 (07_fig_cap5.R): população, IDHM,
#     Gini, NEP da eleição anterior e gênero, com efeito aleatório de UF;
#   * os gastos são do mesmo mandato em que o prefeito concorre: o modelo descreve
#     associação, não efeito do gasto sobre o voto.
#
# Uso: source(00_util); source(this); prepara_ch5_2016()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists("deflator_ipca")) source(file.path(raiz_projeto(), "R", "deflator_ipca.R"))

.arquivo_cache_ch5_2016 <- .dir_cache("ch5_2016.rds")
.passo_gasto <- 1.10   # leitura da razão de chances: gasto 10% maior

.regiao_ibge <- c(`1` = "Norte", `2` = "Nordeste", `3` = "Sudeste", `4` = "Sul", `5` = "Centro-Oeste")
.faixas_pop <- c(0, 5e3, 10e3, 20e3, 50e3, 100e3, Inf)
.rotulos_pop <- c("Até 5 mil", "5 a 10 mil", "10 a 20 mil", "20 a 50 mil",
                  "50 a 100 mil", "Mais de 100 mil")
.situacoes <- c(`1` = "Reeleito", `2` = "Não reeleito", `3` = "Não tentou", `4` = "Impedido")

prepara_ch5_2016 <- function(forcar = FALSE) {
  insumos <- .insumos_tratamento("DADOS/banco_modelo.Rda", "DADOS/banco_relatorio.Rda",
                                 "R/figuras/12_fig_cap5_2016.R")
  if (file.exists(.arquivo_cache_ch5_2016) && !forcar) {
    out <- readRDS(.arquivo_cache_ch5_2016)
    if (identical(out$insumos, insumos)) return(out)
  }
  .falta(c("lme4"))
  raiz <- raiz_projeto()
  load(file.path(raiz, "DADOS", "banco_modelo.Rda"))
  load(file.path(raiz, "DADOS", "banco_relatorio.Rda"))

  # gasto anual por município, 2013–2016, em R$ de jan/2023
  gasto_ano <- banco_relatorio |>
    dplyr::ungroup() |>
    dplyr::filter(ano %in% 2013:2016) |>
    dplyr::transmute(id_municipio = as.numeric(id_municipio), ano = as.integer(ano),
                     saude = as.numeric(saude), educacao = as.numeric(educacao),
                     matriculas = as.numeric(matriculas), pop_ano = as.numeric(populacao)) |>
    dplyr::left_join(deflator_ipca, by = "ano") |>
    dplyr::mutate(
      saude_pc = dplyr::if_else(saude > 0 & pop_ano > 0, saude * fator_ipca / pop_ano, NA_real_),
      educ_aluno = dplyr::if_else(educacao > 0 & matriculas > 0,
                                  educacao * fator_ipca / matriculas, NA_real_))
  if (anyDuplicated(gasto_ano[c("id_municipio", "ano")]))
    stop("banco_relatorio: (id_municipio, ano) duplicado", call. = FALSE)

  gasto_mandato <- gasto_ano |>
    dplyr::group_by(id_municipio) |>
    dplyr::summarise(n_saude = sum(!is.na(saude_pc)), n_educ = sum(!is.na(educ_aluno)),
                     saude_pc = mean(saude_pc, na.rm = TRUE),
                     educ_aluno = mean(educ_aluno, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(saude_pc = dplyr::if_else(n_saude >= 2, saude_pc, NA_real_),
                  educ_aluno = dplyr::if_else(n_educ >= 2, educ_aluno, NA_real_))

  m16 <- banco_modelo |>
    dplyr::filter(ano_eleicao == 2016, situacao_candidato %in% 1:4) |>
    dplyr::mutate(situacao = factor(.situacoes[as.character(situacao_candidato)],
                                    levels = .situacoes),
                  regiao = .regiao_ibge[substr(format(id_municipio, scientific = FALSE), 1, 1)],
                  faixa_pop = cut(populacao, .faixas_pop, labels = .rotulos_pop, right = FALSE)) |>
    dplyr::left_join(gasto_mandato, by = "id_municipio")
  if (anyDuplicated(m16$id_municipio)) stop("2016: município duplicado", call. = FALSE)

  # descritivas
  taxa_regiao_porte <- m16 |>
    dplyr::filter(concorreu == 1, !is.na(faixa_pop)) |>
    dplyr::group_by(regiao, faixa_pop) |>
    dplyr::summarise(taxa = 100 * mean(reeleito), n = dplyr::n(), .groups = "drop")
  taxa_porte <- m16 |>
    dplyr::filter(concorreu == 1, !is.na(faixa_pop)) |>
    dplyr::group_by(faixa_pop) |>
    dplyr::summarise(taxa = 100 * mean(reeleito), n = dplyr::n(), .groups = "drop")
  gasto_situacao <- gasto_ano |>
    dplyr::inner_join(dplyr::select(m16, id_municipio, situacao), by = "id_municipio") |>
    dplyr::group_by(situacao, ano) |>
    dplyr::summarise(saude_pc = stats::median(saude_pc, na.rm = TRUE),
                     educ_aluno = stats::median(educ_aluno, na.rm = TRUE),
                     n = dplyr::n(), .groups = "drop")
  # taxa de vitória entre os que concorreram, por eleição (todo o banco)
  vitoria_ciclo <- banco_modelo |>
    dplyr::filter(concorreu == 1) |>
    dplyr::group_by(ano_eleicao) |>
    dplyr::summarise(concorreram = dplyr::n(), reeleitos = sum(reeleito),
                     taxa = 100 * reeleitos / concorreram, .groups = "drop")

  # modelo: entre os que concorreram em 2016
  dm <- m16 |>
    dplyr::filter(concorreu == 1, DS_GENERO %in% c("MASCULINO", "FEMININO"),
                  !is.na(saude_pc), !is.na(educ_aluno)) |>
    dplyr::mutate(log_saude_pc = log(saude_pc), log_educ_aluno = log(educ_aluno))
  modelo_2016 <- lme4::glmer(
    reeleito ~ log_saude_pc + log_educ_aluno + log(populacao) + idhm_e_10 + Iidhm_r_10 +
      gini_10 + Nep_PREFEITO_ant + Nep_VEREADOR_ant + DS_GENERO + (1 | uf),
    data = dm, family = stats::binomial(link = "logit"),
    control = lme4::glmerControl(optimizer = "bobyqa"))

  out <- list(modelo = modelo_2016, n_modelo = as.integer(stats::nobs(modelo_2016)),
              n_concorreram = sum(m16$concorreu == 1),
              taxa_regiao_porte = taxa_regiao_porte, taxa_porte = taxa_porte,
              gasto_situacao = gasto_situacao, vitoria_ciclo = vitoria_ciclo,
              cor_gastos = stats::cor(dm$log_saude_pc, dm$log_educ_aluno),
              insumos = insumos)
  saveRDS(out, .arquivo_cache_ch5_2016)
  out
}

# OR para um gasto 10% maior (termo em log) e a razão saúde/educação, IC 95% Wald
numeros_cap5_2016 <- function(dados = NULL) {
  if (is.null(dados)) dados <- prepara_ch5_2016()
  m <- dados$modelo
  b <- lme4::fixef(m); V <- as.matrix(stats::vcov(m)); k <- log(.passo_gasto)
  or_k <- function(est, se) c(exp(k * est), exp(k * (est - 1.96 * se)), exp(k * (est + 1.96 * se)))
  termo <- function(t) { if (!t %in% names(b)) stop("termo ausente: ", t, call. = FALSE)
                         or_k(b[[t]], sqrt(V[t, t])) }
  s <- termo("log_saude_pc"); e <- termo("log_educ_aluno")
  dif <- or_k(b[["log_saude_pc"]] - b[["log_educ_aluno"]],
              sqrt(V["log_saude_pc", "log_saude_pc"] + V["log_educ_aluno", "log_educ_aluno"] -
                     2 * V["log_saude_pc", "log_educ_aluno"]))
  pop <- exp(c(b[["log(populacao)"]], b[["log(populacao)"]] + c(-1.96, 1.96) * sqrt(V["log(populacao)", "log(populacao)"])))
  gen <- exp(c(b[["DS_GENEROMASCULINO"]], b[["DS_GENEROMASCULINO"]] + c(-1.96, 1.96) * sqrt(V["DS_GENEROMASCULINO", "DS_GENEROMASCULINO"])))
  vc <- dados$vitoria_ciclo
  med <- stats::median(stats::model.frame(m)$log_saude_pc |> exp())
  list(r2016_saude_or = s[1], r2016_saude_ic = s[2:3],
       r2016_educ_or = e[1], r2016_educ_ic = e[2:3],
       r2016_dif_or = dif[1], r2016_dif_ic = dif[2:3],
       r2016_pop_or = pop[1], r2016_pop_ic = pop[2:3],
       r2016_genero_or = gen[1], r2016_genero_ic = gen[2:3],
       r2016_n = dados$n_modelo,
       r2016_concorreram = vc$concorreram[vc$ano_eleicao == 2016],
       r2016_reeleitos = vc$reeleitos[vc$ano_eleicao == 2016],
       r2016_taxa = vc$taxa[vc$ano_eleicao == 2016],
       r2016_taxa_antes = mean(vc$taxa[vc$ano_eleicao %in% c(2008, 2012)]),
       r2016_passo = .passo_gasto - 1,
       r2016_saude_mediana = med, r2016_cor_gastos = dados$cor_gastos)
}

# Figura: taxa de reeleição entre os que concorreram em 2016, por porte e região
faz_fig_cap5_porte <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch5_2016()
  d <- dplyr::bind_rows(dados$taxa_regiao_porte,
                        dplyr::mutate(dados$taxa_porte, regiao = "Brasil")) |>
    dplyr::mutate(regiao = factor(regiao, levels = c("Brasil", unname(.regiao_ibge))),
                  brasil = regiao == "Brasil")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = taxa, y = faixa_pop)) +
    ggplot2::geom_vline(xintercept = 50, colour = "grey88", linewidth = 0.3) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = taxa, yend = faixa_pop),
                          colour = "grey80", linewidth = 0.3) +
    ggplot2::geom_point(ggplot2::aes(size = n, colour = brasil)) +
    ggplot2::facet_wrap(~regiao, ncol = 3) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = cor_destaque, `FALSE` = cor_contexto), guide = "none") +
    ggplot2::scale_size_area(max_size = 4, name = "Prefeitos que concorreram") +
    ggplot2::scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100),
                                labels = function(x) paste0(x, "%")) +
    labs_fig(caption = paste0("Fonte: TSE (situação do prefeito), IBGE (população).\n",
                              "Nota: taxa de reeleição = reeleitos entre os prefeitos que concorreram.")) +
    ggplot2::labs(x = "Taxa de reeleição", y = NULL) +
    tema_fig(base_size = 10) + ggplot2::theme(legend.position = "bottom")
  if (salvar) salva_fig(p, "cap5-reeleicao-porte-2016", width = 6.5, height = 5.0)
  p
}

# Figura: gasto mediano em saúde e educação por situação do prefeito, 2013–2016
faz_fig_cap5_gastos <- function(dados = NULL, salvar = TRUE) {
  if (is.null(dados)) dados <- prepara_ch5_2016()
  d <- dados$gasto_situacao |>
    tidyr::pivot_longer(c(saude_pc, educ_aluno), names_to = "gasto", values_to = "valor") |>
    dplyr::mutate(gasto = factor(gasto, levels = c("saude_pc", "educ_aluno"),
                                 labels = c("Saúde por habitante", "Educação por aluno da rede municipal")))
  p <- ggplot2::ggplot(d, ggplot2::aes(x = ano, y = valor, colour = situacao, shape = situacao)) +
    ggplot2::geom_line(linewidth = 0.6) + ggplot2::geom_point(size = 1.8) +
    ggplot2::facet_wrap(~gasto, ncol = 1, scales = "free_y") +
    ggplot2::scale_y_continuous(labels = function(x) fmt_brl(x, 0)) +
    # Reeleito = destaque (pal_destaque); Não reeleito = Vermelho da pal_categorica
    # (o #B2182B antigo estava fora das paletas do livro); os demais em cinza.
    ggplot2::scale_colour_manual(values = c(Reeleito = cor_destaque,
                                            `Não reeleito` = unname(pal_categorica[["Vermelho"]]),
                                            `Não tentou` = "grey55", Impedido = "grey20"),
                                 name = "Prefeito em 2016") +
    ggplot2::scale_shape_discrete(name = "Prefeito em 2016") +
    labs_fig(caption = paste0("Fonte: FINBRA/SICONFI (despesa por função), IBGE (população), ",
                              "INEP (matrículas da rede municipal), TSE.\n",
                              "Nota: medianas municipais em R$ de jan/2023 (IPCA).")) +
    ggplot2::labs(x = NULL, y = NULL) +
    tema_fig(base_size = 10) + ggplot2::theme(legend.position = "bottom")
  if (salvar) salva_fig(p, "cap5-gastos-situacao-2016", width = 6.5, height = 5.2)
  p
}

if (sys.nframe() == 0L) {
  d <- prepara_ch5_2016(forcar = TRUE)
  print(summary(d$modelo)$coefficients |> round(3))
  str(numeros_cap5_2016(d))
  print(d$taxa_porte); print(d$gasto_situacao, n = 20); print(d$vitoria_ciclo)
  cat("cor log saude x log educ:", d$cor_gastos, "\n")
  faz_fig_cap5_porte(d); faz_fig_cap5_gastos(d)
}
