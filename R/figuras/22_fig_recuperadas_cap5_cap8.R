# R/figuras/22_fig_recuperadas_cap5_cap8.R
# Figuras e tabelas dos caps. 5 (05-reeleicao-petro.qmd) e 8 (09-impactos-politicos.qmd) que refazem, com os dados e as
# regras atuais do livro, itens do estudo original (historico/relatorio_faperj_html/04-Reeleicao.Rmd e
# 07-impactos_politicos_petrodependencia.Rmd; Imagens/cap_5_*.png).
#
# Cap. 5: faz_fig_etapas_2016(), faz_fig_taxa_grau(), tab_glmer_tentar(), tab_glmer_vencer(), tab_glmer_ciclo(),
#   tab_modelo_2016(), tab_original_2016() (três especificações logit do estudo original) e tab_gastos_2016() (saúde e
#   educação em sete combinações de controles e medidas).
# Cap. 8: faz_fig_mulheres(), faz_fig_distribuicoes().
# Texto: numeros_recuperadas(), prefixos c5r_ e c8r_. Tabela pronta para o .qmd: kbl_recuperada(tab_*()).
#
# Os glmer do capítulo são LIDOS de 07_fig_cap5.R e 12_fig_cap5_2016.R. Só os modelos do estudo original e as linhas B a G
# de tab_gastos_2016() são estimados aqui (cache em saidas/cache/, refeito quando um insumo muda).
#
# A base do modelo original e a situação do prefeito em 2016 vêm de R/dados/14_base_2016_original.R (DADOS/objetos/).
#
# Uso: source(00_util); source(este). Prévia de tudo: Rscript R/figuras/22_fig_recuperadas_cap5_cap8.R

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
for (.f in c("R/00_tratamento.R", "R/figuras/07_fig_cap5.R", "R/figuras/12_fig_cap5_2016.R", "R/figuras/08_fig_cap9.R"))
  source(file.path(raiz_projeto(), .f), local = TRUE)

.carrega <- function(f, objeto) { e <- new.env(); load(f, envir = e); dplyr::ungroup(get(objeto, envir = e)) }
.nota <- function(fonte, nota, largura = 112) paste(strwrap(paste0("Fonte: ", fonte, " Nota: ", nota), largura), collapse = "\n")
.fig <- function(p, nome, w, h, salvar) { if (salvar) salva_fig(p, nome, width = w, height = h); p }

# ==========================================================================
# 1. Cap. 5: da existência do município à reeleição, 2016
# ==========================================================================
etapas_2016 <- function() {
  b <- utils::read.delim(file.path(raiz_projeto(), "DADOS", "objetos", "c5_situacao_2016.tsv")) |> dplyr::rename(SIT_16 = situacao_2016)
  stopifnot(!anyDuplicated(b$id_municipio), all(b$SIT_16 %in% c(1:4, NA)))
  b <- dplyr::filter(b, !id_municipio %in% c(5300108, 2605459))   # Brasília e Fernando de Noronha não elegem prefeito
  n <- function(k) sum(b$SIT_16 %in% k)
  # o banco dos modelos do capítulo tem de ser o mesmo, sem os municípios excluídos de toda análise de dependência
  m <- .carrega(file.path(raiz_projeto(), "DADOS", "banco_modelo.Rda"), "banco_modelo") |> dplyr::filter(ano_eleicao == 2016)
  comum <- dplyr::inner_join(dplyr::select(b, id_municipio, SIT_16), dplyr::select(m, id_municipio, situacao_candidato), by = "id_municipio")
  fora <- setdiff(b$id_municipio, m$id_municipio)
  stopifnot(identical(as.numeric(comum$SIT_16), as.numeric(comum$situacao_candidato)), setequal(fora, as.numeric(.excluidos_padrao)))
  list(municipios = nrow(b), sem_info = sum(is.na(b$SIT_16)), impedidos = n(4), podiam = n(1:3), nao_tentaram = n(3), concorreram = n(1:2),
       derrotados = n(2), reeleitos = n(1), concorreram_banco = sum(m$situacao_candidato %in% 1:2), n_modelo = prepara_ch5_2016()$n_modelo)
}

faz_fig_etapas_2016 <- function(e = etapas_2016(), salvar = FALSE) {
  N <- function(x) fmt_num(x, 0)
  d <- tibble::tibble(
    etapa = c("Municípios com eleição\npara prefeito", "O prefeito podia\ntentar a reeleição", "O prefeito\nconcorreu", "O prefeito\nfoi reeleito"),
    fica = c(e$municipios, e$podiam, e$concorreram, e$reeleitos)) |>
    dplyr::mutate(etapa = factor(etapa, rev(etapa)), antes = dplyr::lag(fica), sai = antes - fica,
      rot_fica = ifelse(is.na(antes), N(fica), paste0(N(fica), " (", fmt_num(100 * fica / antes, 0), "%)")),
      rot_sai = c("", paste0(N(e$impedidos), " impedidos*"), paste0(N(e$nao_tentaram), " não tentaram"), paste0(N(e$derrotados), " derrotados")))
  p <- ggplot(d, aes(y = etapa)) +
    geom_col(aes(x = antes), fill = "grey88", width = 0.62, na.rm = TRUE) +
    geom_col(aes(x = fica), fill = cor_destaque, width = 0.62) +
    geom_text(aes(x = 60, label = rot_fica), hjust = 0, colour = "white", size = 3.2, fontface = "bold") +
    geom_text(aes(x = ifelse(is.na(antes), 0, antes) + 60, label = rot_sai), hjust = 0, colour = "grey25", size = 3) +
    scale_x_continuous(limits = c(0, e$municipios * 1.3), expand = expansion(mult = c(0, 0))) +
    labs_fig(caption = .nota("TSE, elaboração própria.",
      paste0("entre parênteses, a proporção da etapa anterior. Em cinza, os que ficaram fora em cada passagem. *Prefeitos em segundo mandato ou impedidos por outra razão, e ",
             e$sem_info, " município sem informação. Os modelos do capítulo partem de ", N(e$concorreram_banco), " prefeitos, porque não incluem Cutias (AP)."), 100)) +
    tema_fig(base_size = 10) + ggplot2::xlab(NULL) + ggplot2::ylab(NULL) +
    theme(axis.text.x = element_blank(), panel.grid.major.y = element_blank(), panel.grid.major.x = element_blank(), axis.line = element_blank(), axis.ticks = element_blank())
  .fig(p, "cap5-etapas-2016", 6.3, 2.95, salvar)
}

# ==========================================================================
# 2. Cap. 5: reeleitos entre os que tentaram, por grau e ciclo
# ==========================================================================
.wilson <- function(x, n, z = stats::qnorm(.975)) {   # intervalo de Wilson para uma proporção, em %
  p <- x / n; c0 <- (p + z^2 / (2 * n)) / (1 + z^2 / n); m <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  list(lo = 100 * (c0 - m), hi = 100 * (c0 + m))
}
taxa_grau_ciclo <- function(dados = prepara_ch5()) {
  base <- .base_ch5()$todos |> dplyr::filter(concorreu == 1)
  t <- dplyr::bind_rows(dplyr::mutate(dplyr::filter(base, !is.na(categoria_dose_pre)), grau = as.character(categoria_dose_pre)), dplyr::mutate(base, grau = "Todos")) |>
    dplyr::group_by(grau, ciclo) |> dplyr::summarise(reeleitos = sum(reeleito), n = dplyr::n(), .groups = "drop") |>
    dplyr::mutate(taxa = 100 * reeleitos / n, lo = .wilson(reeleitos, n)$lo, hi = .wilson(reeleitos, n)$hi, eleicao = as.integer(substr(as.character(ciclo), 6, 9)),
                  grau = factor(grau, c(.categorias_petro, "Todos")))
  # concordância com tbl-taxas-ciclo (taxa = tentou × venceu) e com tbl-margens-ciclo (dois grupos)
  k <- dplyr::inner_join(dplyr::mutate(t, grau = as.character(grau)), dplyr::select(dados$taxas, grau, ciclo, bruta = taxa, tentou, venceu, n_podiam = n), by = c("grau", "ciclo"), relationship = "one-to-one")
  g <- t |> dplyr::filter(grau != "Todos") |> dplyr::mutate(grupo = ifelse(grau %in% c("Alta", "Ext. Alta"), "Petro-dependente", "Outros")) |> dplyr::group_by(grupo, ciclo) |>
    dplyr::summarise(v = 100 * sum(reeleitos) / sum(n), .groups = "drop") |> dplyr::inner_join(dados$margens, by = c("grupo", "ciclo"), relationship = "one-to-one")
  stopifnot(nrow(t) == 28, nrow(k) == 28, nrow(g) == 8, all.equal(k$taxa, k$venceu), all.equal(k$bruta, k$tentou * k$taxa / 100), all.equal(k$n, k$n_podiam * k$tentou / 100), all.equal(g$v, g$venceu))
  t
}
.rotulo_grau <- function(g) { L <- .limites_petro
  stats::setNames(paste0(.categorias_petro, " (", c(paste0("até ", L[1], "%"), paste0(L[-length(L)], " a ", L[-1], "%"), paste0("mais de ", L[length(L)], "%")), ")"), .categorias_petro)[as.character(g)] }

faz_fig_taxa_grau <- function(t = taxa_grau_ciclo(), salvar = FALSE) {
  d <- dplyr::filter(t, grau != "Todos") |> dplyr::mutate(painel = factor(.rotulo_grau(grau), .rotulo_grau(.categorias_petro)))
  geral <- dplyr::filter(t, grau == "Todos") |> dplyr::select(eleicao, taxa)
  p <- ggplot(d, aes(eleicao, taxa)) +
    geom_line(data = geral, aes(linetype = "Todos os municípios"), colour = "grey50", linewidth = 0.5) +
    geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.5, linewidth = 0.45, colour = cor_destaque) + geom_point(size = 2, colour = cor_destaque) +
    geom_text(aes(y = 1, label = fmt_num(n, 0)), size = 2.6, colour = "grey30", vjust = 0) +
    facet_wrap(~painel, ncol = 3) + scale_linetype_manual(values = c("Todos os municípios" = "22"), name = NULL) +
    scale_x_continuous(breaks = unique(d$eleicao), expand = expansion(mult = 0.1)) + scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%")) +
    labs_fig(y = "Reeleitos entre os que tentaram", caption = .nota("TSE; ANP e Siconfi para a dependência.",
      "as barras são intervalos de 95% (Wilson). O número na base de cada painel é o de prefeitos que tentaram a reeleição. Entre parênteses, a parcela da receita que vem do petróleo, medida nos anos do mandato antes do ano da eleição.", 104)) +
    tema_fig(base_size = 10) + ggplot2::xlab(NULL) + theme(panel.spacing = grid::unit(0.9, "lines"), legend.position = "top")
  .fig(p, "cap5-taxa-grau-ciclo", 6.3, 4.7, salvar)
}

# ==========================================================================
# 3. Cap. 5: tabelas completas dos glmer do capítulo
# ==========================================================================
# Mesmos filtros de prepara_ch5() (07_fig_cap5.R): serve para contar municípios de cada modelo.
.base_ch5 <- function() {
  d <- .carrega(file.path(raiz_projeto(), "DADOS", "banco_modelo.Rda"), "banco_modelo") |>
    subset(situacao_candidato %in% c(1, 2, 3) & DS_GENERO %in% c("MASCULINO", "FEMININO"))
  list(todos = d, concorreram = subset(d, concorreu == 1))
}
.n_municipios <- function(m, dados) {
  mf <- stats::model.frame(m); i <- setdiff(seq_len(nrow(dados)), as.integer(attr(mf, "na.action")))
  if (length(i) != nrow(mf)) i <- which(stats::complete.cases(dados[all.vars(stats::formula(m))]))
  stopifnot(length(i) == nrow(mf), identical(as.numeric(dados[[names(mf)[1]]][i]), as.numeric(mf[[1]])))
  dplyr::n_distinct(dados$id_municipio[i])
}
.b <- function(m) if (inherits(m, "merMod")) lme4::fixef(m) else stats::coef(m)
.or <- function(m, termo, passo = 1) { b <- .b(m); if (!termo %in% names(b)) return(NULL)
  exp(passo * (b[[termo]] + c(0, -1.96, 1.96) * sqrt(as.matrix(stats::vcov(m))[termo, termo]))) }
.celula <- function(x, d = 2) if (is.null(x)) "" else sprintf("%s (%s–%s)", fmt_num(x[1], d), fmt_num(x[2], d), fmt_num(x[3], d))

# rótulo, termo, passo em que a razão de chances é lida e casas decimais
.linhas_controles <- tibble::tribble(~rotulo, ~termo, ~passo, ~casas,
  "População (log)", "log(populacao)", 1, 2,
  "IDHM-Educação (por 0,1)", "idhm_e_10", 0.1, 2,
  "IDHM-Renda (por 0,1)", "Iidhm_r_10", 0.1, 2,
  "Índice de Gini (por 0,1)", "gini_10", 0.1, 2,
  "NEP de prefeito, eleição anterior", "Nep_PREFEITO_ant", 1, 2,
  "NEP de vereador, eleição anterior", "Nep_VEREADOR_ant", 1, 2,
  "Prefeito homem (ref.: mulher)", "DS_GENEROMASCULINO", 1, 2,
  "Intercepto", "(Intercept)", 1, 2)
.linhas_dose <- tibble::tribble(~rotulo, ~termo, ~passo, ~casas,
  "Graus Alta e Ext. Alta (mais de 15%)", "petro_alta_pre", 1, 2,
  "Grau Ext. Alta (mais de 25%)", "petro_ext_alta_pre", 1, 2,
  "Rendas per capita (por R$ 100)", "soma_rendas_per_capita_pre", 100, 3)

.tabela_or <- function(modelos, linhas, dados, nota, grupos = NULL) {
  faltam <- setdiff(unique(unlist(lapply(modelos, function(m) names(.b(m))))), linhas$termo)
  if (length(faltam)) stop("coeficiente sem linha na tabela: ", paste(faltam, collapse = ", "))
  corpo <- purrr::map(modelos, function(m) purrr::pmap_chr(linhas, function(rotulo, termo, passo, casas) .celula(.or(m, termo, passo), casas)))
  t <- tibble::as_tibble(c(list(`Variável` = linhas$rotulo), corpo))
  dp <- lapply(modelos, function(m) { v <- as.data.frame(lme4::VarCorr(m)); stats::setNames(fmt_num(v$sdcor, 2), v$grp) })
  nomes_dp <- c("uf:ciclo" = "Desvio-padrão entre estados no ciclo", ciclo = "Desvio-padrão entre ciclos", uf = "Desvio-padrão entre estados")
  usados <- unique(unlist(lapply(dp, names))); stopifnot(all(usados %in% names(nomes_dp)))
  extra <- lapply(usados, function(g) c(nomes_dp[[g]], vapply(dp, function(x) if (g %in% names(x)) x[[g]] else "", "")))
  if (is.null(dados)) {   # um prefeito por município: observações e municípios são a mesma contagem
    extra <- c(extra, list(c("Municípios", vapply(modelos, function(m) fmt_num(stats::nobs(m), 0), ""))))
  } else extra <- c(extra, list(c("Observações", vapply(modelos, function(m) fmt_num(stats::nobs(m), 0), ""))),
    list(c("Municípios", vapply(seq_along(modelos), function(i) fmt_num(.n_municipios(modelos[[i]], dados[[i]]), 0), ""))))
  pe <- as.data.frame(do.call(rbind, extra)); names(pe) <- names(t)
  structure(dplyr::bind_rows(t, pe), nota = nota, corte = nrow(t), grupos = grupos)
}
.nota_glmer <- paste("razões de chances com intervalo de 95% entre parênteses, de regressões logísticas multiníveis. A dependência é medida nos anos do mandato antes do ano da eleição.",
                     "NEP é o número efetivo de partidos. Os desvios-padrão dos interceptos aleatórios estão em escala logarítmica.")
.fonte_glmer <- "TSE; ANP; Siconfi; IBGE; Atlas do Desenvolvimento Humano."

tab_glmer_tentar <- function(dados = prepara_ch5()) { m <- dados$modelos; b <- .base_ch5()
  .tabela_or(list(`Mais de 15%` = m$tenta, `Mais de 25%` = m$tenta_ext, `Mais de 15% ` = m$incond, `Mais de 25% ` = m$incond_ext),
    dplyr::bind_rows(.linhas_dose[1:2, ], .linhas_controles), rep(list(b$todos), 4), c(fonte = .fonte_glmer, nota = paste("prefeitos que podiam concorrer, quatro ciclos;", .nota_glmer)),
    c(" " = 1, "Tentar a reeleição" = 2, "Ser reeleito, tendo tentado ou não" = 2)) }
tab_glmer_vencer <- function(dados = prepara_ch5()) { m <- dados$modelos; b <- .base_ch5()
  .tabela_or(list(`Mais de 15%` = m$vence, `Mais de 25%` = m$vence_ext, `Rendas per capita` = m$vence_cont), dplyr::bind_rows(.linhas_dose, .linhas_controles), rep(list(b$concorreram), 3),
    c(fonte = .fonte_glmer, nota = paste("prefeitos que concorreram, quatro ciclos;", .nota_glmer, "Rendas do petróleo em R$ de janeiro de 2023."))) }
tab_glmer_ciclo <- function(dados = prepara_ch5()) { m <- dados$modelos_ciclo; b <- .base_ch5(); cs <- levels(b$todos$ciclo); stopifnot(length(cs) == 4)
  linhas <- dplyr::bind_rows(tibble::tibble(rotulo = paste0("Mais de 15%, ", sub("-", "–", cs)), termo = paste0("petro_alta_pre:ciclo", cs), passo = 1, casas = 2),
    tibble::tibble(rotulo = paste0("Mais de 25%, ", sub("-", "–", cs)), termo = paste0("petro_ext_alta_pre:ciclo", cs), passo = 1, casas = 2),
    tibble::tibble(rotulo = paste0("Ciclo ", sub("-", "–", cs[-1]), " (ref.: ", sub("-", "–", cs[1]), ")"), termo = paste0("ciclo", cs[-1]), passo = 1, casas = 2), .linhas_controles)
  .tabela_or(list(Tentar = m$tenta, `Vencer, mais de 15%` = m$vence, `Vencer, mais de 25%` = m$vence_ext), linhas, list(b$todos, b$concorreram, b$concorreram),
    c(fonte = .fonte_glmer, nota = paste("a razão de chances da dependência é estimada em cada ciclo;", .nota_glmer))) }

.linhas_gasto10 <- tibble::tribble(~rotulo, ~termo, ~passo, ~casas,
  "Saúde por habitante (10% maior)", "log_saude_pc", log(.passo_gasto), 3, "Educação por aluno (10% maior)", "log_educ_aluno", log(.passo_gasto), 3)
tab_modelo_2016 <- function(dados = prepara_ch5_2016()) { m <- dados$modelo   # 12_fig_cap5_2016.R garante município único
  .tabela_or(list(`Razão de chances (IC 95%)` = m), dplyr::bind_rows(.linhas_gasto10, .linhas_controles), NULL,
    c(fonte = "TSE; Siconfi; IBGE; INEP; Atlas do Desenvolvimento Humano.", nota = "prefeitos que concorreram em 2016, um por município. Regressão logística multinível. Gastos médios de 2013 a 2016, em R$ de janeiro de 2023. NEP é o número efetivo de partidos.")) }

# ==========================================================================
# 4. Cap. 5: as três especificações do estudo original sobre 2016
# ==========================================================================
.arquivos_2016_original <- function() { r <- raiz_projeto(); c(
  base = file.path(r, "DADOS", "objetos", "c5_base_2016_original.rds"), relat = file.path(r, "DADOS", "banco_relatorio.Rda"), modelo = file.path(r, "DADOS", "banco_modelo.Rda"),
  ipca = file.path(r, "R", "deflator_ipca.R"), s12 = file.path(r, "R", "figuras", "12_fig_cap5_2016.R"), este = file.path(r, "R", "figuras", "22_fig_recuperadas_cap5_cap8.R")) }

.partidos_2016 <- c("PMDB", "DEM", "PDT", "PP", "PT", "PR", "PTB", "PSDB", "PSD", "PSB")   # os dez do estudo original; os demais são a referência

.contraste_gastos <- function(m, s, e) {   # razão de chances para um gasto 10% maior e razão saúde/educação, IC 95% Wald
  b <- .b(m); V <- as.matrix(stats::vcov(m)); k <- log(.passo_gasto); f <- function(est, v) exp(k * (est + c(0, -1.96, 1.96) * sqrt(v)))
  list(saude = f(b[[s]], V[s, s]), educ = f(b[[e]], V[e, e]), dif = f(b[[s]] - b[[e]], V[s, s] + V[e, e] - 2 * V[s, e]), n = as.integer(stats::nobs(m)))
}

prepara_2016_original <- function(forcar = FALSE) {
  arq <- .dir_cache("ch5_2016_original.rds"); a <- .arquivos_2016_original()
  if (!all(file.exists(a))) stop("fonte do modelo original de 2016 ausente: ", paste(a[!file.exists(a)], collapse = ", "))
  insumos <- unname(tools::md5sum(a))
  if (file.exists(arq) && !forcar) { o <- readRDS(arq); if (identical(o$insumos, insumos)) return(o) }
  .falta("lme4"); d <- readRDS(a[["base"]])
  f1 <- reeleito ~ log(populacao) + pib_mil + idhm_e_10 + regiao + metropolitana + nep_2016 + recursos_proprios
  f2 <- stats::update(f1, . ~ . + mulher + superior + partido)
  f3 <- stats::update(f2, . ~ . + saude_100 + educ_mil + vinculos_10pp)
  d2 <- d[stats::complete.cases(d[all.vars(f2)]), ]   # as especificações 1 e 2 têm a mesma amostra no estudo original
  logit_2016 <- function(f, dados) stats::glm(f, data = dados, family = stats::binomial())
  esp <- lapply(list(f1, f2, f3), logit_2016, dados = d2)
  tjur <- vapply(esp, function(m) { p <- stats::fitted(m); mean(p[m$y == 1]) - mean(p[m$y == 0]) }, 0)

  # saúde e educação: do modelo do capítulo à especificação 3 do estudo original
  atual <- prepara_ch5_2016()$modelo; mf <- stats::model.frame(atual)
  g <- .gasto_mandato_2016()
  q <- .base_ch5()$concorreram |> dplyr::filter(ano_eleicao == 2016) |> dplyr::inner_join(g, by = "id_municipio", relationship = "one-to-one") |>
    dplyr::select(-populacao) |> dplyr::left_join(dplyr::select(d, -reeleito, -idhm_e_10), by = "id_municipio", relationship = "one-to-one")
  q <- dplyr::mutate(q, pib_z = as.numeric(scale(pib_mil)), vinculos_z = as.numeric(scale(vinculos_10pp)), proprios_z = as.numeric(scale(recursos_proprios)))
  fa <- stats::formula(atual); qa <- q$log_saude_pc[stats::complete.cases(q[all.vars(fa)])]
  stopifnot(length(qa) == nrow(mf), isTRUE(all.equal(sort(qa), sort(mf$log_saude_pc))))   # os mesmos dados do modelo do capítulo
  fd <- stats::update(fa, . ~ . + partido + superior + metropolitana + regiao + pib_z + proprios_z + vinculos_z)
  qc <- q[stats::complete.cases(q[c(all.vars(fd), "nep_2016")]), ]
  # controles e gastos centrados (e os controles divididos pelo desvio-padrão) para a convergência; o coeficiente dos gastos não muda
  qz <- dplyr::mutate(qc, dplyr::across(c(log_saude_pc, log_educ_aluno), function(x) x - mean(x)), dplyr::across(c(idhm_e_10, Iidhm_r_10, gini_10, Nep_PREFEITO_ant, Nep_VEREADOR_ant), function(x) as.numeric(scale(x))),
    populacao = exp(as.numeric(scale(log(populacao)))))
  misto_2016 <- function(f) lme4::glmer(f, data = qz, family = stats::binomial(), control = lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
  fl <- stats::update(f2, . ~ . + log_saude_pc + log_educ_aluno + vinculos_10pp)
  d3 <- dplyr::mutate(d2, log_saude_pc = log(saude_siops), log_educ_aluno = log(educ_finbra))
  ponte <- list(A = atual, B = misto_2016(fa), C = misto_2016(stats::update(fa, . ~ . + regiao)), D = misto_2016(stats::update(fa, . ~ . + proprios_z)), E = misto_2016(fd), `F` = logit_2016(fl, qc), G = logit_2016(fl, d3))
  conv <- vapply(ponte[2:5], function(m) length(m@optinfo$conv$lme4) == 0 && m@optinfo$conv$opt == 0, NA)
  if (!all(conv)) stop("modelo misto de 2016 não convergiu: ", paste(names(conv)[!conv], collapse = ", "))
  o <- list(coefs = lapply(esp, function(m) list(b = stats::coef(m), se = sqrt(diag(stats::vcov(m))), n = as.integer(stats::nobs(m)))), tjur = tjur,
            ponte = lapply(ponte, .contraste_gastos, s = "log_saude_pc", e = "log_educ_aluno"), n_concorreram = nrow(d), insumos = insumos)
  saveRDS(o, arq); o
}
# gasto médio do mandato com a regra de 12_fig_cap5_2016.R (R$ de jan/2023; ao menos 2 dos 4 anos)
.gasto_mandato_2016 <- function() .carrega(file.path(raiz_projeto(), "DADOS", "banco_relatorio.Rda"), "banco_relatorio") |> dplyr::filter(ano %in% 2013:2016) |>
  dplyr::left_join(deflator_ipca, by = "ano") |> dplyr::transmute(id_municipio = as.numeric(id_municipio),
    s = dplyr::if_else(saude > 0 & populacao > 0, saude * fator_ipca / populacao, NA_real_), e = dplyr::if_else(educacao > 0 & matriculas > 0, educacao * fator_ipca / matriculas, NA_real_)) |>
  dplyr::group_by(id_municipio) |> dplyr::filter(sum(!is.na(s)) >= 2, sum(!is.na(e)) >= 2) |>
  dplyr::summarise(log_saude_pc = log(mean(s, na.rm = TRUE)), log_educ_aluno = log(mean(e, na.rm = TRUE)), .groups = "drop")

# Quanto a reestimação reproduz da tabela do estudo original (transcrita da imagem Imagens/cap_5_grafico_5.png)
confronto_original_2016 <- function(o = prepara_2016_original()) {
  t <- utils::read.delim(file.path(raiz_projeto(), "R", "dados", "saidas", "c5_tabela_original_2016.tsv"), quote = "")
  r <- purrr::map_dfr(1:3, function(k) { x <- o$coefs[[k]]; t[!is.na(t[[paste0("lo", k)]]), ] |> dplyr::transmute(espec = k, termo, original = .data[[paste0("or", k)]], lo = .data[[paste0("lo", k)]], hi = .data[[paste0("hi", k)]], refeito = exp(x$b[termo])) })
  stopifnot(!anyNA(r$refeito), nrow(r) == sum(lengths(lapply(o$coefs, `[[`, "b"))))
  list(termos = r, n = data.frame(espec = 1:3, original = as.numeric(t[t$termo == "n", c("or1", "or2", "or3")]), refeito = vapply(o$coefs, `[[`, 0L, "n")),
       tjur = data.frame(espec = 1:3, original = as.numeric(t[t$termo == "r2_tjur", c("or1", "or2", "or3")]), refeito = o$tjur))
}

tab_original_2016 <- function(o = prepara_2016_original()) {
  linhas <- dplyr::bind_rows(tibble::tribble(~rotulo, ~termo, ~casas, "População (log)", "log(populacao)", 2, "PIB per capita, 2016 (por R$ 1.000)", "pib_mil", 3, "IDHM-Educação (de 0 a 1)", "idhm_e_10", 2,
      "Sul (ref.: Norte)", "regiaoSul", 2, "Centro-Oeste", "regiaoCentro-Oeste", 2, "Sudeste", "regiaoSudeste", 2, "Nordeste", "regiaoNordeste", 2, "Região metropolitana", "metropolitanaTRUE", 2,
      "NEP de prefeito, 2016", "nep_2016", 2, "Receita de impostos (% da receita)", "recursos_proprios", 2, "Prefeita mulher", "mulherTRUE", 2, "Ensino superior completo", "superiorTRUE", 2),
    tibble::tibble(rotulo = paste0(.partidos_2016, c(" (ref.: demais partidos)", rep("", 9))), termo = paste0("partido", .partidos_2016), casas = 2),
    tibble::tribble(~rotulo, ~termo, ~casas, "Saúde por habitante (por R$ 100)", "saude_100", 3, "Educação por aluno (por R$ 1.000)", "educ_mil", 3, "Variação dos vínculos (por 10 p.p.)", "vinculos_10pp", 3, "Intercepto", "(Intercept)", 2))
  stopifnot(setequal(linhas$termo, names(o$coefs[[3]]$b)))
  col <- function(x) purrr::pmap_chr(linhas, function(rotulo, termo, casas) if (termo %in% names(x$b)) .celula(exp(x$b[[termo]] + c(0, -1.96, 1.96) * x$se[[termo]]), casas) else "")
  t <- tibble::as_tibble(c(list(`Variável` = linhas$rotulo), stats::setNames(lapply(o$coefs, col), paste("Especificação", 1:3))))
  fim <- rbind(c("Municípios", vapply(o$coefs, function(x) fmt_num(x$n, 0), "")), c("R² de Tjur", fmt_num(o$tjur, 3))); fim <- as.data.frame(fim); names(fim) <- names(t)
  structure(dplyr::bind_rows(t, fim), corte = nrow(t), nota = c(fonte = "TSE; SIOPS; Siconfi; INEP; RAIS; IBGE; Atlas do Desenvolvimento Humano.",
    nota = paste("razões de chances com intervalo de 95% entre parênteses, de regressões logísticas entre os prefeitos que concorreram em 2016. O partido é o da eleição de 2012. Gastos e receita de impostos são médias de 2013 a 2016;",
                 "PIB e saúde em R$ de janeiro de 2023, educação em R$ de maio de 2019. Vínculos são todos os empregos formais registrados no ano, ativos ou não em dezembro, de 2013 a 2016. NEP é o número efetivo de partidos.")))
}

tab_gastos_2016 <- function(o = prepara_2016_original()) {
  r <- c(A = "Modelo do capítulo", B = "Modelo do capítulo, municípios com todos os dados", C = "B, mais a região", D = "B, mais a receita de impostos", E = "B, mais todos os controles da especificação 3", `F` = "Especificação 3, gastos do capítulo", G = "Especificação 3, gastos da tabela anterior")
  t <- purrr::imap_dfr(o$ponte, function(x, k) tibble::tibble(Modelo = paste0(k, ". ", r[[k]]), `Saúde` = .celula(x$saude, 3), `Educação` = .celula(x$educ, 3), `Saúde ÷ educação` = .celula(x$dif, 3), `Municípios` = fmt_num(x$n, 0)))
  structure(t, corte = NA, nota = c(fonte = "TSE; Siconfi; SIOPS; INEP; RAIS; IBGE; Atlas do Desenvolvimento Humano.",
    nota = paste("razão de chances de reeleição para um gasto 10% maior, com intervalo de 95% entre parênteses; gastos em logaritmo. A última razão compara as duas associações no mesmo modelo.",
                 "A a E têm efeito aleatório de estado e o número efetivo de partidos da eleição anterior; F e G têm efeitos fixos de região, sem efeito de estado, e o número efetivo de partidos de 2016. Em G, os gastos exigem registro nos quatro anos.")))
}

# Tabela pronta para o capítulo (HTML e PDF), com a nota embaixo
kbl_recuperada <- function(t, fonte_tamanho = 9, primeira = NULL) {
  .falta("kableExtra"); nota <- attr(t, "nota"); corte <- attr(t, "corte"); grupos <- attr(t, "grupos"); latex <- knitr::is_latex_output()
  k <- kableExtra::kbl(t, booktabs = TRUE, linesep = "", align = c("l", rep("c", ncol(t) - 1)), col.names = trimws(names(t)))
  k <- if (latex) kableExtra::kable_styling(k, font_size = fonte_tamanho - 1, latex_options = "hold_position") else kableExtra::kable_styling(k, font_size = fonte_tamanho + 3, full_width = TRUE)
  if (!is.null(grupos)) k <- kableExtra::add_header_above(k, grupos)
  if (!is.null(primeira) && latex) k <- kableExtra::column_spec(k, 1, width = primeira)
  if (!latex) k <- kableExtra::column_spec(k, 2:ncol(t), extra_css = "white-space: nowrap;")
  if (!is.na(corte)) k <- kableExtra::row_spec(k, corte, hline_after = latex, extra_css = "border-bottom: 1px solid #999;")
  k <- kableExtra::footnote(k, general = paste(nota[["fonte"]], "Nota:", nota[["nota"]]), general_title = "Fonte:", footnote_as_chunk = TRUE, threeparttable = latex)
  # o Quarto não entende colspan="100%" e espremeria a nota na primeira coluna
  if (!latex) k[1] <- gsub('colspan="100%"', sprintf('colspan="%d"', ncol(t)), k[1], fixed = TRUE)
  k
}

# ==========================================================================
# 5. Cap. 8: candidaturas femininas e vereadoras eleitas
# ==========================================================================
.rot_grupo <- c("Outros" = "Demais municípios", "Petro-dependente" = "Petrodependentes")
.cores_grupo <- stats::setNames(c(cor_contexto, cor_destaque), .rot_grupo); .formas_grupo <- stats::setNames(c(16, 17), .rot_grupo)

mulheres_2024 <- function(dados = suppressMessages(prepara_ch9())) {
  b <- dados$base |> dplyr::filter(DS_CARGO == "VEREADOR"); d <- dplyr::filter(b, !is.na(perc_candidaturas_eleitas))
  m <- stats::lm(perc_candidaturas_eleitas ~ perc_candidaturas + log(aptos), data = d)
  g <- data.frame(perc_candidaturas = seq(min(d$perc_candidaturas), max(d$perc_candidaturas), length.out = 60), aptos = exp(mean(log(d$aptos))))
  list(dados = dplyr::mutate(d, grupo = factor(.rot_grupo[as.character(petro_dependente)], .rot_grupo)), sem = b$municipio[is.na(b$perc_candidaturas_eleitas)], modelo = m, reta = cbind(g, as.data.frame(stats::predict(m, g, interval = "confidence"))))
}
faz_fig_mulheres <- function(x = mulheres_2024(), salvar = FALSE) {
  d <- x$dados   # os rótulos recebem todos os pontos (texto vazio nos demais) para não cobrir nenhum deles
  p <- ggplot(d, aes(perc_candidaturas, perc_candidaturas_eleitas)) +
    geom_ribbon(data = x$reta, aes(perc_candidaturas, ymin = lwr, ymax = upr), inherit.aes = FALSE, fill = "grey60", alpha = 0.25) +
    geom_line(data = x$reta, aes(perc_candidaturas, fit), inherit.aes = FALSE, colour = "grey30", linewidth = 0.6) +
    geom_point(aes(colour = grupo, shape = grupo), size = 2, alpha = 0.85) +
    ggrepel::geom_text_repel(aes(label = ifelse(grupo == "Petrodependentes", municipio, "")), seed = 11, size = 2.2, colour = cor_destaque, segment.size = 0.25, segment.colour = "grey55",
      min.segment.length = 0, box.padding = 0.45, point.padding = 0.2, force = 4, max.overlaps = Inf, max.iter = 50000, max.time = 5) +
    scale_colour_manual(values = .cores_grupo, name = NULL) + scale_shape_manual(values = .formas_grupo, name = NULL) +
    scale_x_continuous(breaks = seq(30, 40, 2), labels = function(v) paste0(fmt_num(v, 0), "%")) + scale_y_continuous(labels = function(v) paste0(fmt_num(v, 0), "%"), expand = expansion(mult = c(0.13, 0.05))) +
    labs_fig(x = "Mulheres entre as candidaturas a vereador", y = "Mulheres entre os vereadores eleitos",
      caption = .nota("TSE; ANP e Siconfi para a dependência.", paste0("cada ponto é um município; os petrodependentes (mais de ", .limites_petro[4], "% da receita, 2009–2013) levam o nome. A reta e a faixa de 95% são de um modelo linear que leva em conta o tamanho do eleitorado, para um município de eleitorado médio. ", paste(x$sem, collapse = " e "), " ficam fora, porque a base não traz os seus eleitos."), 108)) +
    tema_fig(base_size = 10) + theme(legend.position = "top")
  .fig(p, "cap8-mulheres-candidatas-eleitas", 6.3, 4.6, salvar)
}

# ==========================================================================
# 6. Cap. 8: distribuições por grupo de dependência
# ==========================================================================
.medidas_c8 <- tibble::tribble(~chave, ~cargo, ~coluna, ~modelo, ~painel, ~par,
  "comp", "VEREADOR", "p_comp", "comparecimento", "Comparecimento (%)", "a",
  "nep_pref", "PREFEITO", "nep", "nep_prefeito", "NEP, prefeito", "b",
  "nep_ver", "VEREADOR", "nep", "nep_vereador", "NEP, vereador", "c",
  "frag", "VEREADOR", "fragmentacao", "frag_vereador", "Fragmentação", "d",
  "br_pref", "PREFEITO", "p_brancos", "brancos_prefeito", "Brancos, prefeito (%)", "e",
  "br_ver", "VEREADOR", "p_brancos", "brancos_vereador", "Brancos, vereador (%)", "e",
  "nu_pref", "PREFEITO", "p_nulos", "nulos_prefeito", "Nulos, prefeito (%)", "f",
  "nu_ver", "VEREADOR", "p_nulos", "nulos_vereador", "Nulos, vereador (%)", "f")

distribuicoes_2024 <- function(dados = suppressMessages(prepara_ch9())) {
  d <- purrr::pmap_dfr(.medidas_c8, function(chave, cargo, coluna, modelo, painel, par) {
    x <- dados$base |> dplyr::filter(DS_CARGO == cargo) |> dplyr::transmute(chave, painel, par, id_municipio, municipio, petro_dependente, valor = .data[[coluna]]) |> dplyr::filter(!is.na(valor))
    # os mesmos valores e os mesmos grupos dos modelos de fig-ols-cap9
    mf <- stats::model.frame(dados$modelos[[modelo]]); mm <- tapply(mf[[1]], mf$petro_dependente, mean)
    stopifnot(nrow(mf) == nrow(x), isTRUE(all.equal(mm, tapply(x$valor, x$petro_dependente, mean))))
    x })
  dplyr::mutate(d, painel = factor(painel, .medidas_c8$painel), grupo = factor(.rot_grupo[as.character(petro_dependente)], .rot_grupo))
}
faz_fig_distribuicoes <- function(d = distribuicoes_2024(), salvar = FALSE) {
  # brancos e nulos: mesma escala nos painéis de prefeito e de vereador, a partir de zero
  lim <- d |> dplyr::group_by(par) |> dplyr::summarise(lo = if (par[1] %in% c("e", "f")) 0 else min(valor), hi = max(valor)) |> dplyr::inner_join(dplyr::distinct(d, par, painel), by = "par") |> tidyr::pivot_longer(c(lo, hi), values_to = "valor")
  n <- d |> dplyr::filter(chave == "comp") |> dplyr::count(grupo)
  # o ponto isolado dos votos para prefeito leva o nome: distância à mediana do grupo acima de 5 intervalos interquartis
  longe <- d |> dplyr::filter(chave %in% c("br_pref", "nu_pref")) |> dplyr::group_by(painel, grupo) |> dplyr::filter(valor > stats::median(valor) + 5 * stats::IQR(valor)) |> dplyr::ungroup()
  p <- ggplot(d, aes(grupo, valor)) + geom_blank(data = lim, aes(x = .rot_grupo[[1]], y = valor)) +
    geom_boxplot(aes(colour = grupo), outlier.shape = NA, width = 0.55, linewidth = 0.4, fill = "white") +
    geom_point(aes(colour = grupo, shape = grupo), position = position_jitter(width = 0.17, height = 0, seed = 7), size = 1.1, alpha = 0.6) +
    stat_summary(fun = mean, geom = "point", shape = 23, size = 2.3, fill = pal_categorica[["Vermelho"]], colour = "white", stroke = 0.4) +
    geom_text(data = longe, aes(label = municipio), size = 2.4, hjust = 1.12, colour = "grey25") +
    facet_wrap(~painel, ncol = 4, scales = "free_y") + scale_x_discrete(limits = unname(.rot_grupo)) + scale_colour_manual(values = .cores_grupo, name = NULL) + scale_shape_manual(values = .formas_grupo, name = NULL) +
    scale_y_continuous(labels = function(v) if (max(v, na.rm = TRUE) < 1.05) fmt_num(v, 2) else fmt_num(v, 0), breaks = scales::breaks_pretty(4)) +
    labs_fig(caption = .nota("TSE; ANP e Siconfi para a dependência.", paste0("1º turno. ", n$n[2], " petrodependentes (mais de ", .limites_petro[4], "% da receita, 2009–2013) e ", n$n[1],
      " demais municípios. A caixa vai do primeiro ao terceiro quartil, com a mediana no traço; o losango é a média. NEP é o número efetivo de partidos, pelos votos; a fragmentação vai de 0 a 1, pelas cadeiras, e não inclui Barra Mansa e Nova Iguaçu. A escala vertical muda entre as medidas."), 118)) +
    tema_fig(base_size = 9.5) + ggplot2::xlab(NULL) + ggplot2::ylab(NULL) + guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1, linetype = 0))) +
    theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(), legend.position = "top", panel.spacing = grid::unit(0.8, "lines"), strip.text = element_text(size = rel(0.85)))
  .fig(p, "cap8-distribuicoes-grupo", 6.8, 4.7, salvar)
}

# ==========================================================================
# 7. Números do texto
# ==========================================================================
numeros_recuperadas <- function() {
  e <- etapas_2016(); t <- taxa_grau_ciclo(); o <- prepara_2016_original(); cf <- confronto_original_2016(o); cg <- numeros_cap5_2016()
  tx <- function(g, a, v = "taxa") { x <- t[[v]][t$grau == g & t$eleicao == a]; stopifnot(length(x) == 1, !is.na(x)); x }
  ors <- function(k, termo) { x <- o$coefs[[k]]; exp(x$b[[termo]] + c(0, -1.96, 1.96) * x$se[[termo]]) }
  c5 <- list(municipios = e$municipios, impedidos = e$impedidos, podiam = e$podiam, nao_tentaram = e$nao_tentaram, pct_nao_tentaram = 100 * e$nao_tentaram / e$podiam, concorreram = e$concorreram, derrotados = e$derrotados,
    reeleitos = e$reeleitos, taxa = 100 * e$reeleitos / e$concorreram, concorreram_banco = e$concorreram_banco, n_modelo = e$n_modelo,
    ext_2012 = tx("Ext. Alta", 2012), ext_2016 = tx("Ext. Alta", 2016), ext_2016_ic = c(tx("Ext. Alta", 2016, "lo"), tx("Ext. Alta", 2016, "hi")), ext_2016_n = tx("Ext. Alta", 2016, "n"), alta_2016 = tx("Alta", 2016), todos_2016 = tx("Todos", 2016),
    n_min_grau = min(t$n), n_ext = range(t$n[t$grau == "Ext. Alta"]), n_alta = range(t$n[t$grau == "Alta"]),
    orig_n = cf$n$refeito, orig_n_publicado = cf$n$original, orig_nep = ors(3, "nep_2016"), orig_proprios = ors(3, "recursos_proprios"), orig_metro_e1 = ors(1, "metropolitanaTRUE"), orig_nordeste_e1 = ors(1, "regiaoNordeste"),
    orig_superior_e2 = ors(2, "superiorTRUE"), orig_mulher_e2 = ors(2, "mulherTRUE"), orig_saude_100 = ors(3, "saude_100"), orig_educ_mil = ors(3, "educ_mil"), orig_vinculos = ors(3, "vinculos_10pp"))
  for (k in names(o$ponte)) for (v in c("saude", "educ", "dif", "n")) c5[[paste0("ponte_", tolower(k), "_", v)]] <- o$ponte[[k]][[v]]
  x <- mulheres_2024(); m <- x$modelo; ci <- stats::confint(m)["perc_candidaturas", ]; d <- distribuicoes_2024(); g <- x$dados
  c8 <- list(mulheres_n = nrow(g), mulheres_sem = length(x$sem), mulheres_incl = stats::coef(m)[["perc_candidaturas"]], mulheres_incl_ic = unname(ci), mulheres_cor = stats::cor(g$perc_candidaturas, g$perc_candidaturas_eleitas),
    cand_media = mean(g$perc_candidaturas), eleitas_media = mean(g$perc_candidaturas_eleitas), sem_vereadora = sum(g$perc_candidaturas_eleitas == 0), sem_vereadora_petro = sum(g$perc_candidaturas_eleitas == 0 & g$petro_dependente == "Petro-dependente"),
    cand_faixa = range(g$perc_candidaturas), eleitas_max = max(g$perc_candidaturas_eleitas), n_petro = sum(d$chave == "comp" & d$petro_dependente == "Petro-dependente"), n_outros = sum(d$chave == "comp" & d$petro_dependente == "Outros"))
  for (k in .medidas_c8$chave) for (gr in c("Petro-dependente", "Outros")) { v <- d$valor[d$chave == k & d$petro_dependente == gr]; s <- if (gr == "Outros") "outros" else "petro"
    c8[[paste0(k, "_media_", s)]] <- mean(v); c8[[paste0(k, "_mediana_", s)]] <- stats::median(v) }
  # diferença nos votos para prefeito sem o município isolado (candidatura única a prefeito, NEP igual a 1); a do livro está em fig-ols-cap9
  b9 <- suppressMessages(prepara_ch9())$base |> dplyr::filter(DS_CARGO == "PREFEITO"); iso <- b9$municipio[which.max(b9$p_brancos)]
  for (v in c("p_brancos", "p_nulos")) { sem_isolado <- stats::lm(stats::reformulate(c("log(aptos)", "petro_dependente"), v), data = dplyr::filter(b9, municipio != iso)); j <- grep("petro", names(stats::coef(sem_isolado)))
    c8[[paste0(sub("p_", "", v), "_pref_sem_isolado")]] <- c(stats::coef(sem_isolado)[[j]], unname(stats::confint(sem_isolado)[j, ])) }
  c8 <- c(c8, list(isolado_brancos = max(b9$p_brancos), isolado_nulos = b9$p_nulos[b9$municipio == iso], isolado_nep = b9$nep[b9$municipio == iso]))
  # Travas da redação: se o dado mudar o quadro descrito no texto, o render para.
  p <- o$ponte; ck <- cf$termos |> dplyr::filter(!termo %in% c("(Intercept)", "pib_mil", "saude_100", "educ_mil", "vinculos_10pp"))
  stopifnot(e$municipios == e$podiam + e$impedidos + e$sem_info, e$podiam == e$concorreram + e$nao_tentaram, e$concorreram == e$reeleitos + e$derrotados,
    e$concorreram - e$concorreram_banco == length(.excluidos_padrao), e$concorreram_banco == cg$r2016_concorreram, e$reeleitos == cg$r2016_reeleitos,
    isTRUE(all.equal(p$A$saude, c(cg$r2016_saude_or, cg$r2016_saude_ic))), isTRUE(all.equal(p$A$educ, c(cg$r2016_educ_or, cg$r2016_educ_ic))), isTRUE(all.equal(p$A$dif, c(cg$r2016_dif_or, cg$r2016_dif_ic))),
    all(vapply(p, function(z) z$saude[1] > 1, NA)), all(vapply(p, function(z) z$dif[1] > 1, NA)), all(vapply(p, function(z) z$educ[2] < 1 && z$educ[3] > 1, NA)),
    p$A$saude[2] > 1, all(vapply(p[c("E", "F", "G")], function(z) z$saude[1] < p$A$saude[1] && z$saude[2] < 1 && z$dif[2] < 1, NA)),
    all(abs(cf$n$original - cf$n$refeito) <= 5), all(ck$refeito >= ck$lo & ck$refeito <= ck$hi), max(abs(log(ck$refeito / ck$original))) < 0.10,
    tx("Ext. Alta", 2016) > tx("Todos", 2016), tx("Ext. Alta", 2012) < tx("Todos", 2012),
    c8$isolado_nulos == max(b9$p_nulos), c8$isolado_nep < 1.01, c8$nep_pref_media_petro < c8$nep_pref_media_outros, c8$nep_ver_media_petro < c8$nep_ver_media_outros, c8$br_ver_media_petro < c8$br_ver_media_outros)
  stopifnot(all(vapply(c(c5, c8), is.numeric, NA)))   # só números: o registro P4 lê unlist(numeros)
  c(stats::setNames(c5, paste0("c5r_", names(c5))), stats::setNames(c8, paste0("c8r_", names(c8))))
}

faz_recuperadas <- function() { faz_fig_etapas_2016(salvar = TRUE); faz_fig_taxa_grau(salvar = TRUE); faz_fig_mulheres(salvar = TRUE); faz_fig_distribuicoes(salvar = TRUE); invisible(TRUE) }
if (sys.nframe() == 0L) {
  faz_recuperadas()
  op <- options(width = 200); for (f in list(tab_glmer_tentar, tab_glmer_vencer, tab_glmer_ciclo, tab_modelo_2016, tab_original_2016, tab_gastos_2016)) print(as.data.frame(f()), right = FALSE); options(op)
  str(numeros_recuperadas())
}
