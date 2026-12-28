# R/figuras/19_nep_serie.R
# Cap. de impactos políticos (09-impactos-politicos.qmd): diferença no número efetivo de partidos entre municípios
# petrodependentes e demais, em cada eleição municipal de 2000 a 2024 (decisão do autor, 23/12/2026).
# Mesma especificação de 08_fig_cap9.R (nep ~ log(aptos) + petro_dependente), com os eleitores de cada eleição e o
# tratamento da regra única do livro (2009-2013). 1º turno, eleição ordinária. Dados: dados/impactos/{nep_96_24, ABS_98_24_pop_mun}.Rda.
# Uso: source(00_util); source(00_tratamento); source(this); s <- serie_nep(); faz_fig_nep_serie(s)
if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists(".limites_petro")) source(file.path(raiz_projeto(), "R", "00_tratamento.R"))

serie_nep <- function(raiz = raiz_projeto()) {
  le <- function(nome) { e <- new.env(); load(file.path(raiz, "dados", "impactos", paste0(nome, ".Rda")), envir = e); dplyr::ungroup(get(ls(e)[1], envir = e)) }
  ordinaria <- function(d) d |> dplyr::filter(NR_TURNO == 1, !grepl("suplementar", DS_ELEICAO, ignore.case = TRUE)) |>
    dplyr::mutate(SG_UE = sprintf("%05d", as.integer(SG_UE)), cargo = ifelse(CD_CARGO == 13, "Vereador", "Prefeito"))
  nep <- le("nep_96_24") |> dplyr::filter(COD_UF == 33, CD_CARGO %in% c(11, 13)) |> ordinaria() |> dplyr::select(SG_UE, ano = ANO_ELEICAO, cargo, nep)
  ap <- le("ABS_98_24_pop_mun") |> dplyr::filter(SG_UF == "RJ", CD_CARGO %in% c(11, 13)) |> ordinaria() |> dplyr::transmute(SG_UE, ano = ANO_ELEICAO, cargo, aptos, id_municipio = as.numeric(id_municipio))
  for (d in list(nep, ap)) if (anyDuplicated(d[c("SG_UE", "ano", "cargo")])) stop("série do NEP: município × ano × cargo duplicado")
  dose <- calcular_dependencia(carregar_serie_s3(raiz), .janela_tratamento) |> adicionar_dose() |> dplyr::filter(sigla_uf == "RJ") |>
    dplyr::transmute(id_municipio, dep = perc_petrodependencia, alta = grau_alto(categoria_dose))
  b <- nep |> dplyr::left_join(ap, by = c("SG_UE", "ano", "cargo"), relationship = "one-to-one")
  sem <- sum(is.na(b$aptos)); if (sem > 5) stop("série do NEP: ", sem, " linhas sem eleitorado")
  b <- b |> dplyr::left_join(dose, by = "id_municipio", relationship = "many-to-one") |> dplyr::filter(!is.na(alta), !is.na(aptos)) |> dplyr::mutate(petro = as.integer(alta))
  r <- b |> dplyr::group_by(cargo, ano) |> dplyr::group_modify(function(d, k) {
    m <- stats::lm(nep ~ log(aptos) + petro, d); ci <- stats::confint(m)["petro", ]
    data.frame(est = stats::coef(m)[["petro"]], lo = ci[[1]], hi = ci[[2]], media_petro = mean(d$nep[d$petro == 1]), media_outros = mean(d$nep[d$petro == 0]), n = nrow(d), n_petro = sum(d$petro)) }) |> dplyr::ungroup()
  attr(r, "base") <- b; attr(r, "sem_eleitorado") <- sem; r
}

faz_fig_nep_serie <- function(s = serie_nep(), salvar = TRUE) {
  s$cargo <- factor(s$cargo, c("Vereador", "Prefeito"))
  p <- ggplot2::ggplot(s, ggplot2::aes(ano, est)) +
    ggplot2::geom_hline(yintercept = 0, colour = cor_referencia, linewidth = 0.4) +
    ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = 0.6, linewidth = 0.5, colour = cor_destaque) +
    ggplot2::geom_point(size = 2, colour = cor_destaque) +
    ggplot2::facet_wrap(~cargo, ncol = 1, scales = "free_y") +
    ggplot2::scale_x_continuous(breaks = sort(unique(s$ano))) + ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 2)) +
    labs_fig(x = "Eleição municipal", y = "Diferença no número efetivo de partidos",
             caption = "Fonte: TSE; ANP e Siconfi para a dependência. Nota: petrodependentes menos demais municípios do estado, entre\nmunicípios com eleitorado de mesmo tamanho; barras são intervalos de 95%. Os dois painéis têm escalas diferentes.") +
    tema_fig(base_size = 9.5)
  if (salvar) salva_fig(p, "cap9-nep-serie", width = 6.5, height = 4.8)
  p
}

# Diferença no NEP de prefeito levando em conta se o prefeito concorria à reeleição, 2008 a 2020 (eleições com a situação do
# prefeito no banco do cap. 5). Compara a mesma amostra sem e com o controle; intervalo por município (decisão do autor, 28/12/2026).
nep_prefeito_concorre <- function(b, raiz = raiz_projeto()) {
  e <- new.env(); load(file.path(raiz, "DADOS", "banco_modelo.Rda"), envir = e)
  sit <- dplyr::ungroup(e$banco_modelo) |> dplyr::filter(!is.na(situacao_candidato)) |>
    dplyr::transmute(id_municipio = as.numeric(id_municipio), ano = as.integer(ano_eleicao), concorre = as.integer(situacao_candidato %in% c(1, 2))) |>
    dplyr::distinct()
  if (anyDuplicated(sit[c("id_municipio", "ano")])) stop("situação do prefeito: município × ano com valores divergentes")
  j <- b[b$cargo == "Prefeito", ] |> dplyr::mutate(ano = as.integer(ano)) |> dplyr::inner_join(sit, by = c("id_municipio", "ano"), relationship = "one-to-one")
  dif <- function(fo, d) { m <- stats::lm(fo, d); e <- stats::coef(m)[["petro"]]; g <- length(unique(d$SG_UE))
    se <- sqrt(sandwich::vcovCL(m, cluster = d$SG_UE)["petro", "petro"]); q <- stats::qt(.975, g - 1); c(e, e - q * se, e + q * se) }
  base <- nep ~ log(aptos) * factor(ano) + petro
  list(sem = dif(base, j), com = dif(stats::update(base, . ~ . + concorre), j), nao_concorre = dif(base, j[j$concorre == 0, ]), concorre = dif(base, j[j$concorre == 1, ]), n = nrow(j))
}

# Números do capítulo citados no texto (R/00_numeros.R). *_medio: média das sete eleições, com intervalo por município.
numeros_cap9 <- function() {
  s <- serie_nep(); b <- attr(s, "base")
  v <- function(cg, a, col = "est") s[[col]][s$cargo == cg & s$ano == a]
  medio <- function(cg) { d <- b[b$cargo == cg, ]; m <- stats::lm(nep ~ log(aptos) * factor(ano) + petro, d)
    e <- stats::coef(m)[["petro"]]; se <- sqrt(sandwich::vcovCL(m, cluster = d$SG_UE)["petro", "petro"]); q <- stats::qt(.975, length(unique(d$SG_UE)) - 1); c(e, e - q * se, e + q * se) }
  source(file.path(raiz_projeto(), "R", "figuras", "08_fig_cap9.R"), local = TRUE)
  fr <- suppressMessages(prepara_ch9())$modelos$frag_vereador; k <- grep("petro", names(stats::coef(fr)))
  o <- list(nep_vereador = v("Vereador", 2024), nep_vereador_ic = c(v("Vereador", 2024, "lo"), v("Vereador", 2024, "hi")), nep_prefeito = v("Prefeito", 2024),
    nep_prefeito_ic = c(v("Prefeito", 2024, "lo"), v("Prefeito", 2024, "hi")), nep_vereador_2016 = v("Vereador", 2016), nep_vereador_2020 = v("Vereador", 2020),
    nep_media_petro = v("Vereador", 2024, "media_petro"), nep_media_outros = v("Vereador", 2024, "media_outros"), nep_pref_media_petro = v("Prefeito", 2024, "media_petro"), nep_pref_media_outros = v("Prefeito", 2024, "media_outros"),
    nep_vereador_medio = medio("Vereador"), nep_prefeito_medio = medio("Prefeito"), frag_vereador = stats::coef(fr)[[k]], frag_vereador_ic = unname(stats::confint(fr)[k, ]))
  pc <- nep_prefeito_concorre(b)
  o <- c(o, list(nep_pc_sem = pc$sem, nep_pc_com = pc$com, nep_pc_nao_concorre = pc$nao_concorre, nep_pc_concorre = pc$concorre, nep_pc_n = pc$n))
  # Travas da redação: se o dado mudar o quadro descrito no texto, o render para.
  stopifnot(all(s$est[s$cargo == "Prefeito"] < 0), o$nep_vereador_2016 > 0, o$nep_vereador_ic[2] < 0, o$nep_prefeito_medio[3] < 0, o$nep_vereador_medio[3] > 0, prod(o$frag_vereador_ic) < 0,
    abs(o$nep_pc_com[1] - o$nep_pc_sem[1]) < 0.05, o$nep_pc_com[3] < 0, o$nep_pc_nao_concorre[1] < o$nep_pc_concorre[1],
    o$nep_pc_nao_concorre[3] < 0, o$nep_pc_concorre[3] > 0)
  # Objeto que sustenta a frase "votos mais concentrados" no registro de afirmações (fora do git).
  sp <- s[s$cargo == "Prefeito", ]
  utils::write.csv(data.frame(ano = sp$ano, est = sp$est), file.path(raiz_projeto(), "DADOS", "objetos", "cap8_nep_prefeito.csv"), row.names = FALSE)
  o
}
