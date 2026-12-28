# R/figuras/20_fig_sistema_partidario.R
# Cap. 7 (08-competicao-partidaria.qmd): participação eleitoral e sistema partidário no Estado do Rio de Janeiro, eleições
# gerais de 1998 a 2026. Refaz, com os dados oficiais atuais, as figuras do estudo original (historico/relatorio_faperj_html/
# RIO_SISTEMA_PARTIDARIO/), que ficaram fora do livro na reescrita de junho de 2026.
#
# Dados: DADOS/objetos/rj_*.tsv, gerados por R/dados/11_sistema_partidario_rj.R (ficha FICHAS_EXTRACAO/tse.eleicoes_gerais_rj.md).
# Uso no capítulo: source(00_util); source(este); s <- dados_sistema_rj(); faz_fig_nep_rj(s) etc.
# Prévia de tudo: Rscript R/figuras/20_fig_sistema_partidario.R

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

.cargos_rj <- c("Presidente", "Governador", "Senador", "Deputado federal", "Deputado estadual")
.nota_rj <- function(nota, largura = 104) paste(strwrap(paste("Fonte: TSE (dados abertos), elaboração própria. Nota:", nota), largura), collapse = "\n")
.sem_eixo <- function(x = TRUE, y = FALSE) c(if (x) list(ggplot2::xlab(NULL)), if (y) list(ggplot2::ylab(NULL)))
.anos_rj <- seq(1998, 2026, 4)
.pal_seq_rj <- .pega("pal_sequencial"); .tema_mapa_rj <- .pega("tema_livro_mapa"); stopifnot(!is.null(.pal_seq_rj), !is.null(.tema_mapa_rj))

dados_sistema_rj <- function(raiz = raiz_projeto()) {
  le <- function(n) { f <- file.path(raiz, "DADOS", "objetos", paste0("rj_", n, ".tsv"))
    if (!file.exists(f)) stop("rode R/dados/11_sistema_partidario_rj.R: falta ", f); utils::read.delim(f, quote = "") }
  s <- lapply(c(votos = "votos_partido", cadeiras = "cadeiras", indices = "indices", volat = "volatilidade", cargo = "participacao_cargo",
                mun = "participacao_municipio", uf = "comparacao_uf", turno = "abstencao_turno"), le)
  for (k in c("indices", "volat", "cargo")) s[[k]]$cargo <- factor(s[[k]]$cargo, .cargos_rj)
  s$mun <- s$mun |> dplyr::mutate(pct_comparecimento = 100 * comparecimento / aptos, pct_brancos = 100 * brancos / comparecimento, pct_nulos = 100 * nulos / comparecimento)
  stopifnot(setequal(s$mun$ano, .anos_rj), nrow(s$mun) == 91 + 7 * 92, sum(s$cadeiras$cadeiras[s$cadeiras$cd_cargo == 7]) == 8 * 70)
  s
}

.pct <- function(x) paste0(fmt_num(x, 0), "%")
.salva_se <- function(p, nome, w, h, salvar) { if (salvar) salva_fig(p, nome, width = w, height = h); p }

# 1. Comparecimento por município ------------------------------------------------
faz_fig_comparecimento_rj <- function(s = dados_sistema_rj(), salvar = FALSE) {
  est <- s$cargo |> dplyr::filter(cargo == "Governador") |> dplyr::transmute(ano, pct = 100 * comparecimento / aptos)
  p <- ggplot(s$mun, aes(factor(ano), pct_comparecimento)) +
    geom_boxplot(outlier.shape = NA, width = 0.55, fill = "#D3E3EE", colour = "grey35", linewidth = 0.35) +
    geom_point(position = position_jitter(width = 0.16, height = 0, seed = 7), size = 0.6, alpha = 0.45, colour = "#2A66A0") +
    geom_point(data = est, aes(y = pct), shape = 23, size = 2.6, fill = pal_categorica[["Vermelho"]], colour = "white", stroke = 0.4) +
    scale_y_continuous(labels = .pct) +
    labs_fig(x = NULL, y = "Comparecimento (% dos eleitores aptos)",
      caption = .nota_rj("1º turno. Cada ponto é um município; a caixa vai do primeiro ao terceiro quartil, com a mediana no traço. O losango é o comparecimento do estado como um todo.")) +
    tema_fig(base_size = 10) + .sem_eixo()
  .salva_se(p, "cap7-comparecimento", 6.3, 3.9, salvar)
}

# 2, 4 e 6. Mapas por eleição ------------------------------------------------------
malha_rj <- function(raiz = raiz_projeto()) {
  f <- path.expand(file.path(raiz, "dados", "osf", "artigo_vertice", "bancos", "mapa_rj_2024.Rda")); if (!file.exists(f)) stop("malha ausente: ", f)
  .falta("sf"); loadNamespace("sf"); e <- new.env(); load(f, e); m <- get("mapa_rj_2024", e) |> dplyr::distinct(code_muni, .keep_all = TRUE) |> dplyr::select(code_muni, geom)
  crs <- "+proj=aea +lat_1=-21 +lat_2=-23.5 +lat_0=-22.2 +lon_0=-42.5 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs"
  m <- sf::st_simplify(sf::st_transform(sf::st_as_sf(m), crs), dTolerance = 300, preserveTopology = TRUE); stopifnot(nrow(m) == 92); m
}
.mapa_rj <- function(s, var, cortes, nome, rotulo, nota, salvar) {
  m <- malha_rj(); n <- length(cortes) - 1
  rot <- vapply(seq_len(n), function(i) if (i == 1) paste0("até ", cortes[2], "%") else if (i == n) paste0("mais de ", cortes[n], "%") else paste0(cortes[i], " a ", cortes[i + 1], "%"), "")
  sem <- "Município não instalado"
  d <- tidyr::expand_grid(code_muni = m$code_muni, ano = .anos_rj) |>
    dplyr::left_join(s$mun |> dplyr::select(code_muni = id_municipio, ano, v = dplyr::all_of(var)), by = c("code_muni", "ano"), relationship = "one-to-one")
  stopifnot(sum(is.na(d$v)) == 1)                       # só Mesquita, em 1998
  d$classe <- cut(d$v, cortes, labels = rot, include.lowest = TRUE); if (any(is.na(d$classe) & !is.na(d$v))) stop("valor fora das classes do mapa")
  d$classe <- factor(ifelse(is.na(d$classe), sem, as.character(d$classe)), c(rot, sem))
  cores <- setNames(c(grDevices::colorRampPalette(.pal_seq_rj)(n), "#BDBDBD"), c(rot, sem))
  p <- ggplot(dplyr::inner_join(m, d, by = "code_muni", relationship = "one-to-many")) + geom_sf(aes(fill = classe), colour = "white", linewidth = 0.08) +
    facet_wrap(~ano, ncol = 3) + scale_fill_manual(values = cores, name = rotulo, drop = FALSE) +
    labs_fig(caption = .nota_rj(nota)) + .tema_mapa_rj(base_size = 9.5) +
    guides(fill = guide_legend(ncol = 1, title.position = "top")) +
    theme(legend.position = "inside", legend.position.inside = c(0.70, 0.02), legend.justification = c(0, 0), legend.direction = "vertical",
          legend.key.size = grid::unit(0.38, "cm"), legend.text = element_text(size = rel(0.85)), strip.text = element_text(margin = margin(b = 1)), panel.spacing = grid::unit(0.15, "cm"))
  .salva_se(p, nome, 6.3, 5.3, salvar)
}
faz_mapa_comparecimento_rj <- function(s = dados_sistema_rj(), salvar = FALSE) .mapa_rj(s, "pct_comparecimento", c(60, 72, 76, 80, 84, 88, 93), "cap7-mapa-comparecimento",
  "Comparecimento", "1º turno. As classes são as mesmas em todas as eleições. Mesquita foi instalada depois da eleição de 1998.", salvar)
faz_mapa_brancos_rj <- function(s = dados_sistema_rj(), salvar = FALSE) .mapa_rj(s, "pct_brancos", c(0, 2, 4, 6, 8, 11), "cap7-mapa-brancos",
  "Votos em branco\npara governador", "1º turno, em % do comparecimento. As classes são as mesmas em todas as eleições. Mesquita foi instalada depois da eleição de 1998.", salvar)
faz_mapa_nulos_rj <- function(s = dados_sistema_rj(), salvar = FALSE) .mapa_rj(s, "pct_nulos", c(0, 5, 8, 11, 14, 18, 28), "cap7-mapa-nulos",
  "Votos nulos\npara governador", "1º turno, em % do comparecimento, com os votos anulados pela Justiça Eleitoral. Mesquita foi instalada depois da eleição de 1998.", salvar)

# 3, 5, 7 e 8. Séries por cargo, em painéis ------------------------------------------
.paineis_cargo <- function(d, y, eixo_y, nota, nome, rot = .pct, salvar, extra = NULL, quebras = .anos_rj, h = 4.1, passo = ggplot2::waiver()) {
  p <- ggplot(d, aes(ano, .data[[y]])) + geom_line(colour = cor_destaque, linewidth = 0.6) + geom_point(colour = cor_destaque, size = 1.6) + extra +
    facet_wrap(~cargo, ncol = 3) + scale_x_continuous(breaks = quebras, labels = function(x) sprintf("%02d", x %% 100)) +
    scale_y_continuous(labels = rot, limits = c(0, NA), breaks = passo, expand = expansion(mult = c(0, 0.08))) +
    labs_fig(x = "Eleição (ano, dois últimos dígitos)", y = eixo_y, caption = .nota_rj(nota)) + tema_fig(base_size = 10) + theme(panel.spacing = grid::unit(0.8, "lines"))
  .salva_se(p, nome, 6.3, h, salvar)
}
faz_fig_brancos_rj <- function(s = dados_sistema_rj(), salvar = FALSE) .paineis_cargo(s$cargo, "pct_brancos", "Votos em branco (% dos votos possíveis)",
  "1º turno. Votos possíveis são o comparecimento, multiplicado por dois nos anos em que cada eleitor escolheu dois senadores (2002, 2010, 2018 e 2026).", "cap7-brancos", salvar = salvar, passo = seq(0, 10, 2))
faz_fig_nulos_rj <- function(s = dados_sistema_rj(), salvar = FALSE) .paineis_cargo(s$cargo, "pct_nulos", "Votos nulos (% dos votos possíveis)",
  "1º turno. A linha inclui os votos anulados pela Justiça Eleitoral. O círculo vazado é só o voto nulo digitado na urna, que a fonte separa desde 2022. Votos possíveis como na figura anterior.", "cap7-nulos", salvar = salvar,
  extra = geom_point(data = s$cargo |> dplyr::filter(!is.na(pct_nulos_digitados)), aes(y = pct_nulos_digitados), shape = 21, fill = "white", colour = pal_categorica[["Vermelho"]], size = 1.9, stroke = 0.7))
faz_fig_volatilidade_rj <- function(s = dados_sistema_rj(), salvar = FALSE) .paineis_cargo(s$volat, "volatilidade", "Volatilidade eleitoral (0 a 100)",
  "índice de Pedersen no 1º turno, entre cada eleição e a anterior. Os votos de partidos fundidos ou incorporados no intervalo contam para o partido resultante.", "cap7-volatilidade", rot = function(x) fmt_num(x, 0), salvar = salvar, quebras = .anos_rj[-1])
faz_fig_nep_rj <- function(s = dados_sistema_rj(), salvar = FALSE) .paineis_cargo(s$indices, "nep_votos", "Número efetivo de partidos",
  "índice de Laakso e Taagepera sobre os votos válidos do 1º turno.", "cap7-nep", rot = function(x) fmt_num(x, 0), salvar = salvar)

# 9. Desproporcionalidade ----------------------------------------------------------------
.duas_linhas <- function(d, y, cores, eixo_y, rot, nota, nome, salvar, limites = c(0, NA), desloca = setNames(c(0, 0), names(cores))) {
  fim <- d |> dplyr::filter(ano == max(ano))
  p <- ggplot(d, aes(ano, .data[[y]], colour = grupo, linetype = grupo, shape = grupo)) + geom_line(linewidth = 0.7) + geom_point(size = 2.1) +
    geom_text(data = fim, aes(label = grupo), hjust = 0, nudge_x = 0.7, nudge_y = desloca[fim$grupo], lineheight = 0.9, size = 3.1, show.legend = FALSE) +
    scale_colour_manual(values = cores) + scale_linetype_manual(values = setNames(c("solid", "22"), names(cores))) + scale_shape_manual(values = setNames(c(16, 17), names(cores))) +
    scale_x_continuous(breaks = .anos_rj, expand = expansion(mult = c(0.03, 0.22))) + scale_y_continuous(labels = rot, limits = limites, expand = expansion(mult = c(0, 0.08))) +
    labs_fig(x = NULL, y = eixo_y, caption = .nota_rj(nota)) + tema_fig(base_size = 10) + theme(legend.position = "none") + .sem_eixo()
  .salva_se(p, nome, 6.3, 3.4, salvar)
}
faz_fig_desproporcionalidade_rj <- function(s = dados_sistema_rj(), salvar = FALSE) {
  d <- s$indices |> dplyr::filter(!is.na(desproporcionalidade)) |> dplyr::mutate(grupo = ifelse(cd_cargo == 7, "ALERJ", "Câmara dos\nDeputados"))
  .duas_linhas(d, "desproporcionalidade", c("ALERJ" = pal_categorica[["Azul"]], "Câmara dos\nDeputados" = pal_categorica[["Vermelho"]]), "Desproporcionalidade (0 a 100)", function(x) fmt_num(x, 0),
    "índice de Loosemore e Hanby, a metade da soma das diferenças entre a parcela de votos e a parcela de cadeiras de cada partido. Bancadas de 70 (ALERJ) e 46 cadeiras (Câmara).", "cap7-desproporcionalidade", salvar)
}

# 10. Cadeiras na ALERJ --------------------------------------------------------------------
.nomes_partido <- c(PMDB_MDB = "MDB (PMDB)", PR_PL = "PL (PR)", PT = "PT", PDT = "PDT", PSDB = "PSDB", PPB_PP = "PP (PPB)", PSB = "PSB", PFL_DEM = "DEM (PFL)", PSD55 = "PSD", PSOL = "PSOL", PSL = "PSL",
  PSC = "PSC", PMR_PRB_REPUBLICANOS = "Republicanos (PRB)", UNIAO = "União Brasil", SD = "Solidariedade", PTDOB_AVANTE = "Avante (PT do B)", PPS_CIDADANIA = "Cidadania (PPS)", PV = "PV")
cadeiras_alerj <- function(s = dados_sistema_rj(), minimo = 3L) {
  d <- s$cadeiras |> dplyr::filter(cd_cargo == 7) |> dplyr::mutate(partido = ifelse(partido == "PL1985", "PR_PL", partido)) |> dplyr::group_by(partido) |> dplyr::mutate(maior = max(cadeiras)) |> dplyr::ungroup()
  falta <- setdiff(d$partido[d$maior >= minimo], names(.nomes_partido)); if (length(falta)) stop("partido sem nome na tabela de cadeiras: ", paste(falta, collapse = ", "))
  d |> dplyr::mutate(nome = ifelse(maior >= minimo, .nomes_partido[partido], "Demais partidos")) |> dplyr::group_by(nome, ano) |> dplyr::summarise(cadeiras = sum(cadeiras), partidos = dplyr::n(), .groups = "drop")
}
faz_fig_cadeiras_rj <- function(s = dados_sistema_rj(), salvar = FALSE) {
  d <- cadeiras_alerj(s); stopifnot(all(tapply(d$cadeiras, d$ano, sum) == 70))
  ord <- d |> dplyr::group_by(nome) |> dplyr::summarise(t = sum(cadeiras)) |> dplyr::arrange(nome == "Demais partidos", dplyr::desc(t))
  g <- tidyr::complete(d, nome, ano, fill = list(cadeiras = 0L)) |> dplyr::mutate(nome = factor(nome, rev(ord$nome)), v = ifelse(cadeiras == 0, NA, cadeiras))
  p <- ggplot(g, aes(factor(ano), nome, fill = v)) + geom_tile(colour = "white", linewidth = 0.8) +
    geom_text(aes(label = ifelse(cadeiras == 0, "–", cadeiras), colour = !is.na(v) & v >= 10), size = 3) +
    scale_fill_gradientn(colours = .pal_seq_rj, na.value = "white", guide = "none") + scale_colour_manual(values = c("grey20", "white"), guide = "none") + scale_x_discrete(position = "top") +
    labs_fig(x = NULL, y = NULL, caption = .nota_rj("70 cadeiras por eleição, no resultado final do TSE. O nome anterior do partido vai entre parênteses; a linha do PL reúne o PL até 2006 e o PR, que o sucedeu. Em \"demais partidos\" estão as legendas que nunca elegeram três deputados.")) +
    tema_fig(base_size = 10) + theme(panel.grid = element_blank(), axis.line = element_blank(), axis.ticks = element_blank()) + .sem_eixo(y = TRUE)
  .salva_se(p, "cap7-cadeiras-alerj", 6.3, 5.6, salvar)
}

# 11. Fragmentação da ALERJ -------------------------------------------------------------------
faz_fig_fragmentacao_rj <- function(s = dados_sistema_rj(), salvar = FALSE) {
  d <- s$uf |> dplyr::mutate(frag = 1 - 1 / nep_cadeiras); d <- rbind(d |> dplyr::filter(uf == "RJ") |> dplyr::transmute(ano, grupo = "ALERJ", frag),
    d |> dplyr::group_by(ano) |> dplyr::summarise(frag = stats::median(frag)) |> dplyr::transmute(ano, grupo = "Mediana das\nassembleias", frag))
  .duas_linhas(d, "frag", c("ALERJ" = cor_destaque, "Mediana das\nassembleias" = cor_referencia), "Fragmentação das cadeiras (0 a 1)", function(x) fmt_num(x, 2),
    "índice de Rae sobre as cadeiras de cada partido. A mediana é a das 27\nassembleias, com a Câmara Legislativa do Distrito Federal. O eixo vertical não começa em zero.", "cap7-fragmentacao", salvar, limites = c(0.75, 0.95), desloca = c("ALERJ" = 0.006, "Mediana das\nassembleias" = -0.008))
}

# 12. O Rio entre os estados ---------------------------------------------------------------------
faz_fig_estados_rj <- function(s = dados_sistema_rj(), salvar = FALSE) {
  d <- s$uf |> dplyr::transmute(ano, uf, `Volatilidade eleitoral (0 a 100)` = volatilidade, `Número efetivo de partidos, em cadeiras` = nep_cadeiras, `Cadeiras do PT e do PSDB (%)` = pct_pt + pct_psdb) |>
    tidyr::pivot_longer(-c(ano, uf), names_to = "medida", values_to = "v") |> dplyr::mutate(medida = factor(medida, unique(medida))) |> dplyr::filter(!is.na(v))
  med <- d |> dplyr::group_by(medida, ano) |> dplyr::summarise(v = stats::median(v), .groups = "drop"); rj <- dplyr::filter(d, uf == "RJ")
  p <- ggplot(d, aes(ano, v)) + geom_point(data = dplyr::filter(d, uf != "RJ"), aes(colour = "Outros estados", shape = "Outros estados"), size = 1, alpha = 0.75, position = position_jitter(width = 0.35, height = 0, seed = 7)) +
    geom_line(data = med, aes(linetype = "Mediana"), colour = "grey25", linewidth = 0.5) + geom_line(data = rj, colour = pal_categorica[["Vermelho"]], linewidth = 0.6) +
    geom_point(data = rj, aes(colour = "Rio de Janeiro", shape = "Rio de Janeiro"), size = 2.2) + facet_wrap(~medida, ncol = 1, scales = "free_y") +
    scale_colour_manual(values = c("Rio de Janeiro" = pal_categorica[["Vermelho"]], "Outros estados" = "grey62"), name = NULL, breaks = c("Rio de Janeiro", "Outros estados")) +
    scale_shape_manual(values = c("Rio de Janeiro" = 17, "Outros estados" = 16), name = NULL, breaks = c("Rio de Janeiro", "Outros estados")) + scale_linetype_manual(values = c("Mediana" = "22"), name = NULL) +
    scale_x_continuous(breaks = .anos_rj) + scale_y_continuous(labels = function(x) fmt_num(x, 0), limits = c(0, NA), expand = expansion(mult = c(0, 0.06))) +
    labs_fig(x = NULL, y = NULL, caption = .nota_rj("eleições para as assembleias estaduais e a Câmara Legislativa do Distrito Federal, 27 unidades. A volatilidade começa em 2002 e não tem o Maranhão em 2022 e 2026, porque faltam os votos de 2022.")) + tema_fig(base_size = 10) + .sem_eixo(y = TRUE)
  .salva_se(p, "cap7-rio-estados", 6.3, 6.6, salvar)
}

# Tabelas -------------------------------------------------------------------------------------------
tab_participacao_rj <- function(s = dados_sistema_rj()) s$cargo |> dplyr::arrange(cargo, ano) |> dplyr::transmute(Cargo = as.character(cargo), `Eleição` = ano,
  `Abstenção` = fmt_num(pct_abstencao, 1), `Brancos` = fmt_num(pct_brancos, 1), `Nulos` = fmt_num(pct_nulos, 1), `Nulos digitados` = ifelse(is.na(pct_nulos_digitados), "–", fmt_num(pct_nulos_digitados, 1)))
# largura fixa de colunas só no PDF, para o cabeçalho quebrar em duas linhas
larguras_pdf <- function(k, colunas, larguras) {
  if (knitr::is_latex_output()) for (i in seq_along(colunas)) k <- kableExtra::column_spec(k, colunas[i], width = larguras[i])
  k
}

tab_indices_rj <- function(s = dados_sistema_rj()) { v <- s$volat |> dplyr::select(cd_cargo, ano, volatilidade); f <- function(x, d) ifelse(is.na(x), "–", fmt_num(x, d))
  s$indices |> dplyr::left_join(v, by = c("cd_cargo", "ano"), relationship = "one-to-one") |> dplyr::arrange(cargo, ano) |> dplyr::transmute(Cargo = as.character(cargo), `Eleição` = ano,
    `NEP em votos` = f(nep_votos, 1), `Volatilidade` = f(volatilidade, 1), `NEP em cadeiras` = f(nep_cadeiras, 1), `Fragmentação` = f(fragmentacao, 3), `Desproporcionalidade` = f(desproporcionalidade, 1), `Partidos com cadeira` = f(n_partidos_cadeira, 0)) }

# Números do texto do capítulo ------------------------------------------------------------------------
.pega_regioes_rj <- function(id) { p <- utils::read.delim(file.path(raiz_projeto(), "R/dados/ponte_regioes.tsv"), encoding = "UTF-8"); x <- p$mesorregiao[match(id, p$id_municipio)]; stopifnot(!anyNA(x)); x }
numeros_cap7 <- function() {
  s <- dados_sistema_rj(); G <- "Governador"; S <- "Senador"; P <- "Presidente"; DF <- "Deputado federal"; DE <- "Deputado estadual"
  cg <- function(col, c, a) { x <- s$cargo[[col]][s$cargo$cargo == c & s$cargo$ano == a]; stopifnot(length(x) == 1, !is.na(x)); x }
  ix <- function(col, c, a) { x <- s$indices[[col]][s$indices$cargo == c & s$indices$ano == a]; stopifnot(length(x) == 1, !is.na(x)); x }
  vo <- function(c, a = NULL) { x <- s$volat$volatilidade[s$volat$cargo == c & (if (is.null(a)) TRUE else s$volat$ano == a)]; stopifnot(length(x) > 0, !anyNA(x)); x }
  cad <- function(p, a, c = 7) { x <- s$cadeiras$cadeiras[s$cadeiras$cd_cargo == c & s$cadeiras$ano == a & s$cadeiras$partido %in% p]; if (length(x)) sum(x) else 0L }
  mu <- function(m, col, a) { x <- s$mun[[col]][s$mun$municipio == m & s$mun$ano == a]; stopifnot(length(x) == 1); x }
  u <- s$uf |> dplyr::mutate(pp = pct_pt + pct_psdb) |> dplyr::group_by(ano) |> dplyr::mutate(pos_vol = rank(-volatilidade, ties.method = "min", na.last = "keep"), n_vol = sum(!is.na(volatilidade)),
    pos_nep = rank(-nep_cadeiras, ties.method = "min"), med_pp = stats::median(pp), med_vol = stats::median(volatilidade, na.rm = TRUE)) |> dplyr::ungroup() |> dplyr::filter(uf == "RJ")
  uf <- function(col, a) { x <- u[[col]][u$ano == a]; stopifnot(length(x) == 1, !is.na(x)); x }
  ab <- function(c, a, t) { x <- s$turno$pct_abstencao[s$turno$cargo == c & s$turno$ano == a & s$turno$turno == t]; stopifnot(length(x) == 1); x }
  PL <- c("PL1985", "PR_PL")
  o <- list(comp_2002 = 100 - cg("pct_abstencao", G, 2002), comp_2018 = 100 - cg("pct_abstencao", G, 2018), comp_2026 = 100 - cg("pct_abstencao", G, 2026),
    comp_min_2026 = min(s$mun$pct_comparecimento[s$mun$ano == 2026]), comp_max_2026 = max(s$mun$pct_comparecimento[s$mun$ano == 2026]),
    abst_pres_2026_1 = ab(P, 2026, 1), abst_pres_2026_2 = ab(P, 2026, 2),
    br_pres_2026 = cg("pct_brancos", P, 2026), br_sen_2026 = cg("pct_brancos", S, 2026), br_depfed_2002 = cg("pct_brancos", DF, 2002), br_depfed_2014 = cg("pct_brancos", DF, 2014), br_depfed_2026 = cg("pct_brancos", DF, 2026),
    nu_gov_2002 = cg("pct_nulos", G, 2002), nu_gov_2018 = cg("pct_nulos", G, 2018), nu_gov_2026 = cg("pct_nulos", G, 2026), nu_gov_2026_dig = cg("pct_nulos_digitados", G, 2026),
    nu_sen_2022 = cg("pct_nulos", S, 2022), nu_sen_2022_dig = cg("pct_nulos_digitados", S, 2022), nu_depest_2002 = cg("pct_nulos", DE, 2002), nu_depest_2018 = cg("pct_nulos", DE, 2018), nu_depest_2026 = cg("pct_nulos", DE, 2026),
    nu_campos_2026 = mu("Campos dos Goytacazes", "pct_nulos", 2026), nu_campos_2026_dig = 100 * mu("Campos dos Goytacazes", "nulos_digitados", 2026) / mu("Campos dos Goytacazes", "comparecimento", 2026),
    vol_gov = range(vo(G)), vol_sen = range(vo(S)), vol_depfed = range(vo(DF)), vol_depest = range(vo(DE)), vol_pres_2018 = vo(P, 2018), vol_pres_2026 = vo(P, 2026), vol_gov_2022 = vo(G, 2022), vol_gov_2026 = vo(G, 2026), vol_depest_2026 = vo(DE, 2026),
    nep_gov = range(s$indices$nep_votos[s$indices$cargo == G]), nep_gov_2018 = ix("nep_votos", G, 2018), nep_gov_2026 = ix("nep_votos", G, 2026), nep_depest_1998 = ix("nep_votos", DE, 1998), nep_depest_2018 = ix("nep_votos", DE, 2018), nep_depest_2026 = ix("nep_votos", DE, 2026),
    nep_depfed_2006 = ix("nep_votos", DF, 2006), nep_depfed_2026 = ix("nep_votos", DF, 2026),
    desp_alerj = range(s$indices$desproporcionalidade[s$indices$cargo == DE]), desp_camara = range(s$indices$desproporcionalidade[s$indices$cargo == DF]),
    psdb_1998 = cad("PSDB", 1998), psdb_1998_cam = cad("PSDB", 1998, 6), psdb_2002 = cad("PSDB", 2002), psdb_2022 = cad("PSDB", 2022), pmdb_2006 = cad("PMDB_MDB", 2006), pmdb_2014 = cad("PMDB_MDB", 2014), mdb_2018 = cad("PMDB_MDB", 2018), mdb_2026 = cad("PMDB_MDB", 2026),
    psl_2014 = cad("PSL", 2014), psl_2018 = cad("PSL", 2018), pl_2018 = cad(PL, 2018), pl_2022 = cad(PL, 2022), pl_2026 = cad(PL, 2026), pt_1998 = cad("PT", 1998), pt_2002 = cad("PT", 2002), pt_2018 = cad("PT", 2018), pt_2026 = cad("PT", 2026), psb_1998 = cad("PSB", 1998), psb_2002 = cad("PSB", 2002), psb_2006 = cad("PSB", 2006), pdt_1998 = cad("PDT", 1998), pdt_2002 = cad("PDT", 2002),
    npart_1998 = ix("n_partidos_cadeira", DE, 1998), npart_2018 = ix("n_partidos_cadeira", DE, 2018), npart_2026 = ix("n_partidos_cadeira", DE, 2026), frag_1998 = ix("fragmentacao", DE, 1998), frag_2018 = ix("fragmentacao", DE, 2018), frag_2026 = ix("fragmentacao", DE, 2026),
    uf_vol_pos_2002 = uf("pos_vol", 2002), uf_vol_pos_2026 = uf("pos_vol", 2026), uf_vol_n_2026 = uf("n_vol", 2026), uf_vol_med_2026 = uf("med_vol", 2026), uf_nep_pos_2018 = uf("pos_nep", 2018), uf_nep_pos_2026 = uf("pos_nep", 2026),
    uf_pp_1998 = uf("pp", 1998), uf_pp_2010 = uf("pp", 2010), uf_pp_2018 = uf("pp", 2018), uf_pp_2026 = uf("pp", 2026), uf_med_pp_1998 = uf("med_pp", 1998), uf_med_pp_2010 = uf("med_pp", 2010), uf_med_pp_2018 = uf("med_pp", 2018), uf_med_pp_2026 = uf("med_pp", 2026))
  vp <- s$votos; gv <- function(a, p = NULL) { x <- vp[vp$cd_cargo == 3 & vp$ano == a, ]; if (is.null(p)) max(x$pct) else sum(x$pct[x$sigla %in% p]) }
  mb <- 100 * s$mun$brancos / s$mun$comparecimento; rg <- .pega_regioes_rj(s$mun$id_municipio)
  corte_br <- 8; n8 <- s$mun$ano == 2010 & mb > corte_br; n18 <- s$mun$ano == 2026 & s$mun$pct_nulos > 18
  o <- c(o, list(br_gov_1022 = range(s$cargo$pct_brancos[s$cargo$cargo == G & s$cargo$ano %in% 2010:2022]), gov_max_2018 = gv(2018), gov_pl_psd_2026 = gv(2026, c("PL", "PSD")), br_corte = corte_br, br8_n_2010 = sum(n8), br8_norte_2010 = sum(n8 & rg == "Norte Fluminense"), br8_noroeste_2010 = sum(n8 & rg == "Noroeste Fluminense"), nu_sfidelis_2026 = mu("São Fidélis", "pct_nulos", 2026)))
  c80 <- tapply(s$mun$pct_comparecimento > 80, s$mun$ano, mean); b4 <- tapply(mb < 4, s$mun$ano, mean)
  stopifnot(setequal(s$mun$municipio[n18], c("Campos dos Goytacazes", "São Fidélis")), all(c80[c("2002", "2006")] > 0.9), which.min(c80) == 6, b4[["2002"]] > 0.9, max(s$indices$desproporcionalidade[s$indices$cargo == DE]) < 12, max(vo(G)) > 90, max(vo(S)) > 90, mean(c(vo(DF), vo(DE)) < 35) > 0.8, gv(2026, c("PL", "PSD")) > 90)
  # Travas da redação: se o dado mudar o quadro descrito no texto, o render para.
  d2 <- s$turno |> dplyr::select(ano, turno, cargo, pct_abstencao) |> tidyr::pivot_wider(names_from = turno, values_from = pct_abstencao, names_prefix = "t") |> dplyr::filter(!is.na(t2))
  alt <- s$indices |> dplyr::filter(!is.na(desproporcionalidade)) |> dplyr::select(ano, cd_cargo, desproporcionalidade) |> tidyr::pivot_wider(names_from = cd_cargo, values_from = desproporcionalidade)
  cc <- s$cargo; menor <- vapply(split(cc, cc$ano), function(z) as.character(z$cargo[which.min(z$pct_brancos)]), "")
  stopifnot(which.max(s$cargo$pct_abstencao[s$cargo$cargo == G]) == 6, all((d2$t2 > d2$t1) == (d2$ano <= 2018)), all(menor == P), all(alt[["6"]] > alt[["7"]]), min(vo(G)) > max(vo(DF), vo(DE)), min(vo(S)) > max(vo(DF), vo(DE)),
    which.max(s$indices$nep_votos[s$indices$cargo == DE]) == 6, which.max(s$indices$fragmentacao[s$indices$cargo == DE]) == 6, all(u$pp[u$ano %in% 2002:2022] < u$med_pp[u$ano %in% 2002:2022]), u$pp[u$ano == 1998] > u$med_pp[u$ano == 1998])
  stats::setNames(o, paste0("c7_", names(o)))
}

faz_fig_cap7 <- function() {
  s <- dados_sistema_rj()
  for (f in list(faz_fig_comparecimento_rj, faz_mapa_comparecimento_rj, faz_fig_brancos_rj, faz_mapa_brancos_rj, faz_fig_nulos_rj, faz_mapa_nulos_rj, faz_fig_volatilidade_rj,
                 faz_fig_nep_rj, faz_fig_desproporcionalidade_rj, faz_fig_cadeiras_rj, faz_fig_fragmentacao_rj, faz_fig_estados_rj)) f(s, salvar = TRUE)
}
if (sys.nframe() == 0L) faz_fig_cap7()
