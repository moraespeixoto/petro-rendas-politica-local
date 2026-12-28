# R/figuras/23_fig_petrorendas_saude.R
# Caps. 3 e 4: o dinheiro do petróleo por região, estado, mesorregião e município, a receita de impostos dos municípios e a despesa em saúde dos municípios
# fluminenses. Refaz as figuras do estudo original (historico/relatorio_faperj_html/02-Petro_dependencia.Rmd e 03-Gastos_sociais.Rmd), agora com a série da ANP do
# livro (2005-2020) no lugar do FINBRA e com os indicadores do SIOPS (R/dados/12_saude_impostos_siops.R). Valores em R$ de jan/2023 (R/deflator_ipca.R).
# Uso nos capítulos: p <- dados_petrorendas(); faz_fig_*(p) | q <- dados_saude_rj(); faz_fig_*(q)

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

.nota_ps <- function(fonte, nota, larg = 106) paste(strwrap(paste0("Fonte: ", fonte, " Nota: ", nota), larg), collapse = "\n")
.anp <- "ANP (royalties e participações especiais), série do livro."
.siops <- "SIOPS (indicadores municipais)."
.ord_meso <- c("Norte Fluminense", "Baixadas Litorâneas", "Metropolitana do Rio de Janeiro", "Sul Fluminense", "Centro Fluminense", "Noroeste Fluminense")
.pal_meso <- function() { v <- c(unname(.pega("pal_categorica")[["Vermelho"]]), "#E69F00", unname(.pega("pal_categorica")[["Azul"]]), "#009E73", "#7A7A7A", "#7B3F98"); stats::setNames(v, .ord_meso) }
.curto_meso <- c("Norte Fluminense" = "Norte", "Baixadas Litorâneas" = "Baixadas", "Metropolitana do Rio de Janeiro" = "Metropolitana", "Sul Fluminense" = "Sul", "Centro Fluminense" = "Centro", "Noroeste Fluminense" = "Noroeste")
.lin_meso <- c("solid", "longdash", "solid", "dashed", "dotted", "dotdash"); .for_meso <- c(16, 17, 15, 18, 1, 2)
.regioes <- function(raiz) { g <- utils::read.delim(file.path(raiz, "R", "dados", "ponte_regioes.tsv"), colClasses = "character"); stopifnot(nrow(g) == 5570L, !anyDuplicated(g$id_municipio)); g }
.choque <- function() ggplot2::geom_vline(xintercept = 2014, linetype = "dashed", colour = "grey55", linewidth = 0.35)

dados_petrorendas <- function(raiz = raiz_projeto()) {
  source(file.path(raiz, "R", "00_tratamento.R"), local = TRUE); source(file.path(raiz, "R", "deflator_ipca.R"), local = TRUE)
  nomes <- utils::read.delim(file.path(raiz, "R", "dados", "ponte_municipios.tsv"), colClasses = "character")
  s <- carregar_serie_s3(raiz) |> dplyr::ungroup() |> dplyr::transmute(id_municipio = as.character(id_municipio), ano = as.integer(ano), rendas = rendas_petroleo, dependencia = 100 * dependencia)
  if (max(s$dependencia, na.rm = TRUE) > 100.5) s$dependencia <- s$dependencia / 100   # a série pode vir em % ou em fração
  n <- nrow(s); s <- s |> dplyr::inner_join(.regioes(raiz), by = "id_municipio", relationship = "many-to-one") |> dplyr::inner_join(nomes[c("id_municipio", "municipio")], by = "id_municipio", relationship = "many-to-one") |>
    dplyr::inner_join(deflator_ipca, by = "ano", relationship = "many-to-one") |> dplyr::mutate(real = rendas * fator_ipca)
  stopifnot(nrow(s) == n, !anyNA(s$real), !anyDuplicated(s[c("id_municipio", "ano")]), max(s$dependencia, na.rm = TRUE) > 20)
  dose <- calcular_dependencia(carregar_serie_s3(raiz), 2009:2013) |> adicionar_dose() |> dplyr::ungroup(); alto <- as.character(dose$id_municipio[grau_alto(dose$categoria_dose) %in% TRUE])
  list(s = s, dep_rj = s |> dplyr::filter(sigla_uf == "RJ", id_municipio %in% alto), alto = alto, ext = as.character(dose$id_municipio[dose$categoria_dose %in% "Ext. Alta"]))
}

# ---- cap. 3: Brasil ----
faz_fig_petro_regioes <- function(p = dados_petrorendas(), salvar = FALSE) {
  d <- p$s |> dplyr::group_by(ano, regiao) |> dplyr::summarise(v = sum(real) / 1e9, .groups = "drop") |> dplyr::mutate(regiao = factor(regiao, c("Sudeste", "Nordeste", "Sul", "Norte", "Centro-Oeste")))
  g <- ggplot(d, aes(ano, v)) + .choque() + geom_line(colour = cor_destaque, linewidth = 0.7) + geom_point(colour = cor_destaque, size = 1.1) + facet_wrap(~regiao, nrow = 1) +
    scale_x_continuous(breaks = c(2005, 2013, 2020), expand = expansion(mult = 0.12)) + scale_y_continuous(breaks = seq(0, 12, 3), limits = c(0, NA)) +
    labs_fig(x = NULL, y = "R$ bilhões (jan/2023)", caption = .nota_ps(.anp, "soma dos pagamentos aos municípios de cada região, deflacionada pelo IPCA. A linha tracejada marca 2014, ano do choque de preço.")) + tema_fig(base_size = 9.5) + ggplot2::xlab(NULL)
  if (salvar) salva_fig(g, "cap3-petro-regioes", width = 6.3, height = 2.9); g
}
faz_fig_petro_ufs <- function(p = dados_petrorendas(), salvar = FALSE) {
  niv <- c("Rio de Janeiro", "Espírito Santo", "São Paulo", "Bahia", "Demais estados"); cod <- c(RJ = niv[1], ES = niv[2], SP = niv[3], BA = niv[4])
  d <- p$s |> dplyr::mutate(uf = dplyr::coalesce(unname(cod[sigla_uf]), niv[5])) |> dplyr::group_by(ano, uf) |> dplyr::summarise(v = sum(real), .groups = "drop_last") |> dplyr::mutate(pct = 100 * v / sum(v), uf = factor(uf, niv)) |> dplyr::ungroup()
  cores <- stats::setNames(c(unname(.pega("pal_categorica")[["Azul"]]), "#E69F00", unname(.pega("pal_categorica")[["Vermelho"]]), "#009E73", "#7A7A7A"), niv)
  g <- ggplot(d, aes(ano, pct, colour = uf, linetype = uf, shape = uf)) + .choque() + geom_line(linewidth = 0.7) + geom_point(size = 1.7) + scale_colour_manual(values = cores) + scale_linetype_manual(values = c("solid", "longdash", "dashed", "dotted", "dotdash")) + scale_shape_manual(values = c(16, 17, 15, 1, 2)) +
    scale_x_continuous(breaks = seq(2005, 2020, 3)) + scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) + guides(colour = guide_legend(nrow = 2)) +
    labs_fig(x = NULL, y = "Parcela das petro-rendas municipais", colour = NULL, linetype = NULL, shape = NULL, caption = .nota_ps(.anp, "parcela dos municípios de cada estado no total pago aos municípios brasileiros no ano. A linha tracejada marca 2014.")) + tema_fig(base_size = 10) + theme(legend.position = "top", legend.title = element_blank()) + ggplot2::xlab(NULL)
  if (salvar) salva_fig(g, "cap3-petro-ufs", width = 6.1, height = 4.2); g
}
faz_fig_petro_maiores <- function(p = dados_petrorendas(), salvar = FALSE) {
  top <- p$s |> dplyr::group_by(id_municipio, municipio, sigla_uf) |> dplyr::summarise(t = sum(real), .groups = "drop") |> dplyr::slice_max(t, n = 10); stopifnot(nrow(top) == 10)
  d <- p$s |> dplyr::filter(id_municipio %in% top$id_municipio) |> dplyr::mutate(rot = paste0(municipio, " (", sigla_uf, ")"), rot = factor(rot, paste0(top$municipio, " (", top$sigla_uf, ")")))
  g <- ggplot(d, aes(ano, real / 1e6)) + .choque() + geom_line(colour = cor_destaque, linewidth = 0.65) + geom_point(colour = cor_destaque, size = 0.9) + facet_wrap(~rot, ncol = 5, labeller = ggplot2::label_wrap_gen(17)) + scale_x_continuous(breaks = c(2005, 2013, 2020), expand = expansion(mult = 0.12)) +
    scale_y_continuous(labels = function(x) fmt_num(x, 0), limits = c(0, NA)) + labs_fig(x = NULL, y = "R$ milhões (jan/2023)", caption = .nota_ps(.anp, "os dez municípios com maior soma recebida entre 2005 e 2020, em ordem decrescente. Valores deflacionados pelo IPCA. A linha tracejada marca 2014.")) +
    tema_fig(base_size = 9.5) + ggplot2::xlab(NULL) + ggplot2::theme(strip.clip = "off")
  if (salvar) salva_fig(g, "cap3-petro-maiores", width = 6.5, height = 4.3); g
}
# ---- cap. 3: Rio de Janeiro ----
faz_fig_petro_mesorregioes <- function(p = dados_petrorendas(), salvar = FALSE) {
  d <- p$s |> dplyr::filter(sigla_uf == "RJ") |> dplyr::group_by(ano, mesorregiao) |> dplyr::summarise(v = sum(real) / 1e9, .groups = "drop"); stopifnot(dplyr::n_distinct(d$mesorregiao) == 6)
  marica <- p$s |> dplyr::filter(municipio == "Maricá", sigla_uf == "RJ") |> dplyr::transmute(ano, v = real / 1e9, quem = "Maricá"); stopifnot(nrow(marica) == 16)
  lv <- c("Estado do Rio de Janeiro", .ord_meso); d <- dplyr::bind_rows(d, d |> dplyr::group_by(ano) |> dplyr::summarise(v = sum(v)) |> dplyr::mutate(mesorregiao = lv[1])) |> dplyr::mutate(quem = "Total", painel = factor(mesorregiao, lv))
  m <- marica |> dplyr::mutate(painel = factor("Metropolitana do Rio de Janeiro", lv)); m$quem <- "Só Maricá"
  um <- dplyr::bind_rows(d |> dplyr::select(ano, v, quem, painel), m) |> dplyr::mutate(bloco = painel)
  des <- function(x, ncol, passo) ggplot(x, aes(ano, v, colour = quem, linetype = quem)) + .choque() + geom_line(linewidth = 0.7) + geom_point(size = 1) + facet_wrap(~painel, ncol = ncol, labeller = ggplot2::as_labeller(c("Estado do Rio de Janeiro" = "Estado do Rio", .curto_meso))) + scale_colour_manual(values = c("Total" = unname(cor_destaque), "Só Maricá" = unname(.pega("pal_categorica")[["Vermelho"]])), limits = c("Total", "Só Maricá")) +
    scale_linetype_manual(values = c("Total" = "solid", "Só Maricá" = "dashed"), limits = c("Total", "Só Maricá")) + scale_x_continuous(breaks = c(2005, 2013, 2020), expand = expansion(mult = 0.12)) + scale_y_continuous(breaks = seq(0, 10, passo), limits = c(0, NA)) + tema_fig(base_size = 9.5)
  a <- des(um |> dplyr::filter(painel == lv[1]), 1, 2) + labs_fig(x = NULL, y = "R$ bilhões (jan/2023)") + ggplot2::xlab(NULL) + theme(legend.position = "none")
  b <- des(um |> dplyr::filter(painel != lv[1]), 3, 1) + labs_fig(x = NULL, y = NULL, colour = NULL, linetype = NULL) + ggplot2::xlab(NULL) + ggplot2::ylab(NULL) + theme(legend.position = "top", legend.title = element_blank())
  g <- patchwork::wrap_plots(a, b, widths = c(1, 2.6)) + patchwork::plot_annotation(caption = .nota_ps(.anp, "soma dos municípios. O estado tem escala própria; as seis mesorregiões do IBGE (Norte Fluminense, Baixadas Litorâneas, Metropolitana do Rio de Janeiro, Sul, Centro e Noroeste Fluminense) dividem a mesma escala. A linha tracejada vertical marca 2014."), theme = theme(plot.caption = element_text(size = 7.6, colour = "grey45", hjust = 0))); if (salvar) salva_fig(g, "cap3-petro-mesorregioes", width = 6.5, height = 4.2); g
}
faz_fig_petro_dependencia_rj <- function(p = dados_petrorendas(), anos = c(2013, 2016, 2020), salvar = FALSE) {
  d <- p$dep_rj |> dplyr::filter(ano %in% anos) |> dplyr::mutate(ano = factor(ano, anos)); ord <- d |> dplyr::filter(ano == anos[1]) |> dplyr::arrange(dependencia) |> dplyr::pull(municipio); d$municipio <- factor(d$municipio, ord); stopifnot(!anyNA(d$municipio))
  faixa <- d |> dplyr::group_by(municipio) |> dplyr::summarise(a = min(dependencia, na.rm = TRUE), b = max(dependencia, na.rm = TRUE))
  g <- ggplot(d, aes(dependencia, municipio)) + geom_segment(data = faixa, aes(x = a, xend = b, y = municipio, yend = municipio), inherit.aes = FALSE, colour = "grey78", linewidth = 0.6) + geom_point(aes(colour = ano, shape = ano), size = 2.3, na.rm = TRUE) +
    scale_colour_manual(values = stats::setNames(c("#0B3D6B", unname(.pega("pal_categorica")[["Vermelho"]]), "#7BA9CA"), anos)) + scale_shape_manual(values = c(16, 17, 15)) + scale_x_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA), expand = expansion(mult = c(0.01, 0.04))) +
    labs_fig(x = "Petro-rendas na receita orçamentária", y = NULL, colour = NULL, shape = NULL, caption = .nota_ps("ANP e Tesouro Nacional (SICONFI), série do livro.", "municípios fluminenses de dose Alta ou Ext. Alta (média de 2009 a 2013), em ordem da dependência em 2013. Sem ponto, a receita do ano não foi declarada ou não passou na validação.", 92)) +
    tema_fig(base_size = 9.5) + theme(legend.position = "top", legend.title = element_blank(), panel.grid.major.y = element_blank()) + ggplot2::ylab(NULL)
  if (salvar) salva_fig(g, "cap3-petro-dependencia-rj", width = 6.1, height = 5.4); g
}
tab_petro_dependentes_rj <- function(p = dados_petrorendas(), anos = 2013:2020) {
  t <- p$dep_rj |> dplyr::filter(ano %in% anos) |> dplyr::transmute(municipio, ano, mi = real / 1e6) |> tidyr::pivot_wider(names_from = ano, values_from = mi) |> dplyr::mutate(q = 100 * (`2016` / `2013` - 1), f = 100 * (`2020` / `2013` - 1)) |> dplyr::arrange(dplyr::desc(`2013`))
  o <- data.frame(t$municipio, lapply(as.character(anos), \(a) fmt_num(t[[a]], 0)), fmt_num(t$q, 0), fmt_num(t$f, 0), check.names = FALSE); names(o) <- c("Município", anos, "2013–2016 (%)", "2013–2020 (%)"); o
}

# ---- cap. 4: impostos (Brasil) e saúde (RJ) ----
dados_saude_rj <- function(raiz = raiz_projeto()) {
  source(file.path(raiz, "R", "00_tratamento.R"), local = TRUE); source(file.path(raiz, "R", "deflator_ipca.R"), local = TRUE)
  ler <- function(n) { f <- file.path(raiz, "DADOS", "objetos", n); if (!file.exists(f)) stop("rode R/dados/12_saude_impostos_siops.R: ausente ", f); utils::read.csv(f, colClasses = c(id_municipio = "character")) }
  pop <- carregar_populacao_censos(raiz) |> dplyr::ungroup() |> dplyr::transmute(id_municipio = as.character(id_municipio), ano = as.integer(ano), pop = pop_censo)
  rj <- ler("siops_rj_municipio_ano.csv") |> dplyr::left_join(deflator_ipca, by = "ano", relationship = "many-to-one") |> dplyr::left_join(pop, by = c("id_municipio", "ano"), relationship = "one-to-one"); stopifnot(nrow(rj) == 920, !anyNA(rj$pop), !anyNA(rj$fator_ipca))
  imp <- ler("siops_impostos_municipio_ano.csv") |> dplyr::left_join(pop, by = c("id_municipio", "ano"), relationship = "one-to-one")
  fx <- c("Até 5 mil", "5 a 10 mil", "10 a 20 mil", "20 a 50 mil", "50 a 100 mil", "100 a 500 mil", "Mais de 500 mil"); imp$porte <- cut(imp$pop, c(0, 5e3, 1e4, 2e4, 5e4, 1e5, 5e5, Inf), labels = fx)
  list(rj = rj, imp = imp, portes = fx)
}
faz_fig_impostos_regiao <- function(q = dados_saude_rj(), salvar = FALSE) {
  lv <- c("Sudeste", "Centro-Oeste", "Sul", "Norte", "Nordeste", "Brasil"); m <- q$imp |> dplyr::filter(!is.na(pp_impostos))
  d <- dplyr::bind_rows(m |> dplyr::group_by(ano, g = regiao) |> dplyr::summarise(v = mean(pp_impostos), .groups = "drop"), m |> dplyr::group_by(ano) |> dplyr::summarise(v = mean(pp_impostos)) |> dplyr::mutate(g = "Brasil")) |> dplyr::mutate(g = factor(g, lv))
  g <- ggplot(d, aes(ano, v, colour = g, linetype = g, shape = g)) + geom_line(linewidth = 0.7) + geom_point(size = 1.6) + scale_colour_manual(values = stats::setNames(c(unname(.pega("pal_categorica")[["Azul"]]), "#E69F00", "#009E73", "#7B3F98", unname(.pega("pal_categorica")[["Vermelho"]]), "black"), lv)) +
    scale_linetype_manual(values = c("solid", "longdash", "dashed", "dotdash", "dotted", "solid")) + scale_shape_manual(values = c(16, 17, 15, 1, 2, 4)) + scale_x_continuous(breaks = seq(2006, 2019, 2)) + scale_y_continuous(labels = function(x) paste0(x, "%"), breaks = seq(0, 10, 2), limits = c(0, NA)) +
    labs_fig(x = NULL, y = "Impostos na receita total", colour = NULL, linetype = NULL, shape = NULL, caption = .nota_ps(.siops, "média simples dos municípios da região. Receita total sem as deduções. Municípios sem declaração no ano ficam de fora.")) + tema_fig(base_size = 10) + theme(legend.position = "top", legend.title = element_blank()) + ggplot2::xlab(NULL)
  if (salvar) salva_fig(g, "cap4-impostos-regiao", width = 6.1, height = 4.1); g
}
faz_fig_impostos_porte <- function(q = dados_saude_rj(), salvar = FALSE) {
  d <- q$imp |> dplyr::filter(!is.na(pp_impostos), !is.na(porte)) |> dplyr::group_by(ano, porte) |> dplyr::summarise(v = mean(pp_impostos), .groups = "drop"); fim <- d |> dplyr::filter(ano == max(ano))
  rampa <- stats::setNames(grDevices::colorRampPalette(c("#8DB8D6", "#2A66A0", "#06263F"))(7), q$portes)
  g <- ggplot(d, aes(ano, v, colour = porte)) + geom_line(linewidth = 0.7) + geom_point(size = 1.2) + ggrepel::geom_text_repel(data = fim, aes(label = porte), hjust = 0, nudge_x = 0.4, direction = "y", size = 2.8, segment.colour = "grey80", min.segment.length = 0.1, seed = 1) + scale_colour_manual(values = rampa, guide = "none") +
    scale_x_continuous(breaks = seq(2006, 2019, 2), expand = expansion(mult = c(0.02, 0.24))) + scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, NA)) +
    labs_fig(x = NULL, y = "Impostos na receita total", caption = .nota_ps("SIOPS (indicadores municipais); IBGE (Censos, população interpolada).", "média simples dos municípios de cada faixa de habitantes no ano. Receita total sem as deduções.")) + tema_fig(base_size = 10) + ggplot2::xlab(NULL)
  if (salvar) salva_fig(g, "cap4-impostos-porte", width = 6.1, height = 4.2); g
}
.meso_saude <- function(q) q$rj |> dplyr::mutate(propria_r = propria * fator_ipca, total_r = total * fator_ipca)
faz_fig_saude_propria_rj <- function(q = dados_saude_rj(), salvar = FALSE) {
  r <- .meso_saude(q); tot <- r |> dplyr::group_by(ano) |> dplyr::summarise(v = sum(propria_r) / 1e9)
  pc <- r |> dplyr::group_by(ano, mesorregiao) |> dplyr::summarise(v = mean(propria_r / pop), .groups = "drop") |> dplyr::mutate(m = factor(mesorregiao, .ord_meso))
  a <- ggplot(tot, aes(ano, v)) + .choque() + geom_line(colour = cor_destaque, linewidth = 0.7) + geom_point(colour = cor_destaque, size = 1.4) + scale_x_continuous(breaks = c(2009, 2014, 2018)) + scale_y_continuous(breaks = seq(0, 10, 2), limits = c(0, NA)) + labs_fig(x = NULL, y = "R$ bilhões (jan/2023)", subtitle = "Soma do estado") + tema_fig(base_size = 9.5) + ggplot2::xlab(NULL)
  b <- ggplot(pc, aes(ano, v, colour = m, linetype = m, shape = m)) + .choque() + geom_line(linewidth = 0.7) + geom_point(size = 1.6) + scale_colour_manual(values = .pal_meso(), labels = .curto_meso) + scale_linetype_manual(values = stats::setNames(.lin_meso, .ord_meso), labels = .curto_meso) + scale_shape_manual(values = stats::setNames(.for_meso, .ord_meso), labels = .curto_meso) +
    scale_x_continuous(breaks = c(2009, 2012, 2015, 2018)) + scale_y_continuous(labels = function(x) fmt_num(x, 0), limits = c(0, NA)) + labs_fig(x = NULL, y = "R$ por habitante (jan/2023)", subtitle = "Média por mesorregião", colour = NULL, linetype = NULL, shape = NULL) + tema_fig(base_size = 9.5) + theme(legend.position = "right", legend.direction = "vertical", legend.title = element_blank()) + guides(colour = guide_legend(ncol = 1), linetype = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) + ggplot2::xlab(NULL)
  g <- patchwork::wrap_plots(a, b, widths = c(1, 1.5)) + patchwork::plot_annotation(caption = .nota_ps("SIOPS (despesa com recursos próprios); IBGE (Censos, população interpolada).", "valores deflacionados pelo IPCA. À direita, média simples dos municípios. A linha tracejada marca 2014."), theme = theme(plot.caption = element_text(size = 7.6, colour = "grey45", hjust = 0)))
  if (salvar) salva_fig(g, "cap4-saude-propria", width = 6.5, height = 3.7); g
}
tab_saude_propria_meso <- function(q = dados_saude_rj(), anos = 2013:2018) {
  t <- .meso_saude(q) |> dplyr::filter(ano %in% anos) |> dplyr::group_by(mesorregiao, ano) |> dplyr::summarise(v = sum(propria_r) / 1e6, .groups = "drop"); t <- dplyr::bind_rows(t, t |> dplyr::group_by(ano) |> dplyr::summarise(v = sum(v)) |> dplyr::mutate(mesorregiao = "Estado do Rio de Janeiro"))
  w <- t |> tidyr::pivot_wider(names_from = ano, values_from = v) |> dplyr::mutate(var = 100 * (.data[[as.character(max(anos))]] / .data[[as.character(min(anos))]] - 1)); w <- w[match(c(.ord_meso, "Estado do Rio de Janeiro"), w$mesorregiao), ]
  o <- data.frame(w$mesorregiao, lapply(as.character(anos), \(a) fmt_num(w[[a]], 0)), fmt_num(w$var, 1), check.names = FALSE); names(o) <- c("Mesorregião", anos, paste0(min(anos), "–", max(anos), " (%)")); o
}
.rub <- c(pp_pessoal = "Pessoal", pp_terceiros = "Serviços de terceiros", outros = "Outros gastos", pp_medicamentos = "Medicamentos", pp_investimentos = "Investimentos")
.composicao <- function(q, a) { d <- q$rj |> dplyr::filter(ano == a); stopifnot(!anyNA(d[c("pp_pessoal", "pp_terceiros", "pp_medicamentos", "pp_investimentos")])); d |> dplyr::mutate(outros = 100 - pp_pessoal - pp_terceiros - pp_medicamentos - pp_investimentos) }
faz_fig_saude_composicao <- function(q = dados_saude_rj(), a = 2018, salvar = FALSE) {
  d <- .composicao(q, a); lv <- c("Estado do Rio de Janeiro", .ord_meso)
  m <- dplyr::bind_rows(d |> dplyr::mutate(g = lv[1]), d |> dplyr::mutate(g = mesorregiao)) |> dplyr::group_by(g) |> dplyr::summarise(dplyr::across(dplyr::all_of(names(.rub)), mean)) |> tidyr::pivot_longer(-g) |> dplyr::mutate(name = factor(.rub[name], rev(.rub)), g = factor(g, rev(lv)))
  stopifnot(all(abs(tapply(m$value, m$g, sum) - 100) < 1e-6)); cores <- stats::setNames(c("#0B3D6B", "#4F87B5", "#D9D9D9", "#E69F00", unname(.pega("pal_categorica")[["Vermelho"]])), .rub)
  g <- ggplot(m, aes(value, g, fill = name)) + geom_col(width = 0.68, colour = "white", linewidth = 0.3) + geom_text(aes(label = ifelse(value >= 6, fmt_num(value, 0), ""), colour = name %in% c("Pessoal", "Serviços de terceiros")), position = position_stack(vjust = 0.5), size = 2.8) + scale_colour_manual(values = c("grey15", "white"), guide = "none") +
    scale_fill_manual(values = cores, breaks = unname(.rub), labels = unname(.rub)) + scale_x_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.02))) + guides(fill = guide_legend(nrow = 2)) +
    labs_fig(x = "Parcela da despesa em saúde", y = NULL, fill = NULL, caption = .nota_ps(.siops, sprintf("média simples das parcelas dos municípios em %d. Rótulos só nas parcelas de 6%% ou mais. Outros gastos: o que resta da despesa total.", a), 92)) + tema_fig(base_size = 9.5) + theme(legend.position = "top", legend.title = element_blank(), panel.grid.major.y = element_blank()) + ggplot2::ylab(NULL)
  if (salvar) salva_fig(g, "cap4-saude-composicao", width = 6.2, height = 3.8); g
}
.comp_pc <- function(q, anos = 2013:2018) q$rj |> dplyr::filter(ano %in% anos) |> dplyr::transmute(id_municipio, mesorregiao, ano, k = total * fator_ipca / pop, ab = atencao_basica * fator_ipca / pop, pp_pessoal, pp_terceiros, pp_investimentos, pp_medicamentos) |>
  dplyr::transmute(id_municipio, mesorregiao, ano, `Atenção básica` = ab, Pessoal = k * pp_pessoal / 100, `Serviços de terceiros` = k * pp_terceiros / 100, Investimentos = k * pp_investimentos / 100, Medicamentos = k * pp_medicamentos / 100) |>
  tidyr::pivot_longer(-c(id_municipio, mesorregiao, ano), names_to = "area", values_to = "v")
faz_fig_saude_areas <- function(q = dados_saude_rj(), salvar = FALSE) {
  ar <- c("Pessoal", "Serviços de terceiros", "Atenção básica", "Medicamentos", "Investimentos"); d <- .comp_pc(q) |> dplyr::filter(!is.na(v)) |> dplyr::group_by(mesorregiao, ano, area) |> dplyr::summarise(v = mean(v), .groups = "drop") |> dplyr::mutate(area = factor(area, ar), m = factor(mesorregiao, .ord_meso))
  g <- ggplot(d, aes(ano, v, colour = m, linetype = m, shape = m)) + .choque() + geom_line(linewidth = 0.6) + geom_point(size = 1.4) + facet_wrap(~area, ncol = 3, scales = "free_y") + scale_colour_manual(values = .pal_meso(), labels = .curto_meso) + scale_linetype_manual(values = stats::setNames(.lin_meso, .ord_meso), labels = .curto_meso) + scale_shape_manual(values = stats::setNames(.for_meso, .ord_meso), labels = .curto_meso) +
    scale_x_continuous(breaks = c(2013, 2015, 2017)) + scale_y_continuous(labels = function(x) fmt_num(x, 0), limits = c(0, NA)) + labs_fig(x = NULL, y = "R$ por habitante (jan/2023)", colour = NULL, linetype = NULL, shape = NULL, caption = .nota_ps("SIOPS; SICONFI (atenção básica, despesa empenhada); IBGE (população interpolada dos Censos).", "média simples dos municípios. Cada painel tem a sua escala. A atenção básica é um recorte por função e inclui parte das outras quatro despesas. A linha tracejada marca 2014.")) +
    tema_fig(base_size = 9.5) + theme(legend.position = "inside", legend.position.inside = c(0.8, 0.2), legend.direction = "vertical", legend.title = element_blank(), legend.key.width = grid::unit(1.5, "lines")) + guides(colour = guide_legend(ncol = 1), linetype = guide_legend(ncol = 1), shape = guide_legend(ncol = 1)) + ggplot2::xlab(NULL)
  if (salvar) salva_fig(g, "cap4-saude-areas", width = 6.5, height = 4.7); g
}
# municípios fluminenses de dose Alta ou Ext. Alta (média de 2009 a 2013) x os demais: petro-rendas e despesa própria em saúde por habitante
.petro_saude <- function(p, q) { d <- .meso_saude(q) |> dplyr::inner_join(p$s |> dplyr::select(id_municipio, ano, real), by = c("id_municipio", "ano"), relationship = "one-to-one"); stopifnot(nrow(d) == 920)
  d |> dplyr::transmute(id_municipio, municipio, ano, g = factor(ifelse(id_municipio %in% p$alto, "Petrodependentes", "Demais"), c("Petrodependentes", "Demais")), petro = real / pop, saude = propria_r / pop) }
.sem_anp <- c("Areal", "Comendador Levy Gasparian", "Paraíba do Sul", "Sapucaia", "Três Rios")
.cor_dep <- function() c("Petrodependentes" = unname(.pega("pal_categorica")[["Vermelho"]]), "Demais" = unname(.pega("pal_categorica")[["Azul"]]))
faz_fig_saude_dependentes <- function(q = dados_saude_rj(), p = dados_petrorendas(), salvar = FALSE) {
  v <- c(petro = "Petro-rendas", saude = "Saúde, recursos próprios"); d <- .petro_saude(p, q) |> tidyr::pivot_longer(c(petro, saude)) |> dplyr::group_by(g, ano, name) |> dplyr::summarise(m = mean(value), .groups = "drop") |> dplyr::mutate(name = factor(v[name], v))
  g <- ggplot(d, aes(ano, m, colour = g, linetype = g, shape = g)) + .choque() + geom_line(linewidth = 0.7) + geom_point(size = 1.7) + facet_wrap(~name, scales = "free_y") + scale_colour_manual(name = NULL, values = .cor_dep()) + scale_linetype_manual(name = NULL, values = c("solid", "longdash")) + scale_shape_manual(name = NULL, values = c(16, 17)) +
    scale_x_continuous(breaks = c(2009, 2012, 2015, 2018)) + scale_y_continuous(labels = function(x) fmt_num(x, 0), limits = c(0, NA)) + labs_fig(x = NULL, y = "R$ por habitante (jan/2023)", caption = .nota_ps("ANP; SIOPS; IBGE (Censos, população interpolada).", sprintf("média simples dos %d municípios fluminenses de dose Alta ou Ext. Alta (2009 a 2013) e dos outros %d. Cada painel tem a sua escala. A linha tracejada marca 2014.", length(unique(p$dep_rj$id_municipio)), 92L - length(unique(p$dep_rj$id_municipio))))) +
    tema_fig(base_size = 9.5) + theme(legend.position = "top", legend.title = element_blank()) + ggplot2::xlab(NULL)
  if (salvar) salva_fig(g, "cap4-saude-dependentes", width = 6.3, height = 3.6); g
}
faz_fig_saude_dispersao <- function(q = dados_saude_rj(), p = dados_petrorendas(), anos = c(2013, 2016, 2018), salvar = FALSE) {
  d <- .petro_saude(p, q) |> dplyr::filter(ano %in% anos); sem <- d |> dplyr::filter(petro <= 0) |> dplyr::distinct(municipio) |> dplyr::pull(municipio); stopifnot(setequal(sem, .sem_anp), all(d$saude > 0)); d <- d |> dplyr::filter(petro > 0)
  g <- ggplot(d, aes(petro, saude, colour = g, shape = g)) + geom_point(size = 1.7, alpha = 0.8) + facet_wrap(~ano) + scale_x_log10(breaks = c(30, 300, 3000), labels = function(x) fmt_num(x, 0)) + scale_y_log10(breaks = c(250, 500, 1000, 2000, 4000), labels = function(x) fmt_num(x, 0)) + scale_colour_manual(name = NULL, values = .cor_dep()) + scale_shape_manual(name = NULL, values = c(16, 2)) +
    labs_fig(x = "Petro-rendas por habitante (R$ de jan/2023, escala log)", y = "Saúde, recursos próprios\n(R$ por habitante, escala log)", caption = .nota_ps("ANP; SIOPS; IBGE (Censos, população interpolada).", paste0("cada ponto é um município fluminense. Petrodependentes: dose Alta ou Ext. Alta na média de 2009 a 2013. Ficam de fora, por não receberem da ANP, ", paste(.sem_anp[1:4], collapse = ", "), " e ", .sem_anp[5], "."))) + tema_fig(base_size = 9.5) + theme(legend.position = "top", legend.title = element_blank())
  if (salvar) salva_fig(g, "cap4-saude-dispersao", width = 6.3, height = 3.5); g
}
numeros_petro_saude <- function(p = dados_petrorendas(), q = dados_saude_rj()) {
  s <- p$s; bi <- function(f, a) sum(s$real[f & s$ano == a]) / 1e9; todos <- rep(TRUE, nrow(s)); rj <- s$sigla_uf == "RJ"; pc <- function(f, a) 100 * bi(f, a) / bi(todos, a)
  mi <- function(m, a) { v <- s$real[rj & s$municipio == m & s$ano == a] / 1e6; stopifnot(length(v) == 1); v }; dp <- function(m, a) { v <- s$dependencia[rj & s$municipio == m & s$ano == a]; stopifnot(length(v) == 1, !is.na(v)); v }
  me <- function(m, a) bi(rj & s$mesorregiao == m, a); N <- "Norte Fluminense"; M <- "Metropolitana do Rio de Janeiro"; B <- "Baixadas Litorâneas"; va <- function(x, y) 100 * (y / x - 1)
  top <- s |> dplyr::group_by(id_municipio, sigla_uf) |> dplyr::summarise(t = sum(real), .groups = "drop") |> dplyr::slice_max(t, n = 10)
  r <- .meso_saude(q); so <- function(a, m = NULL) { x <- r[r$ano == a & (if (is.null(m)) TRUE else r$mesorregiao == m), ]; sum(x$propria_r) / 1e9 }; ph <- function(a, m) { x <- r[r$ano == a & r$mesorregiao == m, ]; mean(x$propria_r / x$pop) }
  im <- q$imp |> dplyr::filter(!is.na(pp_impostos)); ig <- function(a, g) mean(im$pp_impostos[im$ano == a & im$regiao == g]); ip <- function(a, g) mean(im$pp_impostos[im$ano == a & im$porte %in% g]); co <- .composicao(q, 2018); ar <- .comp_pc(q) |> dplyr::filter(!is.na(v)); av <- function(a, m, k) mean(ar$v[ar$ano == a & ar$mesorregiao == m & ar$area == k])
  dep <- p$dep_rj; cai <- dep |> dplyr::filter(ano %in% c(2013, 2016)) |> dplyr::select(municipio, ano, real) |> tidyr::pivot_wider(names_from = ano, values_from = real)
  o <- list(se_2013 = pc(s$regiao == "Sudeste", 2013), se_min = min(sapply(2005:2020, \(a) pc(s$regiao == "Sudeste", a))), se_bi_2014 = bi(s$regiao == "Sudeste", 2014), se_bi_2016 = bi(s$regiao == "Sudeste", 2016), ne_bi_2013 = bi(s$regiao == "Nordeste", 2013),
    rj_2005 = pc(rj, 2005), rj_2016 = pc(rj, 2016), rj_2020 = pc(rj, 2020), sp_2005 = pc(s$sigla_uf == "SP", 2005), sp_2017 = pc(s$sigla_uf == "SP", 2017), es_2005 = pc(s$sigla_uf == "ES", 2005), es_2015 = pc(s$sigla_uf == "ES", 2015),
    top10_rj = sum(top$sigla_uf == "RJ"), rj_bi_2013 = bi(rj, 2013), rj_bi_2016 = bi(rj, 2016), rj_bi_2020 = bi(rj, 2020), rj_var_1316 = va(bi(rj, 2013), bi(rj, 2016)), norte_2013 = me(N, 2013), norte_2016 = me(N, 2016), norte_2020 = me(N, 2020), metro_2013 = me(M, 2013), metro_2016 = me(M, 2016), metro_2020 = me(M, 2020), baix_2013 = me(B, 2013), baix_2016 = me(B, 2016),
    marica_2013 = mi("Maricá", 2013), marica_2020 = mi("Maricá", 2020), campos_2013 = mi("Campos dos Goytacazes", 2013), campos_2016 = mi("Campos dos Goytacazes", 2016), campos_2020 = mi("Campos dos Goytacazes", 2020), campos_var_1320 = va(mi("Campos dos Goytacazes", 2013), mi("Campos dos Goytacazes", 2020)), niteroi_2013 = mi("Niterói", 2013), niteroi_2020 = mi("Niterói", 2020),
    dep_campos_2009 = dp("Campos dos Goytacazes", 2009), dep_campos_2013 = dp("Campos dos Goytacazes", 2013), dep_campos_2020 = dp("Campos dos Goytacazes", 2020), dep_sjb_2013 = dp("São João da Barra", 2013), dep_sjb_2020 = dp("São João da Barra", 2020), dep_marica_2013 = dp("Maricá", 2013), dep_marica_2020 = dp("Maricá", 2020), n_dep_rj = nrow(cai), n_dep_metade = sum(cai$`2016` < cai$`2013` / 2), n_dep_caem = sum(cai$`2016` < cai$`2013`),
    imp_co_2014 = ig(2014, "Centro-Oeste"), imp_ne_2014 = ig(2014, "Nordeste"), imp_br_2014 = mean(im$pp_impostos[im$ano == 2014]), imp_br_2016 = mean(im$pp_impostos[im$ano == 2016]), imp_br_2019 = mean(im$pp_impostos[im$ano == 2019]), imp_ate5_2019 = ip(2019, "Até 5 mil"), imp_mais500_2019 = ip(2019, "Mais de 500 mil"), pct_ate20 = 100 * mean(im$porte[im$ano == 2019 & !is.na(im$porte)] %in% q$portes[1:3]),
    sp_2009 = so(2009), sp_2014 = so(2014), sp_2018 = so(2018), sp_var_1418 = va(so(2014), so(2018)), sp_baix_var = va(so(2013, B), so(2018, B)), sp_norte_var = va(so(2013, N), so(2018, N)), sp_metro_var = va(so(2013, M), so(2018, M)), ph_norte_2014 = ph(2014, N), ph_norte_2017 = ph(2017, N), ph_norte_2018 = ph(2018, N), ph_metro_2014 = ph(2014, M), ph_metro_2018 = ph(2018, M), ph_sul_2014 = ph(2014, "Sul Fluminense"), ph_sul_2018 = ph(2018, "Sul Fluminense"),
    comp_pessoal = mean(co$pp_pessoal), comp_terceiros = mean(co$pp_terceiros), comp_med = mean(co$pp_medicamentos), comp_inv = mean(co$pp_investimentos), comp_pes_norte = mean(co$pp_pessoal[co$mesorregiao == N]), comp_ter_sul = mean(co$pp_terceiros[co$mesorregiao == "Sul Fluminense"]), pes_norte_2014 = av(2014, N, "Pessoal"), pes_norte_2017 = av(2017, N, "Pessoal"), ab_norte_2014 = av(2014, N, "Atenção básica"), ab_norte_2018 = av(2018, N, "Atenção básica"), ab_sul_2013 = av(2013, "Sul Fluminense", "Atenção básica"), ab_sul_2018 = av(2018, "Sul Fluminense", "Atenção básica"))
  x <- .petro_saude(p, q); mg <- function(v, a, g) mean(x[[v]][x$ano == a & x$g == g]); P <- "Petrodependentes"; Q <- "Demais"; rk <- function(a, f = TRUE) with(x[x$ano == a & x$petro > 0 & f, ], stats::cor(log(petro), log(saude)))
  dl <- x |> dplyr::filter(ano %in% c(2014, 2016)) |> dplyr::group_by(id_municipio, g) |> dplyr::summarise(dv = 100 * (saude[ano == 2016] / saude[ano == 2014] - 1), .groups = "drop")
  o <- c(o, list(gp_petro_2013 = mg("petro", 2013, P), gp_petro_2016 = mg("petro", 2016, P), gp_saude_2014 = mg("saude", 2014, P), gp_saude_2016 = mg("saude", 2016, P), gp_saude_2018 = mg("saude", 2018, P), gd_saude_2014 = mg("saude", 2014, Q), gd_saude_2016 = mg("saude", 2016, Q), gd_saude_2018 = mg("saude", 2018, Q),
    gp_var = va(mg("saude", 2014, P), mg("saude", 2016, P)), gd_var = va(mg("saude", 2014, Q), mg("saude", 2016, Q)), gp_petro_var = va(mg("petro", 2014, P), mg("petro", 2016, P)), gp_med_mun = stats::median(dl$dv[dl$g == P]), gd_med_mun = stats::median(dl$dv[dl$g == Q]), cor_2013 = rk(2013), cor_2016 = rk(2016), cor_2018 = rk(2018)))
  # o que a prosa afirma sem número
  stopifnot(o$n_dep_caem == o$n_dep_rj - 1, o$marica_2020 > 5 * o$marica_2013, o$metro_2020 > o$norte_2020, o$metro_2013 < o$norte_2013, o$se_min > 80, o$sp_metro_var < 0, o$sp_norte_var < 0, o$sp_baix_var < 0,
    all(sapply(2006:2019, \(a) which.min(sapply(c("Sudeste", "Centro-Oeste", "Sul", "Norte", "Nordeste"), \(g) ig(a, g)))) == 5), ph(2014, N) == max(sapply(.ord_meso, \(m) ph(2014, m))), ph(2018, N) == max(sapply(.ord_meso, \(m) ph(2018, m))))
  # onde ficam os municípios de dose Alta e Ext. Alta (cap. 4: dados, confundidor e recorte geográfico)
  al <- s |> dplyr::filter(id_municipio %in% p$alto) |> dplyr::distinct(id_municipio, sigla_uf); ja <- s$id_municipio %in% p$alto & s$ano %in% 2009:2013; uf <- sort(table(al$sigla_uf), decreasing = TRUE)
  o <- c(o, list(ext = length(p$ext), ext_rj = sum(al$id_municipio %in% p$ext & al$sigla_uf == "RJ"), alto_rj_pct = 100 * sum(s$real[ja & rj]) / sum(s$real[ja])))
  stopifnot(all(p$ext %in% p$alto), nrow(al) == length(p$alto), length(uf) == 12, names(uf)[1] == "RJ", setequal(names(uf)[1:5], c("RJ", "RN", "ES", "SE", "BA")), uf[["BA"]] > uf[[6]], o$alto_rj_pct > 50)
  # travas das frases dos caps. 3 e 4 que não têm valor inline; Campos também no cap. 6
  sc <- sapply(2005:2020, \(a) mi("Campos dos Goytacazes", a)); names(sc) <- 2005:2020; stopifnot(names(which.min(sc)) == "2020", all(sc[c("2016", "2017", "2018", "2019", "2020")] < sc["2013"] / 2), sc["2018"] > sc["2016"], sc["2019"] < sc["2018"])
  rgs <- c("Sudeste", "Centro-Oeste", "Sul", "Norte", "Nordeste"); q16 <- cai$`2016` / cai$`2013`; names(q16) <- cai$municipio
  r20 <- function(m) mi(m, 2020) / mi(m, 2013); cm <- co |> dplyr::group_by(mesorregiao) |> dplyr::summarise(k = mean(pp_pessoal + pp_terceiros))
  stopifnot(max(sapply(2006:2019, \(a) sapply(rgs, \(g) ig(a, g)))) < 10, all(sapply(2006:2019, \(a) sapply(setdiff(unique(as.character(stats::na.omit(im$porte))), "Mais de 500 mil"), \(g) ip(a, g))) < 25),
    all(sapply(.ord_meso, \(m) which.max(sapply(2009:2018, \(a) ph(a, m)))) %in% 5:6), setequal(unique(r$mesorregiao[r$id_municipio %in% p$alto]), .ord_meso), all(cm$k > 70 & cm$k < 80),
    setequal(names(sort(q16))[1:3], c("Cabo Frio", "Rio das Ostras", "Campos dos Goytacazes")), all(sapply(c("Campos dos Goytacazes", "Macaé", "Rio das Ostras", "Cabo Frio", "São João da Barra"), r20) < 1), all(sapply(c("Quissamã", "Armação dos Búzios"), r20) > 0.8),
    so(2014, B) < so(2013, B), so(2015, B) < so(2014, B), so(2016, B) < so(2015, B), so(2014, N) > so(2013, N), all(sapply(.ord_meso, \(m) so(2018, m) < so(2013, m))), dp("Maricá", 2020) == max(dep$dependencia[dep$ano == 2020]))
  stats::setNames(o, paste0("ps_", names(o)))
}

faz_fig_recuperadas_cap3_cap4 <- function() { p <- dados_petrorendas(); q <- dados_saude_rj(); for (f in list(faz_fig_petro_regioes, faz_fig_petro_ufs, faz_fig_petro_maiores, faz_fig_petro_mesorregioes, faz_fig_petro_dependencia_rj)) f(p, salvar = TRUE)
  for (f in list(faz_fig_impostos_regiao, faz_fig_impostos_porte, faz_fig_saude_propria_rj, faz_fig_saude_composicao, faz_fig_saude_areas)) f(q, salvar = TRUE); faz_fig_saude_dependentes(q, p, salvar = TRUE); faz_fig_saude_dispersao(q, p, salvar = TRUE); invisible(list(p, q)) }
if (sys.nframe() == 0L) { o <- faz_fig_recuperadas_cap3_cap4(); print(tab_petro_dependentes_rj(o[[1]])); print(tab_saude_propria_meso(o[[2]])) }
