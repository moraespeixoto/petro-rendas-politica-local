# R/figuras/21_fig_hgpe_campos.R
# Cap. 6 (07-campos-goytacazes.qmd): temas do horário eleitoral na televisão, eleição de 2020 em Campos dos Goytacazes. Refaz as
# seis figuras de temas do estudo original (historico/relatorio_faperj_html/05-Estudos_caso.Rmd), ausentes do livro desde junho
# de 2026: a de temas gerais e as cinco de candidatos, estas reunidas numa só, com a mesma ordem de temas.
#
# Dados: HGPE/banco-HGPE.csv (codificação dos autores; uma linha por candidato e dia, uma coluna por tema, valor = número de
# menções no programa noturno). A unidade é a MENÇÃO, e não o tempo de TV.
# Uso no capítulo: h <- dados_hgpe(); faz_fig_hgpe_temas(h); faz_fig_hgpe_candidatos(h)

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

.temas_hgpe <- c(A_1 = "Governo atual, crítica", A_2 = "Governo atual, elogio", A_3 = "Governos anteriores, crítica", A_4 = "Governos anteriores, elogio", A_5 = "Assistência social",
  A_6 = "Capacidade profissional", A_7 = "Venda do futuro", A_8 = "Ligação com políticos", A_9 = "Ligação com o partido", A_10 = "Corrupção", A_11 = "Educação", A_12 = "Emprego e renda",
  A_13 = "Família", A_14 = "Lazer", A_15 = "Moradia", A_16 = "Pagamento de dívidas", A_17 = "Queda da arrecadação", A_18 = "Saúde", A_19 = "Transporte", A_20 = "Religião",
  A_21 = "Política de gênero", A_22 = "Cultura", A_23 = "Covid-19", A_24 = "Saneamento básico", A_25 = "Infraestrutura", A_26 = "Pesquisa eleitoral", A_27 = "Ligação com o Legislativo",
  A_28 = "Falta de capacidade profissional", A_29 = "Servidores públicos", A_30 = "Agricultura", A_31 = "Segurança pública", A_32 = "Turismo")
.cand_hgpe <- c("Wladimir Garotinho" = "Wladimir\nGarotinho", "Caio Viana" = "Caio\nVianna", "Rafael Diniz" = "Rafael\nDiniz", "Dr. Bruno" = "Dr. Bruno", "Professora Natália" = "Professora\nNatália")

dados_hgpe <- function(raiz = raiz_projeto()) {
  f <- file.path(raiz, "dados", "osf", "Relatorio Faperj", "HGPE", "banco-HGPE.csv"); if (!file.exists(f)) stop("base do horário eleitoral ausente: ", f)
  b <- utils::read.csv(f, check.names = FALSE, encoding = "UTF-8"); stopifnot(all(names(.temas_hgpe) %in% names(b)), nrow(b) == 164, length(unique(b$Data)) == 37)
  b$cand <- trimws(b$Candidatos); stopifnot(setequal(b$cand, names(.cand_hgpe)))
  d <- b |> dplyr::select(cand, turno = Turno, dplyr::all_of(names(.temas_hgpe))) |> tidyr::pivot_longer(-c(cand, turno), names_to = "k", values_to = "n") |>
    dplyr::mutate(n = dplyr::coalesce(as.numeric(n), 0), tema = .temas_hgpe[k])
  g <- d |> dplyr::group_by(tema) |> dplyr::summarise(n = sum(n), .groups = "drop") |> dplyr::mutate(pct = 100 * n / sum(n)) |> dplyr::arrange(dplyr::desc(n), tema)
  p <- d |> dplyr::group_by(cand, tema) |> dplyr::summarise(n = sum(n), .groups = "drop_last") |> dplyr::mutate(pct = 100 * n / sum(n), total = sum(n)) |> dplyr::ungroup()
  list(geral = g, cand = p, total = sum(g$n), dias = length(unique(b$Data)))
}
.nota_hgpe <- function(x) paste(strwrap(paste("Fonte: horário eleitoral noturno na TV, codificação dos autores. Nota:", x), 104), collapse = "\n")

faz_fig_hgpe_temas <- function(h = dados_hgpe(), salvar = FALSE) {
  g <- h$geral |> dplyr::mutate(tema = factor(tema, rev(tema)))
  p <- ggplot(g, aes(pct, tema)) + geom_segment(aes(x = 0, xend = pct, yend = tema), colour = "grey75", linewidth = 0.4) + geom_point(colour = cor_destaque, size = 1.9) +
    geom_text(aes(label = fmt_num(pct, 1)), hjust = 0, nudge_x = 0.2, size = 2.7, colour = "grey30") + scale_x_continuous(labels = function(x) paste0(fmt_num(x, 1), "%"), limits = c(0, 10), expand = expansion(mult = c(0, 0.02))) +
    labs_fig(x = "Parcela das menções", y = NULL, caption = .nota_hgpe(sprintf("%s menções em %d dias de programa, nos dois turnos. Um tema pode ser mencionado mais de uma vez no mesmo programa.", fmt_num(h$total, 0), h$dias))) +
    tema_fig(base_size = 9.5) + theme(panel.grid.major.y = element_blank()) + ggplot2::ylab(NULL)
  if (salvar) salva_fig(p, "cap6-hgpe-temas", width = 6.3, height = 5.8); p
}
faz_fig_hgpe_candidatos <- function(h = dados_hgpe(), salvar = FALSE) {
  tot <- h$cand |> dplyr::distinct(cand, total); rot <- setNames(paste0(.cand_hgpe[tot$cand], ifelse(grepl("\n", .cand_hgpe[tot$cand]), "\n", "\n\n"), "(", tot$total, ")"), tot$cand)
  d <- h$cand |> dplyr::mutate(tema = factor(tema, rev(h$geral$tema)), cand = factor(cand, names(.cand_hgpe)), v = ifelse(n == 0, NA, pct))
  p <- ggplot(d, aes(cand, tema, fill = v)) + geom_tile(colour = "white", linewidth = 0.7) + geom_text(aes(label = ifelse(n == 0, "–", fmt_num(pct, 0)), colour = !is.na(v) & v >= 13), size = 2.8) +
    scale_fill_gradientn(colours = .pega("pal_sequencial"), na.value = "white", guide = "none") + scale_colour_manual(values = c("grey20", "white"), guide = "none") + scale_x_discrete(position = "top", labels = rot) +
    labs_fig(x = NULL, y = NULL, caption = .nota_hgpe("% das menções de cada candidatura, cujo total vai entre parênteses. O traço indica tema que a candidatura não mencionou. Os dois turnos somados; só os dois primeiros disputaram o segundo.")) +
    tema_fig(base_size = 9.5) + theme(panel.grid = element_blank(), axis.line = element_blank(), axis.ticks = element_blank()) + ggplot2::xlab(NULL) + ggplot2::ylab(NULL)
  if (salvar) salva_fig(p, "cap6-hgpe-candidatos", width = 6.3, height = 7.2); p
}

numeros_hgpe <- function() {
  h <- dados_hgpe(); G <- function(t) { x <- h$geral$pct[h$geral$tema == t]; stopifnot(length(x) == 1); x }
  C <- function(p, t) { x <- h$cand$pct[h$cand$cand == p & h$cand$tema == t]; stopifnot(length(x) == 1); x }
  W <- "Wladimir Garotinho"; V <- "Caio Viana"; D <- "Rafael Diniz"; B <- "Dr. Bruno"; N <- "Professora Natália"
  o <- list(total = h$total, dias = h$dias, familia = G("Família"), critica_atual = G("Governo atual, crítica"), saude = G("Saúde"), critica_ant = G("Governos anteriores, crítica"), elogio_ant = G("Governos anteriores, elogio"),
    quatro = sum(h$geral$pct[1:4]), corrupcao = G("Corrupção"), covid = G("Covid-19"), arrecadacao_n = h$geral$n[h$geral$tema == "Queda da arrecadação"], venda_n = h$geral$n[h$geral$tema == "Venda do futuro"],
    wg_critica = C(W, "Governo atual, crítica"), wg_familia = C(W, "Família"), wg_politicos = C(W, "Ligação com políticos"), cv_familia = C(V, "Família"), cv_critica_ant = C(V, "Governos anteriores, crítica"), cv_critica_atual = C(V, "Governo atual, crítica"),
    rd_critica_ant = C(D, "Governos anteriores, crítica"), rd_elogio = C(D, "Governo atual, elogio"), rd_corrupcao = C(D, "Corrupção"), rd_familia = C(D, "Família"), db_capacidade = C(B, "Capacidade profissional"), pn_capacidade = C(N, "Capacidade profissional"), pn_educacao = C(N, "Educação"), pn_covid = C(N, "Covid-19"))
  stopifnot(setequal(h$geral$tema[1:4], c("Família", "Governo atual, crítica", "Saúde", "Governos anteriores, crítica")), h$geral$tema[1] == "Família",
    setequal(h$cand$cand[h$cand$tema == "Governos anteriores, elogio" & h$cand$n > 0], c(W, V)), h$cand$cand[h$cand$tema == "Venda do futuro" & h$cand$n > 0] == D)
  po <- function(t) which(h$geral$tema == t); o <- c(o, list(n_temas = length(unique(h$geral$tema)), pos_corrupcao = po("Corrupção")))
  # travas das frases do cap. 6 sem valor inline
  t1 <- function(t) h$cand$cand[h$cand$tema == t & h$cand$n > 0]
  stopifnot(po("Covid-19") == po("Corrupção") + 1, all(h$geral$n[h$geral$tema != "Saneamento básico"] > 0), h$geral$n[h$geral$tema == "Saneamento básico"] == 0, sum(h$cand$n[h$cand$cand == N] > 0) == 7, setequal(t1("Queda da arrecadação"), c(W, B)),
    max(h$geral$pct) < 10, o$pn_covid == max(h$cand$pct[h$cand$tema == "Covid-19"]), o$rd_corrupcao == max(h$cand$pct[h$cand$tema == "Corrupção"]), o$db_capacidade == max(h$cand$pct[h$cand$cand == B]), o$rd_critica_ant == max(h$cand$pct[h$cand$cand == D]))
  stats::setNames(o, paste0("hg_", names(o)))
}

# ---- candidatos, tempo de TV e pesquisas de 2020 (R/dados/13_campos_2020.R; HGPE/banco_intencao.csv do estudo original) ----
.nome_2020 <- c("Alexandre Tadeu Tô Contigo" = "Alexandre Tadeu", "Bruno Calil" = "Dr. Bruno Calil", "Natália" = "Professora Natália", "Carla Waleska" = "Dra. Carla Waleska")
dados_campos2020 <- function(raiz = raiz_projeto()) {
  d <- utils::read.delim(file.path(raiz, "DADOS", "objetos", "campos_2020_candidatos.tsv"), encoding = "UTF-8"); p <- utils::read.delim(file.path(raiz, "DADOS", "objetos", "campos_2020_participacao.tsv")); stopifnot(nrow(d) == 11, nrow(p) == 2)
  d$nome <- dplyr::coalesce(unname(.nome_2020[d$candidato]), d$candidato)
  f <- file.path(raiz, "dados", "osf", "Relatorio Faperj", "HGPE", "banco_intencao.csv"); if (!file.exists(f)) stop("pesquisas ausentes: ", f)
  i <- utils::read.csv(f, encoding = "UTF-8"); i$candidato <- trimws(i$candidato); i$data <- as.Date(i$data, "%d/%m/%Y"); stopifnot(nrow(i) == 60, dplyr::n_distinct(i$data) == 6)
  list(cand = d, part = p, pesq = i)
}
faz_fig_campos_pesquisas <- function(x = dados_campos2020(), salvar = FALSE) {
  quem <- c("Wladimir Garotinho", "Caio Vianna", "Dr. Bruno Calil", "Rafael Diniz")
  i <- x$pesq |> dplyr::filter(candidato %in% quem, data < as.Date("2020-11-15")) |> dplyr::mutate(p = percentual / 100, m = 1.96 * 100 * sqrt(p * (1 - p) / n_respostas), candidato = factor(candidato, quem)); stopifnot(nrow(i) == 20)
  u <- x$cand |> dplyr::filter(nome %in% quem) |> dplyr::transmute(candidato = factor(nome, quem), data = as.Date("2020-11-15"), pct_1t); stopifnot(nrow(u) == 4)
  g <- ggplot(i, aes(data, percentual)) + geom_linerange(aes(ymin = pmax(percentual - m, 0), ymax = percentual + m), colour = "grey65", linewidth = 0.6) + geom_line(colour = cor_destaque, linewidth = 0.6) + geom_point(aes(shape = "Pesquisa", colour = "Pesquisa"), size = 1.9) +
    geom_point(data = u, aes(y = pct_1t, shape = "Urna, 1º turno", colour = "Urna, 1º turno"), size = 2.6) + geom_text(data = u, aes(y = pct_1t, label = fmt_num(pct_1t, 1)), vjust = 2, size = 2.7) + facet_wrap(~candidato, nrow = 1) +
    scale_shape_manual(name = NULL, values = c("Pesquisa" = 16, "Urna, 1º turno" = 17)) + scale_colour_manual(name = NULL, values = c("Pesquisa" = unname(cor_destaque), "Urna, 1º turno" = unname(.pega("pal_categorica")[["Vermelho"]]))) +
    scale_x_date(breaks = as.Date(c("2020-09-15", "2020-10-15", "2020-11-15")), labels = c("15 set", "15 out", "15 nov"), expand = expansion(mult = c(0.08, 0.14))) + scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 50)) +
    labs_fig(x = NULL, y = "Intenção de voto e votos", colour = NULL, shape = NULL, caption = paste(strwrap("Fonte: pesquisas divulgadas durante a campanha, reunidas pelos autores; TSE. Nota: pesquisas de 600 a 1.000 entrevistas. A barra é o intervalo de 95% de uma amostra aleatória simples. A pesquisa mede o total de entrevistados e a urna, os votos válidos.", 106), collapse = "\n")) +
    tema_fig(base_size = 9.5) + theme(legend.position = "top", legend.title = element_blank()) + ggplot2::xlab(NULL)
  if (salvar) salva_fig(g, "cap6-pesquisas", width = 6.5, height = 3.5); g
}
faz_fig_campos_tempo_tv <- function(x = dados_campos2020(), salvar = FALSE) {
  d <- x$cand |> dplyr::filter(!anulados)
  g <- ggplot(d, aes(tempo_tv_s, pct_1t)) + geom_point(colour = cor_destaque, size = 2.2) + ggrepel::geom_text_repel(aes(label = ifelse(pct_1t >= 1, nome, "")), size = 2.8, seed = 3, segment.colour = "grey70", min.segment.length = 0.2, box.padding = 0.4) +
    scale_x_continuous(limits = c(0, 170), breaks = seq(0, 160, 40)) + scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 48)) +
    labs_fig(x = "Tempo de TV por programa (segundos)", y = "Votos válidos no 1º turno", caption = paste(strwrap("Fonte: TSE; tempo de TV levantado pelos autores. Nota: dez candidaturas; os três pontos sem rótulo, abaixo de 1% dos votos, são Claudio Rangel, Roberto Henriques e Dra. Carla Waleska. Jonathan Paes (PMB, 5 segundos) fica de fora porque os seus votos foram anulados na totalização.", 100), collapse = "\n")) + tema_fig(base_size = 9.5)
  if (salvar) salva_fig(g, "cap6-tempo-tv", width = 6, height = 3.9); g
}
tab_campos2020 <- function(x = dados_campos2020()) {
  d <- x$cand; data.frame(Candidato = d$nome, Partido = dplyr::coalesce(unname(c("SOLIDARIEDADE" = "Solidariedade", "CIDADANIA" = "Cidadania", "REPUBLICANOS" = "Republicanos", "PCDOB" = "PCdoB")[d$partido]), d$partido), `Tempo de TV (s)` = fmt_num(d$tempo_tv_s, 0), `Votos, 1º turno` = paste0(fmt_num(d$votos_1t, 0), ifelse(d$anulados, "*", "")), `Válidos (%)` = ifelse(is.na(d$pct_1t), "–", fmt_num(d$pct_1t, 1)),
    `Votos, 2º turno` = ifelse(is.na(d$votos_2t), "–", fmt_num(d$votos_2t, 0)), `Válidos, 2º turno (%)` = ifelse(is.na(d$pct_2t), "–", fmt_num(d$pct_2t, 1)), check.names = FALSE)
}
numeros_campos2020 <- function(x = dados_campos2020()) {
  d <- x$cand; k <- function(n, v) { r <- d[[v]][d$nome == n]; stopifnot(length(r) == 1, !is.na(r)); r }; W <- "Wladimir Garotinho"; V <- "Caio Vianna"; D <- "Rafael Diniz"; B <- "Dr. Bruno Calil"
  stopifnot(identical(d$nome[1:4], c(W, V, B, D)), identical(d$nome[order(-d$tempo_tv_s)][1:3], c(W, V, D)))
  o <- list(n_cand = nrow(d), wg_1t = k(W, "pct_1t"), cv_1t = k(V, "pct_1t"), bc_1t = k(B, "pct_1t"), rd_1t = k(D, "pct_1t"), wg_2t = k(W, "pct_2t"), cv_2t = k(V, "pct_2t"), wg_tv = k(W, "tempo_tv_s"), cv_tv = k(V, "tempo_tv_s"), rd_tv = k(D, "tempo_tv_s"), bc_tv = k(B, "tempo_tv_s"),
    wg_votos_2t = k(W, "votos_2t"), cv_votos_2t = k(V, "votos_2t"), dif_votos_2t = k(W, "votos_2t") - k(V, "votos_2t"), abst_1t = x$part$abstencao_pct[1], abst_2t = x$part$abstencao_pct[2], aptos = x$part$aptos[1], comp_1t = x$part$comparecimento_pct[1], bn_1t = x$part$brancos_nulos_pct[1])
  stats::setNames(o, paste0("c20_", names(o)))
}
faz_fig_cap6 <- function() { h <- dados_hgpe(); faz_fig_hgpe_temas(h, TRUE); faz_fig_hgpe_candidatos(h, TRUE); x <- dados_campos2020(); faz_fig_campos_pesquisas(x, TRUE); faz_fig_campos_tempo_tv(x, TRUE); invisible(x) }
if (sys.nframe() == 0L) { x <- faz_fig_cap6(); print(tab_campos2020(x)); print(unlist(numeros_campos2020(x))) }
