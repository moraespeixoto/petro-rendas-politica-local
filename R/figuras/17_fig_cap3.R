# R/figuras/17_fig_cap3.R
# Cap. 3 (03-petrodependencia.qmd) — as cinco figuras que eram desenhadas dentro
# do .qmd com o theme_petro() antigo (fundo creme, grade marrom, linha de 1,5,
# âmbar fora da paleta).
#
# Regra desta tarefa: os DADOS e as TRANSFORMAÇÕES são exatamente os do chunk
# original (mesmos filtros, mesmas somas, mesmo Gini, mesma semente do jitter,
# mesmo ggbetweenstats); só a apresentação muda para a casa do livro
# (R/viz_tema.R + R/figuras/00_util.R), no molde das figuras do cap. 4:
#   * sem título dentro da imagem (o título é o fig-cap do capítulo, como em
#     fig-did-coef e fig-crescimento-pop); nota de fonte embaixo (caption);
#   * uma cor = um significado: série única em cor_destaque; dado de fundo em
#     cinza; ciclos políticos numa rampa da paleta sequencial da casa (os
#     ciclos têm ordem no tempo, então a cor carrega a ordem);
#   * eixos em PT-BR (vírgula decimal, ponto de milhar, R$ onde é dinheiro).
#
# Uso no capítulo (o chunk só chama a função):
#   faz_fig_cap3_royalties(anual_s3, deflator_ipca)
#   faz_fig_cap3_gini(anual_s3)
#   faz_fig_cap3_dist_anual(anual_s3)
#   faz_fig_cap3_ciclos(ciclo_petrodependencia)
#   faz_fig_cap3_graus_ciclo(ciclo_petrodependencia)

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

# Fonte comum das figuras de série (pagamentos da ANP sobre a receita do Tesouro)
.fonte_cap3_anp  <- "Fonte: ANP (royalties e participações especiais pagos aos municípios), série do livro."
.fonte_cap3_dep  <- paste0("Fonte: ANP (royalties e participações especiais) e Tesouro Nacional/SICONFI ",
                           "(receita orçamentária), série do livro.")

# Ciclos políticos: ordenados no tempo -> rampa sequencial da casa, clara para
# escura (a mesma família de pal_sequencial; o tom mais claro da rampa fica de
# fora porque some como ponto sobre o branco).
.pal_ciclo <- function(niveis) {
  rampa <- c("#7BA9CA", "#4F87B5", "#2A66A0", "#0B3D6B")
  stats::setNames(rampa[seq_along(niveis)], niveis)
}

# ---------------------------------------------------------------------------
# 3.1 — Pagamentos da ANP aos municípios, 2005–2020 (R$ bilhões de jan/2023)
# ---------------------------------------------------------------------------
faz_fig_cap3_royalties <- function(anual_s3, deflator_ipca) {
  d <- anual_s3 |>
    dplyr::left_join(deflator_ipca, by = "ano") |>
    dplyr::group_by(ano) |>
    dplyr::summarise(royalties_municipios = sum(rendas_petroleo * fator_ipca))

  ggplot2::ggplot(d, ggplot2::aes(x = ano, y = royalties_municipios / 1000000000)) +
    ggplot2::geom_vline(xintercept = 2013.5, linetype = "dashed",
                        colour = "grey55", linewidth = 0.35) +
    ggplot2::geom_line(colour = cor_destaque, linewidth = 0.7) +
    ggplot2::geom_point(colour = cor_destaque, size = 1.8) +
    ggplot2::scale_x_continuous(breaks = seq(2005, 2020, 3),
                                expand = ggplot2::expansion(mult = c(0.02, 0.04))) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 0)) +
    labs_fig(x = NULL, y = "R$ bilhões (jan/2023)",
             caption = paste0(.fonte_cap3_anp, "\n",
                              "Nota: valores deflacionados pelo IPCA para janeiro de 2023. ",
                              "Traço tracejado: choque de preço de 2014.")) +
    tema_fig(base_size = 10) + ggplot2::xlab(NULL)
}

# ---------------------------------------------------------------------------
# 3.3 — Índice de Gini entre todos os municípios, 2005–2020
# ---------------------------------------------------------------------------
faz_fig_cap3_gini <- function(anual_s3) {
  # todos os municípios, com o zero que a ANP publica para quem não recebe
  gini <- anual_s3 |>
    dplyr::group_by(ano) |>
    dplyr::summarise(gini = ineq::Gini(rendas_petroleo))

  # Mesmo recorte vertical do chunk original (0,975 a 0,995), por coord: não
  # descarta dado. O x continua sendo o ano, agora com quebras legíveis.
  ggplot2::ggplot(gini, ggplot2::aes(x = ano, y = gini)) +
    ggplot2::geom_line(colour = cor_destaque, linewidth = 0.7) +
    ggplot2::geom_point(colour = cor_destaque, size = 1.8) +
    ggplot2::scale_x_continuous(breaks = seq(2005, 2020, 3),
                                expand = ggplot2::expansion(mult = c(0.02, 0.04))) +
    ggplot2::scale_y_continuous(labels = function(x) fmt_num(x, 3)) +
    ggplot2::coord_cartesian(ylim = c(0.975, 0.995)) +
    labs_fig(x = NULL, y = "Índice de Gini",
             caption = paste0(.fonte_cap3_anp, "\n",
                              "Nota: Gini entre todos os municípios, com zero para quem não ",
                              "recebeu pagamento da ANP no ano.\nEixo vertical recortado entre ",
                              "0,975 e 0,995.")) +
    tema_fig(base_size = 10) + ggplot2::xlab(NULL)
}

# ---------------------------------------------------------------------------
# 3.4 — Percentual de royalties na receita, por ano (municípios com >= 1%)
# ---------------------------------------------------------------------------
faz_fig_cap3_dist_anual <- function(anual_s3) {
  # recorte de exibição (>= 1%), escrito na mesma forma do chunk original
  anos <- levels(forcats::as_factor(anual_s3$ano))

  anual_s3 |>
    dplyr::filter(perc_petro_anual >= 1) |>
    ggplot2::ggplot(ggplot2::aes(x = forcats::as_factor(ano), y = perc_petro_anual)) +
    ggplot2::geom_jitter(alpha = 0.25, colour = cor_contexto, size = 0.6,
                         position = ggplot2::position_jitter(seed = 42)) +
    ggplot2::geom_boxplot(fill = NA, colour = cor_destaque, linewidth = 0.4,
                          width = 0.7, outlier.shape = NA) +
    ggplot2::scale_x_discrete(breaks = anos[seq(1, length(anos), 3)]) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(fmt_num(x, 0), "%")) +
    labs_fig(x = NULL, y = "Royalties e PE na receita (%)",
             caption = paste0(.fonte_cap3_dep, "\n",
                              "Nota: cada ponto é um município no ano (só os com pelo menos 1%). ",
                              "\nCaixa: quartis e mediana; hastes até 1,5 vez o intervalo interquartil.")) +
    tema_fig(base_size = 10) + ggplot2::xlab(NULL)
}

# ---------------------------------------------------------------------------
# 3.5 — Comparação entre ciclos políticos (ggbetweenstats, municípios >= 1%)
# ---------------------------------------------------------------------------
# O ggbetweenstats calcula o teste (Welch), o fator de Bayes e o teste par a
# par que aparecem no subtítulo e na nota: mantidos sem mudança. Muda o tema
# (tema da casa no lugar do theme_petro), as cores (rampa dos ciclos no lugar
# da paleta JAMA) e o ponto da média (cor_destaque no lugar do vermelho).
faz_fig_cap3_ciclos <- function(ciclo_petrodependencia) {
  niveis <- sort(unique(as.character(ciclo_petrodependencia$ciclo)))

  # recorte de exibição (>= 1%) escrito como no chunk original (exceção do P3)
  p <- ciclo_petrodependencia |>
    dplyr::filter(perc_dependencia >= 1) |>
    ggstatsplot::ggbetweenstats(
    x = ciclo, y = perc_dependencia,
    xlab = "Ciclo político", ylab = "Royalties e PE na receita (%)",
    ggtheme = tema_fig(base_size = 10),
    point.args = list(alpha = 0.3, size = 1.5),
    centrality.point.args = list(size = 3, colour = cor_destaque),
    centrality.label.args = list(size = 2.6, nudge_x = 0.4, segment.linetype = 4,
                                 min.segment.length = 0, colour = "grey20")
  )
  suppressMessages(
    p + ggplot2::scale_colour_manual(values = .pal_ciclo(niveis), guide = "none") +
      ggplot2::scale_y_continuous(labels = function(x) paste0(fmt_num(x, 0), "%")) +
      ggplot2::theme(legend.position = "none")
  )
}

# ---------------------------------------------------------------------------
# 3.6 — Graus de petrodependência por ciclo político
# ---------------------------------------------------------------------------
faz_fig_cap3_graus_ciclo <- function(ciclo_petrodependencia) {
  d <- ciclo_petrodependencia |>
    dplyr::filter(!is.na(perc_dependencia))
  niveis <- sort(unique(as.character(d$ciclo)))

  ggplot2::ggplot(d, ggplot2::aes(fill = ciclo, y = perc_dependencia, x = grau_dependencia)) +
    ggplot2::geom_boxplot(colour = "grey20", linewidth = 0.3, width = 0.75,
                          outlier.size = 0.6, outlier.colour = "grey35") +
    ggplot2::scale_fill_manual(values = .pal_ciclo(niveis), name = "Ciclo político") +
    ggplot2::scale_y_continuous(labels = function(x) paste0(fmt_num(x, 0), "%")) +
    labs_fig(x = "Grau de petrodependência no ciclo", y = "Royalties e PE na receita (%)",
             caption = paste0(.fonte_cap3_dep, "\n",
                              "Nota: caixa: quartis e mediana; pontos: valores além de 1,5 vez o ",
                              "intervalo interquartil.")) +
    tema_fig(base_size = 10)
}
