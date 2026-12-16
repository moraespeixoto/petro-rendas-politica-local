# R/figuras/18_fig_cap7.R
# Cap. 7 (07-campos-goytacazes.qmd) — trajetória dos grupos políticos em Campos
# dos Goytacazes, 1988–2020. Era desenhada dentro do .qmd com o theme_petro()
# antigo (fundo creme, faixas amarelas, linha de 2 pt, âmbar e azul fora da
# paleta, rótulos minúsculos numa figura de 18 polegadas).
#
# Dados e transformações exatamente os do chunk original (banco_familia,
# filtro ano_eleitoral >= 1988, mesmos períodos sombreados, mesma semente do
# ggrepel). Muda só a apresentação, no molde do cap. 4:
#   * sem título dentro da imagem; nota embaixo (caption);
#   * os dois grupos são categorias sem ordem -> pal_categorica (Vermelho para
#     o grupo Garotinho, Azul para o grupo rival, como diz o texto), com forma
#     e tipo de linha redundantes para P&B;
#   * faixas dos períodos Garotinho num tom claro da mesma matiz do grupo;
#   * eixo em PT-BR.
#
# Uso no capítulo: faz_fig_cap7_familias(banco_familia)

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

faz_fig_cap7_familias <- function(banco_familia) {
  d <- banco_familia |>
    dplyr::filter(ano_eleitoral >= 1988)

  cor_garot <- unname(pal_categorica[["Vermelho"]])
  cor_rival <- unname(pal_categorica[["Azul"]])
  grupos <- c("Apoio Garotinho", "Não apoio Garotinho")
  rot_grupos <- c("Apoio Garotinho" = "Grupo Garotinho",
                  "Não apoio Garotinho" = "Grupo rival")
  faixa <- "#F7E1D3"   # vermelho da pal_categorica clareado: só fundo, não é dado

  periodos <- tibble::tibble(xmin = c(1988, 2008, 2020), xmax = c(2002, 2016, Inf))

  ggplot2::ggplot(d, ggplot2::aes(x = as.numeric(ano_eleitoral))) +
    ggplot2::geom_rect(data = periodos, inherit.aes = FALSE,
                       ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
                       fill = faixa, colour = NA) +
    ggplot2::geom_line(ggplot2::aes(y = percent_votos, group = apoiador,
                                    colour = apoiador, linetype = apoiador),
                       linewidth = 0.7) +
    ggplot2::geom_point(ggplot2::aes(y = percent_votos, colour = apoiador, shape = apoiador),
                        size = 2) +
    # rótulo com halo branco: o nome não se mistura com a linha que ele cruza
    ggrepel::geom_text_repel(ggplot2::aes(y = percent_votos, label = candidato, colour = apoiador),
                             seed = 42, size = 2.3, box.padding = 0.35, point.padding = 0.4,
                             bg.colour = "white", bg.r = 0.25,
                             min.segment.length = 0, segment.colour = "grey65",
                             segment.size = 0.2, max.overlaps = Inf, show.legend = FALSE) +
    ggplot2::scale_x_continuous(breaks = c(1988, 1992, 1996, 2000, 2004, 2006, 2008, 2012, 2016, 2020),
                                expand = ggplot2::expansion(mult = c(0.03, 0.03))) +
    ggplot2::scale_y_continuous(labels = function(x) paste0(fmt_num(x, 0), "%"),
                                limits = c(0, 100), breaks = seq(0, 100, 25)) +
    ggplot2::scale_colour_manual(values = c("Apoio Garotinho" = cor_garot,
                                            "Não apoio Garotinho" = cor_rival),
                                 breaks = grupos, labels = rot_grupos, name = NULL) +
    ggplot2::scale_linetype_manual(values = c("Apoio Garotinho" = "solid",
                                              "Não apoio Garotinho" = "22"),
                                   breaks = grupos, labels = rot_grupos, name = NULL) +
    ggplot2::scale_shape_manual(values = c("Apoio Garotinho" = 17, "Não apoio Garotinho" = 16),
                                breaks = grupos, labels = rot_grupos, name = NULL) +
    labs_fig(x = NULL, y = "Percentual de votos",
             caption = paste0("Fonte: TSE (resultados das eleições municipais de Campos dos Goytacazes).\n",
                              "Nota: faixas sombreadas marcam os períodos do grupo Garotinho ",
                              "na prefeitura.")) +
    tema_fig(base_size = 10) + ggplot2::xlab(NULL) +
    ggplot2::theme(legend.key.width = grid::unit(1.8, "lines"))
}
