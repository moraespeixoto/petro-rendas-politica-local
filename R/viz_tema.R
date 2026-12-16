# ============================================================================
# R/viz_tema.R — tema único, paletas acessíveis e helpers do livro
# "Petro-rendas e Política Local" (FAPERJ APQ1/2019)
# ----------------------------------------------------------------------------
# Substitui a casa de estilo provisória `_setup.R` (theme_petro + palette_dose)
# por um sistema único, seguro para daltonismo e para impressão P&B.
#
# COMO USAR (chunk de setup de cada capítulo, fora do cache):
#     source("R/viz_tema.R")
#     theme_set(tema_livro())        # ou use_tema_livro() para tudo de uma vez
#     usa_locale_ptbr()              # vírgula decimal, ponto de milhar
#
# Regras desta casa:
#   1. Fundo BRANCO (o creme #f8f6f1 do _setup.R vira caixa sobre a página).
#   2. Uma cor = um significado, fixo no livro inteiro (pal_* nomeadas).
#   3. Toda série plotada mostra incerteza (IC/EP declarado na caption) e todo
#      dado descartado é declarado antes do ggplot (nunca `limits=` silencioso).
#   4. Ordem categórica é ordem de fator (fct_reorder), não alfabética.
#   5. Nada de 6 séries distinguidas só por cor: use facetas/destaque/redundância
#      (esta casa entrega a redundância pronta em escala_cor_dose()).
#
# Depende de: ggplot2 (>= 3.5; testado no 4.0.3) e scales. Opcional: sf (mapas).
# `source()` só define objetos — não altera opções globais, tema nem locale.
# ============================================================================

# ----------------------------------------------------------------------------
# 0. Constantes de página (A4 do livro: 21 x 29,7 cm)
# ----------------------------------------------------------------------------
# Área de texto: 21 - 3 (left) - 2,5 (right) = 15,5 cm = 6,10 polegadas.
LIVRO_LARGURA      <- 6.10   # largura de 1 página de texto (pol.)
LIVRO_LARGURA_MEIA <- 3.00   # meia página / painel lado a lado (pol.)
LIVRO_ALTURA       <- 8.50   # altura útil aproximada da página (pol.)

# Fonte das figuras. "" = fonte do device (portátil). Para casar com o corpo do
# livro (Latin Modern / TeX Gyre Termes no scrbook), passe a família instalada:
#   tema_livro(base_family = "TeX Gyre Termes")
# (requer systemfonts/showtext no build; confira no PDF que a fonte foi embutida)
FONTE_LIVRO <- ""

# Tamanho-base em pontos no tamanho final de impressão. Corpo do livro = 12 pt,
# então 10 pt de base deixa eixo/legenda entre ~8 e 9 pt no papel — legível.
TAMANHO_BASE_LIVRO <- 10

# ----------------------------------------------------------------------------
# 1. O TEMA — tema_livro()
# ----------------------------------------------------------------------------
# Decisões:
#   * fundo branco, sem borda de painel (o PDF já tem moldura de texto);
#   * grade só horizontal e finíssima (grey92) — anos no eixo x já se leem pelo
#     tick, grade vertical é ruído;
#   * faceta sem caixa cinza, rótulo em negrito alinhado à esquerda;
#   * título/subtítulo alinhados à margem do plot; caption discreta;
#   * legenda no topo, sem caixa, encostada no título.
tema_livro <- function(base_size = TAMANHO_BASE_LIVRO,
                       base_family = FONTE_LIVRO,
                       grid = c("y", "x", "both", "none"),
                       legenda = c("top", "right", "bottom", "none")) {
  grid    <- match.arg(grid)
  legenda <- match.arg(legenda)
  meia_tinta  <- "grey30"
  linha_grade <- "grey92"

  th <- ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      # --- fundo branco, sem caixa ---
      plot.background  = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background = ggplot2::element_rect(fill = "white", colour = NA),
      panel.border     = ggplot2::element_blank(),

      # --- grade mínima ---
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = linha_grade, linewidth = 0.3),

      # --- eixos: linha base fina, ticks discretos ---
      axis.line   = ggplot2::element_line(colour = "grey40", linewidth = 0.3),
      axis.ticks  = ggplot2::element_line(colour = "grey40", linewidth = 0.3),
      axis.title  = ggplot2::element_text(colour = "grey20"),
      axis.text   = ggplot2::element_text(colour = meia_tinta),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 6)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 6)),

      # --- facetas sem caixa cinza ---
      strip.background = ggplot2::element_rect(fill = "white", colour = NA),
      strip.text       = ggplot2::element_text(face = "bold", colour = "grey15",
                                               hjust = 0, size = ggplot2::rel(0.95),
                                               margin = ggplot2::margin(b = 4, t = 2)),
      panel.spacing    = grid::unit(1.1, "lines"),

      # --- títulos ---
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title    = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.1),
                                            colour = "grey10",
                                            margin = ggplot2::margin(b = 3)),
      plot.subtitle = ggplot2::element_text(colour = meia_tinta, size = ggplot2::rel(0.95),
                                            margin = ggplot2::margin(b = 8)),
      plot.caption  = ggplot2::element_text(colour = "grey45", size = ggplot2::rel(0.8),
                                            hjust = 0, margin = ggplot2::margin(t = 8)),

      # --- legenda: sem caixa, discreta ---
      legend.title      = ggplot2::element_text(colour = "grey20", size = ggplot2::rel(0.9)),
      legend.text       = ggplot2::element_text(colour = meia_tinta, size = ggplot2::rel(0.9)),
      legend.key        = ggplot2::element_blank(),
      legend.key.size   = grid::unit(0.9, "lines"),
      legend.background = ggplot2::element_blank(),
      legend.margin     = ggplot2::margin(0, 0, 4, 0),
      legend.justification = "left",

      plot.margin = ggplot2::margin(10, 14, 8, 10)
    )

  th <- th + switch(grid,
    y    = ggplot2::theme(panel.grid.major.x = ggplot2::element_blank()),
    x    = ggplot2::theme(panel.grid.major.y = ggplot2::element_blank()),
    both = ggplot2::theme(),
    none = ggplot2::theme(panel.grid.major = ggplot2::element_blank())
  )

  th + switch(legenda,
    top    = ggplot2::theme(legend.position = "top",
                            legend.direction = "horizontal"),
    right  = ggplot2::theme(legend.position = "right"),
    bottom = ggplot2::theme(legend.position = "bottom",
                            legend.direction = "horizontal"),
    none   = ggplot2::theme(legend.position = "none")
  )
}

# Variante para MAPAS: coordenadas não são dado — sem eixos, grade ou ticks.
# A legenda fica embaixo (mapa é largo). O painel é branco: o mapa é o objeto
# colorido; fundo creme vira caixa sobre a página branca do livro.
tema_livro_mapa <- function(base_size = TAMANHO_BASE_LIVRO,
                            base_family = FONTE_LIVRO,
                            legenda = c("bottom", "right", "top", "none")) {
  legenda <- match.arg(legenda)
  tema_livro(base_size = base_size, base_family = base_family,
             grid = "none", legenda = legenda) +
    ggplot2::theme(
      axis.line  = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.text  = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      legend.title = ggplot2::element_text(colour = "grey20",
                                           size = ggplot2::rel(0.85))
    )
}

# Ativação em uma linha no setup: tema + locale PT-BR.
usa_tema_livro <- function(base_size = TAMANHO_BASE_LIVRO,
                           base_family = FONTE_LIVRO) {
  ggplot2::theme_set(tema_livro(base_size = base_size, base_family = base_family))
  usa_locale_ptbr()
  invisible(TRUE)
}

# ----------------------------------------------------------------------------
# 2. PALETAS (medidas com references/audita_paleta.R; ver DIAGNOSTICO.md)
# ----------------------------------------------------------------------------
# 2a. DOSE — variável ordinal de 6 categorias, do zero substantivo (referência)
# à exposição máxima. Rampa sequencial clara→escura: a cor carrega a ORDEM, não
# só a categoria. Todas as 6 passam contraste WCAG >= 3:1 no branco; a
# luminosidade (L*) é monotônica, então em P&B a ordem sobrevive — mas o passo
# entre categorias vizinhas é de ~7-9 L*, abaixo do limiar de 10: em painel com
# as 6 séries juntas, use escala_cor_dose() (cor + tipo de linha + forma) ou,
# melhor, small multiples/destaque. NUNCA reordene nem reatribua estas cores.
pal_dose <- c(
  "Insignificante" = "#649A99",
  "Independente"   = "#458891",
  "Baixa"          = "#26758A",
  "Moderada"       = "#076084",
  "Alta"           = "#09497F",
  "Ext. Alta"      = "#22267E"
)

# Redundância da dose (aplicada automaticamente por escala_cor_dose()):
linhas_dose <- c(
  "Insignificante" = "solid",
  "Independente"   = "22",      # dashed médio
  "Baixa"          = "42",      # dash-dot
  "Moderada"       = "13",      # dotted
  "Alta"           = "longdash",
  "Ext. Alta"      = "twodash"
)
formas_dose <- c(
  "Insignificante" = 16, "Independente" = 17, "Baixa" = 15,
  "Moderada" = 18, "Alta" = 1, "Ext. Alta" = 2
)

# 2b. SEQUENCIAL contínua (mapas, magnitudes): claro→escuro perceptualmente
# regular. Em mapa, a cor clara ocupa ÁREA com contorno — o contraste baixo do
# extremo claro não some como sumiria numa linha fina. NA tem cor própria
# (#E6E6E6), nunca branco: ausente não é zero.
pal_sequencial <- c("#F0F5F9", "#D3E3EE", "#A9C8DE", "#7BA9CA",
                    "#4F87B5", "#2A66A0", "#0B3D6B")

# 2c. DIVERGENTE contínua, centrada no zero substantivo (azul = negativo,
# laranja = positivo, cinza-claro = zero). Aprovada nas três simulações de
# daltonismo (todo par com ΔE > 10); em P&B os extremos opostos NÃO se separam
# por cor sozinhos — o sinal do coeficiente deve aparecer também na posição
# (coefplot com linha do zero) e no rótulo.
pal_divergente <- c("#0B3D6B", "#3E7CB1", "#A9C8DE", "#F2F2F2",
                    "#E8B48A", "#C0602A", "#7A2E0E")

# 2d. CATEGÓRICA nominal (até 4 séries sem ordem). Okabe-Ito filtrado pelo
# contraste: preto, azul, vermelho e verde passam CVD nas três simulações;
# pares azul x vermelho (ΔL* 8,2) e vermelho x verde (3,6) viram cinzas
# próximos em P&B -> em 4 séries, acrescente shape/linetype ou rótulo direto.
pal_categorica <- c(
  "Preto"    = "#222222",
  "Azul"     = "#0072B2",
  "Vermelho" = "#D55E00",
  "Verde"    = "#009E73"
)

# 2e. ANTES/DEPOIS — 2 níveis de mesma matiz (posição na rampa = tempo), honesto
# para pré/pós-choque e para "com/sem". Não use vermelho x verde para isto.
pal_antes_depois <- c("Antes" = "#4F87B5", "Depois" = "#0B3D6B")

# 2f. SINAL — 3 classes discretas para coefplots e tabelas de efeito.
pal_sinal <- c("Negativo" = "#0B3D6B", "Nulo" = "#767676", "Positivo" = "#C0602A")

# 2g. DESTAQUE — técnica de highlighting: 1 elemento que importa colorido, o
# resto em cinza. Papel reservado no livro inteiro (o destaque é o achado).
pal_destaque <- c("Destaque" = "#0C3547", "Referência" = "#767676")

# Aliases usados pelo audita_paleta.R da skill (audita_tema):
cor_destaque   <- unname(pal_destaque[["Destaque"]])
cor_referencia <- unname(pal_destaque[["Referência"]])

# ----------------------------------------------------------------------------
# 3. ESCALAS — aplicam as paletas e a redundância
# ----------------------------------------------------------------------------
# Dose em ÁREA (barra, faixa): só fill.
escala_fill_dose <- function(..., guia = "legenda") {
  ggplot2::scale_fill_manual(values = pal_dose, breaks = names(pal_dose), ...)
}

# Dose em LINHA/PONTO: cor + tipo de linha + forma, para sobreviver a P&B e
# daltonismo. Exige que o aes mapeie as TRÊS estéticas:
#   aes(colour = categoria_dose, linetype = categoria_dose,
#       shape    = categoria_dose)
# (é o preço de ter 6 níveis ordenados no mesmo painel; a alternativa melhor é
# small multiples por dose ou destaque Alta/Ext. Alta vs resto).
# O MESMO `name` vai para as três escalas: com nomes diferentes o ggplot2 não
# funde as guias e desenha duas legendas (uma delas com o nome cru da variável,
# "categoria_dose"). O padrão é o rótulo da casa, rotulo_dose.
escala_cor_dose <- function(..., name = rotulo_dose, redundante = TRUE) {
  s <- ggplot2::scale_colour_manual(values = pal_dose, breaks = names(pal_dose),
                                    name = name, ...)
  if (!redundante) return(s)
  list(
    s,
    ggplot2::scale_linetype_manual(values = linhas_dose, breaks = names(pal_dose),
                                   name = name),
    ggplot2::scale_shape_manual(values = formas_dose, breaks = names(pal_dose),
                                name = name)
  )
}

escala_fill_categorica <- function(..., na.value = "grey85") {
  ggplot2::scale_fill_manual(values = pal_categorica, na.value = na.value, ...)
}
escala_cor_categorica <- function(..., na.value = "grey60") {
  ggplot2::scale_colour_manual(values = pal_categorica, na.value = na.value, ...)
}

# Sequencial contínua (mapa/magnitude). O default NÃO corta dado: `limites` é
# opcional e, se usado, o excesso é espremido (oob = squish) em vez de virar NA.
escala_fill_sequencial <- function(..., na.value = "#E6E6E6",
                                   limites = NULL,
                                   oob = scales::squish) {
  args <- list(colours = pal_sequencial, na.value = na.value, oob = oob, ...)
  if (!is.null(limites)) args$limits <- limites
  do.call(ggplot2::scale_fill_gradientn, args)
}
escala_cor_sequencial <- function(..., na.value = "grey60",
                                  limites = NULL,
                                  oob = scales::squish) {
  args <- list(colours = pal_sequencial, na.value = na.value, oob = oob, ...)
  if (!is.null(limites)) args$limits <- limites
  do.call(ggplot2::scale_colour_gradientn, args)
}

# Divergente centrada no zero: centro fixo, sem reescala por painel.
escala_fill_divergente <- function(..., na.value = "#E6E6E6",
                                   centro = 0, limites = NULL,
                                   oob = scales::squish) {
  args <- list(colours = pal_divergente, na.value = na.value, oob = oob,
               values = scales::rescale(c(-1, -.5, 0, .5, 1)), ...)
  if (!is.null(limites)) args$limits <- limites
  do.call(ggplot2::scale_fill_gradientn, args)
}
escala_cor_divergente <- function(..., na.value = "grey60",
                                  centro = 0, limites = NULL,
                                  oob = scales::squish) {
  args <- list(colours = pal_divergente, na.value = na.value, oob = oob,
               values = scales::rescale(c(-1, -.5, 0, .5, 1)), ...)
  if (!is.null(limites)) args$limits <- limites
  do.call(ggplot2::scale_colour_gradientn, args)
}

# Sinal discreto (coefplot): 2 ou 3 classes nomeadas.
escala_cor_sinal <- function(..., na.value = "#767676") {
  ggplot2::scale_colour_manual(values = pal_sinal, na.value = na.value, ...)
}
escala_fill_sinal <- function(..., na.value = "#767676") {
  ggplot2::scale_fill_manual(values = pal_sinal, na.value = na.value, ...)
}

# ----------------------------------------------------------------------------
# 4. LEGENDAS — fragmentos de theme e rótulos padrão
# ----------------------------------------------------------------------------
rotulo_dose <- "Dose de petrodependência"

legenda_topo <- function() {
  ggplot2::theme(legend.position = "top", legend.direction = "horizontal",
                 legend.title = ggplot2::element_text(colour = "grey20"),
                 legend.background = ggplot2::element_blank(),
                 legend.key = ggplot2::element_blank())
}
legenda_direita <- function() {
  ggplot2::theme(legend.position = "right", legend.direction = "vertical",
                 legend.background = ggplot2::element_blank(),
                 legend.key = ggplot2::element_blank())
}
legenda_sem <- function() ggplot2::theme(legend.position = "none")

# Rótulos diretos no fim da linha (dispensa a legenda quando há <= 4 séries).
# Devolve os pontos finais de cada grupo para usar com ggrepel::geom_text_repel.
rotulos_fim_linha <- function(dados, x, y, grupo,
                              n_ultimos = 1, ordenar = TRUE) {
  x <- rlang::ensym(x); y <- rlang::ensym(y); grupo <- rlang::ensym(grupo)
  d <- dados |>
    dplyr::filter(!is.na(!!y)) |>
    dplyr::group_by(!!grupo) |>
    dplyr::arrange(!!x, .by_group = TRUE) |>
    dplyr::slice_tail(n = n_ultimos) |>
    dplyr::ungroup()
  if (ordenar) d <- d |> dplyr::arrange(!!y)
  d
}

# ----------------------------------------------------------------------------
# 5. NÚMEROS E MOEDA EM PT-BR (o livro é PT-BR: vírgula decimal)
# ----------------------------------------------------------------------------
usa_locale_ptbr <- function() {
  options(
    ggplot2.continuous.colour = "viridis",
    ggplot2.continuous.fill   = "viridis",
    OutDec = ","
  )
  invisible(TRUE)
}

num_ptbr <- function(accuracy = NULL, ...) {
  scales::label_number(accuracy = accuracy, decimal.mark = ",",
                       big.mark = ".", ...)
}
pct_ptbr <- function(accuracy = 1, ...) {
  scales::label_percent(accuracy = accuracy, decimal.mark = ",",
                        big.mark = ".", suffix = "%", ...)
}
pp_ptbr <- function(accuracy = 0.1, ...) {
  scales::label_number(accuracy = accuracy, decimal.mark = ",",
                       big.mark = ".", suffix = " pp", ...)
}
# Reais: R$ 1.234,5 — prefixo com espaço fixo, milhar com ponto, decimal vírgula.
brl_ptbr <- function(accuracy = 1, prefix = "R$ ", ...) {
  scales::label_number(accuracy = accuracy, decimal.mark = ",",
                       big.mark = ".", prefix = prefix, ...)
}
# Bilhões de reais (eixo de fig 3.1): divide por 1e9 antes de rotular.
brl_bi_ptbr <- function(accuracy = 0.1, ...) {
  scales::label_number(accuracy = accuracy, scale = 1e-9,
                       decimal.mark = ",", big.mark = ".",
                       prefix = "R$ ", suffix = " bi", ...)
}
# Anos: inteiros, sem separador de milhar ("2020", não "2.020").
ano_ptbr <- function(...) {
  scales::label_number(accuracy = 1, big.mark = "", decimal.mark = ",", ...)
}

# ----------------------------------------------------------------------------
# 6. SAÍDA DE PUBLICAÇÃO
# ----------------------------------------------------------------------------
# Vetorial (PDF) via cairo_pdf: acentos PT-BR corretos e fontes embutidas.
# Raster (PNG) só para prévia/diagnóstico. Largura padrão = página de texto A4.
salva_fig <- function(plot, arquivo,
                      largura = LIVRO_LARGURA,
                      altura  = largura * 0.62,
                      dpi = 300, ...) {
  extras <- list(...)
  if (grepl("\\.pdf$", arquivo, ignore.case = TRUE) && is.null(extras$device)) {
    extras$device <- grDevices::cairo_pdf
  }
  do.call(ggplot2::ggsave,
          c(list(filename = arquivo, plot = plot, width = largura,
                 height = altura, units = "in", dpi = dpi, bg = "white"),
            extras))
}

# ----------------------------------------------------------------------------
# 7. COMPATIBILIDADE (depreciado) — migração de uma linha
# ----------------------------------------------------------------------------
# `_setup.R` e os .qmd antigos chamam theme_petro()/pal_continuo_petro/
# palette_dose. Source este arquivo DEPOIS de _setup.R para herdar o visual
# novo sem editar os chunks. Não use estes nomes em código novo.
theme_petro <- function(base_size = TAMANHO_BASE_LIVRO, ...) {
  tema_livro(base_size = base_size, ...)
}
pal_continuo_petro <- pal_sequencial
palette_dose       <- pal_dose
# cores_petro da marca continua existindo no _setup.R; aqui só documentamos que
# NÃO é paleta de série (azul x verde têm L* quase igual: viram o mesmo cinza).
