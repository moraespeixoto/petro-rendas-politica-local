# Identidade visual "Petróleo e Política" — espelha custom.scss
# Carregue com source("_setup.R") no chunk de setup de cada capítulo.

theme_petro <- function(base_size = 12, ...) {
  ggplot2::theme_minimal(base_size = base_size, ...) %+replace%
    ggplot2::theme(
      # Fundo alinhado ao $petro-bg do SCSS
      plot.background  = ggplot2::element_rect(fill = "#f8f6f1", color = NA),
      panel.background = ggplot2::element_rect(fill = "#f8f6f1", color = NA),
      # Grid sutil ($petro-border)
      panel.grid.major = ggplot2::element_line(color = "#d6d0c4", linewidth = 0.35),
      panel.grid.minor = ggplot2::element_line(color = "#d6d0c4", linewidth = 0.18),
      # Título/subtítulo do gráfico
      plot.title       = ggplot2::element_text(face = "bold", color = "#0c3547",
                                               size = ggplot2::rel(1.1), hjust = 0),
      plot.subtitle    = ggplot2::element_text(color = "#5a6378",
                                               size = ggplot2::rel(0.85), hjust = 0),
      plot.caption     = ggplot2::element_text(color = "#5a6378",
                                               size = ggplot2::rel(0.75), hjust = 0),
      # Eixos
      axis.title       = ggplot2::element_text(color = "#1c1c2e", size = ggplot2::rel(0.9)),
      axis.text        = ggplot2::element_text(color = "#5a6378"),
      axis.line        = ggplot2::element_blank(),
      # Legenda
      legend.title     = ggplot2::element_text(color = "#0c3547", face = "bold",
                                               size = ggplot2::rel(0.85)),
      legend.text      = ggplot2::element_text(color = "#1c1c2e", size = ggplot2::rel(0.82)),
      legend.background = ggplot2::element_rect(fill = "#f8f6f1", color = NA),
      # Facets
      strip.text       = ggplot2::element_text(face = "bold", color = "#0c3547"),
      strip.background = ggplot2::element_rect(fill = "#eef1f4", color = NA),
      # Margens
      plot.margin      = ggplot2::margin(8, 8, 8, 8)
    )
}

# Paleta categórica principal (6 cores)
cores_petro <- c(
  navy  = "#0c3547",
  amber = "#c17f24",
  blue  = "#1a6988",
  green = "#1d6b52",
  terra = "#b54a2e",
  muted = "#5a6378"
)

# Gradiente contínuo (fundo → azul-litoral → navy profundo)
pal_continuo_petro <- c("#eef1f4", "#1a6988", "#0c3547")

# Paleta semântica de dose (verde = baixa exposição, vermelho = alta exposição)
palette_dose <- c(
  "Insignificante" = "#2d6a4f",
  "Independente"   = "#52b788",
  "Baixa"          = "#b7e4c7",
  "Moderada"       = "#f4a261",
  "Alta"           = "#e76f51",
  "Ext. Alta"      = "#9b2226"
)

source("R/00_numeros.R")
