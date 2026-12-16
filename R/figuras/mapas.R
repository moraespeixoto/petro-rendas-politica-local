#!/usr/bin/env Rscript
# ============================================================================
# R/figuras/mapas.R — Mapas do livro "Petro-rendas e Política Local"
# ----------------------------------------------------------------------------
# Reconstrução cartográfica dos DOIS mapas do livro:
#
#   * Figura 3.2 (cap. 3, 03-petrodependencia.qmd) — royalties e participações
#     especiais per capita nos municípios brasileiros, 2020;
#   * Figura 8.1 (cap. 9, 09-impactos-politicos.qmd) — dependência das
#     petro-rendas na receita dos municípios do RJ (2009–2013), com os municípios
#     petrodependentes destacados.
#
# O capítulo 7 (Campos dos Goytacazes) NÃO tem mapa: sua única figura espacial
# é a série de votos por grupo político (Figura 6.1 do PDF; não é mapa).
#
# Decisões cartográficas (justificadas em saidas/MAPAS.md):
#   1. PROJEÇÃO — Albers equal-area (conforme) com paralelos padrão próprios
#      para o Brasil e para o RJ. Nunca latitude/longitude crua (plate carrée),
#      que infla a escala leste-oeste nas latitudes baixas. O equal-area é o
#      que se espera de um coroplético: área pintada proporcional a área real.
#   2. CLASSES — no per capita, classes geométricas de razão ~4-5 (a variável
#      cobre 4 ordens de magnitude); na dependência, os SEIS GRAUS já definidos
#      em R/00_tratamento.R (mesma régua dos caps. 3, 4, 5 e 9). Nada de
#      `limits=` que descarte município em silêncio.
#   3. AUSÊNCIA — "sem repasse" tem cor neutra própria (#E6E6E6) e entrada
#      própria na legenda; ausência não vira zero nem a classe mais clara.
#   4. LEITURA — escala gráfica e norte; rótulos diretos com linha-guia;
#      contorno duplo (branco + navy) dos municípios destacados, que sobrevive
#      a P&B e a daltonismo; paleta sequencial da casa (R/viz_tema.R).
#   5. TEMA — tema_livro_mapa() de R/viz_tema.R (fundo branco, sem eixos),
#      com a fonte sans do livro (Latin Modern Sans) quando instalada.
#
# Uso:
#   Rscript R/figuras/mapas.R
#
# Saídas:
#   saidas/preview/mapa_*.png         prévias 200 dpi (leitura/revisão)
#   saidas/pdf/mapa_*.pdf             vetorial para integração no livro
#   saidas/mapas_rj_classificacao.csv         apoio à revisão do cap. 9
#   saidas/mapas_br_primeiro_repasse_2020.csv apoio à revisão do cap. 3
#
# Requer: sf, ggplot2, dplyr, tidyr, scales, ggspatial, ggrepel, units.
# Os dados são os mesmos arquivos que os capítulos já carregam do OSF
# (nada é sintético; ver `dados_entrada` abaixo).
# ============================================================================

# ---------------------------------------------------------------------------
# 0. Caminhos, dependências e tema da casa
# ---------------------------------------------------------------------------
options(stringsAsFactors = FALSE, scipen = 9999)

# Raiz do projeto. Dois modos de uso: (a) executado como script, a partir de
# qualquer diretório, pelo caminho do --file; (b) `source()`ado por um chunk do
# Quarto, quando o diretório de trabalho JÁ é a raiz do livro. A ordem importa:
# dentro do `quarto render`, commandArgs() traz o --file do processo do Quarto,
# não o deste script — por isso o wd é testado primeiro.
.raiz_projeto <- function() {
  .sobe_ate_quarto <- function(d) {
    d <- normalizePath(d, winslash = "/", mustWork = FALSE)
    for (i in seq_len(8)) {
      if (file.exists(file.path(d, "_quarto.yml"))) return(d)
      pai <- dirname(d)
      if (identical(pai, d)) break
      d <- pai
    }
    NULL
  }
  r <- .sobe_ate_quarto(getwd())
  if (!is.null(r)) return(r)
  args <- commandArgs(trailingOnly = FALSE)
  f <- grep("^--file=", args, value = TRUE)
  if (length(f)) {
    r <- .sobe_ate_quarto(dirname(sub("^--file=", "", f[[1]])))
    if (!is.null(r)) return(r)
  }
  stop("Rode a partir do repositório do livro (não achei _quarto.yml).",
       call. = FALSE)
}
raiz <- .raiz_projeto()
if (!identical(normalizePath(getwd(), winslash = "/", mustWork = FALSE),
               normalizePath(raiz, winslash = "/", mustWork = FALSE))) {
  setwd(raiz)
}

.falta <- function(pkgs) {
  aus <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(aus)) {
    stop("Pacotes ausentes: ", paste(aus, collapse = ", "), call. = FALSE)
  }
}
.falta(c("sf", "ggplot2", "dplyr", "tidyr", "scales",
         "ggspatial", "ggrepel", "units"))

suppressPackageStartupMessages({
  library(sf)
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(scales)
  library(ggspatial)
  library(ggrepel)
  library(units)
})

# Tema único do livro (task-1) e definição única de petrodependência (F1b).
# O R/viz_tema.R é carregado num environment próprio e só os objetos usados por
# estes mapas são expostos. Motivo: quando o .qmd faz source() deste arquivo, os
# shims depreciados de viz_tema.R (theme_petro(), pal_continuo_petro, ...) não
# podem cair no ambiente do capítulo — mudariam a aparência de figuras que não
# são desta tarefa.
.env_livro <- new.env(parent = globalenv())
sys.source(file.path(raiz, "R", "viz_tema.R"), envir = .env_livro)
tema_livro_mapa <- .env_livro$tema_livro_mapa
pal_sequencial  <- .env_livro$pal_sequencial
pal_dose        <- .env_livro$pal_dose
cor_destaque    <- .env_livro$cor_destaque
source(file.path(raiz, "R", "00_tratamento.R"))
# população dos Censos (carregar_populacao_censos) vive em 00_util.R
if (!exists("carregar_populacao_censos", mode = "function"))
  source(file.path(raiz, "R", "figuras", "00_util.R"))

# Geometria esférica desligada: operações planas sobre malhas projetadas.
sf::sf_use_s2(FALSE)

# Fonte sans do livro (Latin Modern Sans = fonte dos títulos do PDF). Se não
# estiver instalada, cai na fonte do device — portátil, sem quebrar o build.
.fonte_livro <- function(familia = "Latin Modern Sans") {
  ok <- tryCatch({
    f <- if (exists("match_fonts", envir = asNamespace("systemfonts"))) {
      systemfonts::match_fonts(familia)
    } else {
      systemfonts::match_font(familia)
    }
    nzchar(f$path[1])
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (isTRUE(ok)) familia else ""
}
## PDF device (grDevices) não resolve a família por nome; usar a fonte do device.
fonte_mapa <- ""

dir_preview <- file.path(raiz, "saidas", "preview")
dir_pdf     <- file.path(raiz, "saidas", "pdf")
dir.create(dir_preview, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_pdf, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------------------
# 1. Configuração cartográfica
# ---------------------------------------------------------------------------
# Projeções Albers equal-area (conforme a nomenclatura: área preservada).
# Brasil: paralelos padrão -5 e -35 abraçam a extensão 5,3°N–33,8°S; meridiano
# central -52°. RJ: paralelos -21 e -23,5 abraçam 20,8°S–23,4°S; central -42,5°.
crs_brasil <- paste0("+proj=aea +lat_1=-5 +lat_2=-35 +lat_0=-12 +lon_0=-52 ",
                     "+x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs")
crs_rio    <- paste0("+proj=aea +lat_1=-21 +lat_2=-23.5 +lat_0=-22.2 ",
                     "+lon_0=-42.5 +x_0=0 +y_0=0 +ellps=GRS80 +units=m +no_defs")

# Classes do per capita (R$/hab/ano, preços de jan/2023). Razão ~4-5 entre
# limites: a variável observada vai de R$ 0,002 a R$ 16.726/hab (4 ordens de
# magnitude), de modo que uma escala contínua deixaria 99% do país na mesma
# cor e não permitiria ler as diferenças que o capítulo discute.
cortes_br <- c(0, 5, 25, 100, 500, 1000, Inf)
rotulos_br <- c("até 5", "5 a 25", "25 a 100", "100 a 500",
                "500 a 1.000", "mais de 1.000")

# Graus do livro, de R/00_tratamento.R; rótulos com os limites explícitos.
graus <- levels(categorizar_dependencia(0))
rotulos_graus <- c("Insignificante (até 1%)", "Independente (1–5%)",
                   "Baixa (5–10%)", "Moderada (10–15%)", "Alta (15–25%)",
                   "Ext. Alta (mais de 25%)")
names(rotulos_graus) <- graus

cor_sem_repasse <- "#E6E6E6"   # cinza da casa para ausência (nunca branco)

# ---------------------------------------------------------------------------
# 2. Dados de entrada (os mesmos dos capítulos; nada sintético)
# ---------------------------------------------------------------------------
dados_entrada <- list(
  mapa_royalties  = "dados/osf/bancos_base/mapa_royalties.Rda",
  banco_relatorio = "dados/osf/bancos_base/banco_relatorio.Rda",
  estado          = "dados/osf/bancos_base/estado.Rda",
  mapa_rj_2024    = "dados/osf/artigo_vertice/bancos/mapa_rj_2024.Rda",
  unificado       = "dados/impactos/unificado_royalties_receitas.Rda"
)

.le <- function(caminho, obj) {
  p <- path.expand(caminho)
  if (!file.exists(p)) stop("Dado não encontrado: ", p, call. = FALSE)
  e <- new.env(parent = emptyenv())
  load(p, envir = e)
  get(obj, envir = e)
}

# ---------------------------------------------------------------------------
# 2-3. Preparação e validação (função: o .qmd chama sem executar o runner)
# ---------------------------------------------------------------------------
# Retorna as malhas projetadas e os objetos que o runner usa nos CSVs.
prepara_mapas <- function(mapa_roy = NULL, banco = NULL, estado = NULL) {
  # ----- 2a. Brasil: malha municipal 2020 + valores deflacionados -------------
  # `mapa_royalties` guarda a malha municipal 2004–2020 (uma linha por município-
  # ano, valores NOMINAIS). `banco_relatorio` guarda o mesmo município-ano com a
  # série deflacionada pelo IPCA (jan/2023) usada no capítulo. A malha vem de um,
  # o valor do outro; o join é validado abaixo.
  # Os objetos podem vir prontos do capítulo (evita recarregar 289 MB de malha
  # durante o render); sem eles, o runner lê os .Rda do OSF.
  if (is.null(mapa_roy)) mapa_roy <- .le(dados_entrada$mapa_royalties, "mapa_royalites")
  if (is.null(banco))    banco    <- .le(dados_entrada$banco_relatorio, "banco_relatorio")
  banco  <- ungroup(banco)
  if (is.null(estado))   estado   <- .le(dados_entrada$estado, "estado")

  malha_2020 <- mapa_roy |>
    filter(ano == 2020) |>
    select(id_municipio, geometry)
  stopifnot(!anyDuplicated(malha_2020$id_municipio))

  # Valores de 2020 da série S3 (royalties + PE pagos pela ANP; receita
  # líquida do SICONFI), em R$ de jan/2023; população dos Censos de 2010 e 2022,
  # interpolada para 2020 (R/dados/08_populacao_censos.R).
  # Quem a ANP não pagou em 2020 fica "Sem repasse" (NA no per capita).
  if (!exists("deflator_ipca")) source(file.path(raiz, "R", "deflator_ipca.R"))
  fator_2020 <- deflator_ipca$fator_ipca[deflator_ipca$ano == 2020]
  s3_2020 <- dependencia_anual(carregar_serie_s3(raiz)) |>
    filter(ano == 2020) |>
    transmute(id_municipio, rendas_2020 = rendas_petroleo, receita_2020 = receita_orc_liq)
  pop_2020 <- carregar_populacao_censos(raiz) |>
    filter(ano == 2020) |>
    transmute(id_municipio = as.numeric(id_municipio), populacao = pop_censo)
  brasil <- banco |>
    filter(ano == 2020) |>
    transmute(id_municipio = as.numeric(id_municipio), municipio, sigla_uf) |>
    left_join(pop_2020, by = "id_municipio", relationship = "one-to-one") |>
    left_join(s3_2020, by = "id_municipio", relationship = "one-to-one") |>
    mutate(royalties_defl = if_else(rendas_2020 > 0, rendas_2020 * fator_2020, NA_real_),
           receita_defl   = receita_2020 * fator_2020) |>
    inner_join(malha_2020, by = "id_municipio") |>
    st_as_sf() |>
    mutate(roy_pc     = royalties_defl / populacao,
           receita_pc = receita_defl / populacao)
  n_recebe_2020 <- sum(s3_2020$rendas_2020 > 0, na.rm = TRUE)

  # ----- 2b. RJ: malha 2024 + dependência de 2009-2013 (regra única) ---------
  # Mesma régua do livro: R/00_tratamento.R sobre a série S3 (royalties + PE da
  # ANP / receita líquida do SICONFI), janela de tratamento 2009-2013, soma sobre
  # soma em anos pareados. Destacados: os graus Alta e Ext. Alta (grau_alto()),
  # a mesma lista dos modelos do capítulo. Sem exclusões ad hoc.
  malha_rj <- .le(dados_entrada$mapa_rj_2024, "mapa_rj_2024") |>
    distinct(code_muni, .keep_all = TRUE) |>
    select(code_muni, municipio, geom)

  dose_rj <- calcular_dependencia(carregar_serie_s3(raiz), .janela_tratamento) |>
    adicionar_dose() |>
    filter(sigla_uf == "RJ")
  rj_valores <- dose_rj |>
    transmute(id = as.numeric(id_municipio), perc_dose = perc_petrodependencia, n_anos)

  rj <- malha_rj |>
    mutate(id = as.numeric(code_muni)) |>
    inner_join(rj_valores, by = "id") |>
    mutate(classe = categorizar_dependencia(perc_dose),
           dependente = grau_alto(classe) %in% TRUE)

  # ---------------------------------------------------------------------------
  # 3. Validação (o mapa não pode ser uma promessa; é uma conferência)
  # ---------------------------------------------------------------------------
  stopifnot(
    nrow(brasil) == 5570,                              # municípios em 2020
    !anyDuplicated(brasil$id_municipio),
    all(st_is_valid(brasil)),
    sum(!is.na(brasil$roy_pc)) == n_recebe_2020,       # recebedores da ANP em 2020
    nrow(rj) == 92,                                    # municípios do RJ
    !anyDuplicated(rj$id),
    all(st_is_valid(rj)),
    # a lista do mapa é, por objeto, a da função de tratamento (P3)
    setequal(rj$id[rj$dependente],
             as.numeric(dose_rj$id_municipio[grau_alto(dose_rj$categoria_dose) %in% TRUE]))
  )

  registrar_lista_tratados("cap9_mapa", rj$id[rj$dependente], uf = "RJ", raiz = raiz)
  brasil_a <- st_transform(brasil, crs_brasil)
  estado_a <- st_transform(estado, crs_brasil)
  rj_a     <- st_transform(rj, crs_rio)

  area_br <- sum(as.numeric(st_area(brasil_a))) / 1e6
  area_rj <- sum(as.numeric(st_area(rj_a))) / 1e6
  # Conferência de projeção contra a área oficial (IBGE): tolerância de 1,5%.
  stopifnot(area_br > 8380000, area_br < 8640000)   # IBGE: 8,51 mi km²
  stopifnot(area_rj > 43100,   area_rj < 44400)     # IBGE: 43,75 mil km²

  list(brasil_a = brasil_a, estado_a = estado_a, rj_a = rj_a,
       rj = rj, banco = banco, brasil = brasil,
       area_br = area_br, area_rj = area_rj)
}

# ---------------------------------------------------------------------------
# 4. Ajustes de legenda específicos de mapa (tamanho, não cor/tema)
# ---------------------------------------------------------------------------
# O tema e as paletas vêm de R/viz_tema.R; aqui só se ajusta o espaçamento das
# chaves de legenda, que num mapa com 6-7 classes ocupa mais espaço que num
# gráfico de linha.
ajusta_mapa <- function() {
  list(
    theme(legend.text      = element_text(size = rel(0.80)),
          legend.title     = element_text(size = rel(0.84)),
          legend.key.size  = unit(0.34, "cm"),
          legend.spacing.x = unit(0.10, "cm"),
          legend.box.spacing = unit(0.08, "cm"),
          plot.margin      = margin(4, 6, 4, 4)),
    guides(fill = guide_legend(nrow = 2, byrow = TRUE,
                               title.position = "top",
                               override.aes = list(colour = "grey35",
                                                   linewidth = 0.12)))
  )
}

# ---------------------------------------------------------------------------
# 5. MAPA 3.2 — royalties per capita nos municípios do Brasil, 2020
# ---------------------------------------------------------------------------
mapa_brasil <- function(brasil_a, estado_a) {
  br <- brasil_a |>
    mutate(classe = cut(roy_pc, cortes_br, right = FALSE,
                        labels = rotulos_br),
           grupo = factor(if_else(is.na(roy_pc), "Sem repasse",
                                  as.character(classe)),
                          levels = c("Sem repasse", rotulos_br)))
  cores <- c("Sem repasse" = cor_sem_repasse,
             setNames(pal_sequencial[2:7], rotulos_br))

  # Rótulos: os cinco maiores valores per capita de 2020 (critério declarado
  # na legenda), com UF para situar o leitor no território.
  rot_sf <- br |>
    filter(!is.na(roy_pc)) |>
    slice_max(roy_pc, n = 5, with_ties = FALSE) |>
    st_point_on_surface() |>
    suppressWarnings()
  rot <- data.frame(
    X = st_coordinates(rot_sf)[, 1],
    Y = st_coordinates(rot_sf)[, 2],
    rotulo = paste0(rot_sf$municipio, " (", rot_sf$sigla_uf, ")")
  )

  ggplot() +
    # preenchimento primeiro; contorno estadual por cima para dar a grade
    geom_sf(data = br, aes(fill = grupo), colour = NA) +
    geom_sf(data = estado_a, fill = NA, colour = "grey45", linewidth = 0.32) +
    scale_fill_manual(values = cores, name = "R$ por habitante (2020)",
                      drop = FALSE) +
    geom_label_repel(data = rot, aes(X, Y, label = rotulo),
                     size = 2.35, label.size = 0, fill = "white",
                     family = fonte_mapa,
                     colour = "grey10", label.padding = unit(0.10, "lines"),
                     box.padding = 0.34, min.segment.length = 0,
                     segment.colour = "grey35", segment.size = 0.24,
                     max.overlaps = Inf, seed = 7) +
    annotation_scale(location = "bl", width_hint = 0.26, text_cex = 0.66,
                     text_family = fonte_mapa,
                     bar_cols = c("grey25", "white"), line_width = 0.35,
                     height = unit(0.18, "cm"),
                     pad_x = unit(0.12, "cm"), pad_y = unit(0.12, "cm")) +
    annotation_north_arrow(location = "tl", which_north = "true",
                           pad_x = unit(0.12, "cm"), pad_y = unit(0.12, "cm"),
                           height = unit(0.9, "cm"), width = unit(0.72, "cm"),
                           style = north_arrow_minimal(
                             line_col = "#0B3D6B", fill = "#0B3D6B",
                             text_col = "grey15", text_size = 6.2,
                             text_family = fonte_mapa)) +
    coord_sf(crs = crs_brasil, expand = FALSE) +
    tema_livro_mapa(base_family = fonte_mapa, legenda = "bottom") +
    ajusta_mapa() +
    labs(x = NULL, y = NULL)
}

# ---------------------------------------------------------------------------
# 6. MAPA 8.1 — dependência das petro-rendas nos municípios do RJ, 2009–2013
# ---------------------------------------------------------------------------
mapa_rj <- function(rj_a) {
  # Município sem receita declarada na janela fica sem grau: cinza claro, com
  # rótulo próprio na legenda (nunca "NA").
  sem_dose <- "Sem receita declarada"
  rj_a <- mutate(rj_a, classe = forcats::fct_na_value_to_level(classe, sem_dose))
  # Cor de área: as matizes de pal_dose. Alta e Ext. Alta (os petrodependentes)
  # levam a cor exata do livro; os quatro graus baixos são tintas da própria cor
  # (mistura com branco), porque em área a rampa precisa ir do claro ao escuro
  # com passos largos, e os seis tons de linha ficam indistinguíveis como fundo.
  stopifnot(all(graus %in% names(pal_dose)))
  tinta <- function(cor, a) {
    m <- grDevices::col2rgb(cor) / 255
    grDevices::rgb(t(1 - a * (1 - m)))
  }
  cores <- c(mapply(tinta, pal_dose[graus[1:4]], c(0.18, 0.38, 0.62, 0.86)),
             pal_dose[graus[5:6]], cor_sem_repasse)
  names(cores) <- c(graus, sem_dose)
  rotulos <- c(rotulos_graus, setNames(sem_dose, sem_dose))
  sel <- filter(rj_a, dependente)
  bb  <- st_bbox(rj_a)

  # Rótulos dos petrodependentes. Os costeiros vão para o mar (deslocamento em
  # km, com linha de chamada); os do interior ficam sobre o município.
  rot_sf <- suppressWarnings(st_point_on_surface(sel))
  desl <- tibble::tribble(~rotulo, ~dx, ~dy,
    "Paraty", 12, -30,                "Maricá", 5, -24,
    "Armação dos Búzios", 42, -14,    "Cabo Frio", 30, -34,
    "Rio das Ostras", 48, -14,        "Macaé", 58, -12,
    "Carapebus", 55, -8,              "Quissamã", 52, -6,
    "São João da Barra", 40, 2,       "Campos dos Goytacazes", 48, 22)
  rot <- data.frame(X = st_coordinates(rot_sf)[, 1],
                    Y = st_coordinates(rot_sf)[, 2],
                    rotulo = rot_sf$municipio) |>
    left_join(desl, by = "rotulo") |>
    mutate(dx = coalesce(dx, 0) * 1000, dy = coalesce(dy, 0) * 1000)
  stopifnot(nrow(rot) == nrow(sel))

  capital <- suppressWarnings(st_point_on_surface(filter(rj_a, municipio == "Rio de Janeiro")))
  stopifnot(nrow(capital) == 1)
  cx <- st_coordinates(capital)

  ggplot() +
    geom_sf(data = rj_a, aes(fill = classe), colour = "white", linewidth = 0.15) +
    # Contorno escuro fino nos petrodependentes: separa Alta de Ext. Alta dos
    # vizinhos também em P&B.
    geom_sf(data = sel, fill = NA, colour = "grey10", linewidth = 0.35) +
    scale_fill_manual(values = cores, breaks = names(cores),
                      labels = rotulos[names(cores)],
                      name = "Royalties e PE na receita,\n2009–2013", drop = TRUE) +
    annotate("text", x = cx[1], y = cx[2] - 2500, label = "Rio de Janeiro\n(capital)",
             size = 2.1, colour = "grey30", fontface = "italic", lineheight = 0.9,
             family = fonte_mapa) +
    annotate("text", x = bb[["xmin"]] + 0.55 * (bb[["xmax"]] - bb[["xmin"]]),
             y = bb[["ymin"]] + 6000, label = "Oceano Atlântico",
             size = 2.4, colour = "grey55", fontface = "italic", family = fonte_mapa) +
    geom_text_repel(data = rot, aes(X, Y, label = rotulo),
                    nudge_x = rot$dx, nudge_y = rot$dy,
                    size = 2.15, colour = "grey5", fontface = "bold",
                    family = fonte_mapa, bg.colour = "white", bg.r = 0.15,
                    box.padding = 0.25, point.padding = 0,
                    min.segment.length = 0.3, segment.colour = "grey25",
                    segment.size = 0.25, max.overlaps = Inf, seed = 3,
                    force = 1.5, max.iter = 20000) +
    annotation_scale(location = "br", width_hint = 0.15, text_cex = 0.6,
                     text_family = fonte_mapa, style = "ticks",
                     line_col = "grey30", text_col = "grey30", line_width = 0.3,
                     height = unit(0.14, "cm")) +
    coord_sf(crs = crs_rio, expand = FALSE,
             xlim = c(bb[["xmin"]] - 5000,  bb[["xmax"]] + 70000),
             ylim = c(bb[["ymin"]] - 12000, bb[["ymax"]] + 5000)) +
    tema_livro_mapa(base_family = fonte_mapa, legenda = "right") +
    theme(legend.position = "inside", legend.position.inside = c(0.01, 0.99),
          legend.justification = c(0, 1), legend.key.size = unit(0.36, "cm"),
          legend.text = element_text(size = rel(0.78)),
          legend.title = element_text(size = rel(0.82)),
          plot.margin = margin(2, 2, 2, 2)) +
    guides(fill = guide_legend(override.aes = list(colour = "grey60", linewidth = 0.15))) +
    labs(x = NULL, y = NULL,
         caption = paste0("Fonte: ANP (royalties e participações especiais) e Tesouro Nacional/SICONFI ",
                          "(receita orçamentária líquida),\nsérie do livro.\n",
                          "Nota: contorno escuro = municípios petrodependentes (graus Alta e Ext. Alta, ",
                          "acima de 15%). Projeção de Albers."))
}

# ---------------------------------------------------------------------------
# 7. Saída
# ---------------------------------------------------------------------------
# Mesmo contrato das demais figuras: PNG 200 dpi para leitura + PDF vetorial
# (cairo_pdf, fonte embutida) para o livro. O PNG 200 dpi é o arquivo que o
# ciclo de revisão visual lê; o PDF é o que entra no PDF do livro.
salva_mapa <- function(p, nome, largura, altura) {
  png <- file.path(dir_preview, paste0(nome, ".png"))
  pdf <- file.path(dir_pdf, paste0(nome, ".pdf"))
  ggsave(png, plot = p, width = largura, height = altura, units = "in",
         dpi = 200, bg = "white", limitsize = FALSE)
  ggsave(pdf, plot = p, width = largura, height = altura, units = "in",
         bg = "white", device = grDevices::cairo_pdf, limitsize = FALSE)
  message(sprintf("  [mapa] %-42s %.2f x %.2f pol.", nome, largura, altura))
  invisible(c(png = png, pdf = pdf))
}

# ---------------------------------------------------------------------------
# 8. Tabelas de apoio para a revisão (não são figuras; são evidência)
# ---------------------------------------------------------------------------
# ---------------------------------------------------------------------------
# 8-9. Runner: executa tudo e grava as saídas
# ---------------------------------------------------------------------------
# Chamado só quando o arquivo é executado (Rscript). Quando o script é
# apenas source()ado pelo .qmd, ficam disponíveis apenas as funções e as
# constantes cartográficas — sem renderizar nada nem gravar arquivo.
main <- function() {
  d <- prepara_mapas()
  list2env(d, envir = environment())   # brasil_a, estado_a, rj_a, rj, banco, area_br, area_rj
  # (a) Classificação dos 92 municípios fluminenses com as notas que o autor
  #     precisa decidir: a 13ª acima do corte e as percentagens > 100%.
  nota_rj <- function(id, perc, n) {
    if (is.na(perc)) return("sem dose: receita ausente na maior parte de 2009-2013")
    if (n < 5) return(paste0("dose sobre ", n, " anos pareados de 5"))
    ""
  }
  rj_tab <- rj |>
    st_drop_geometry() |>
    transmute(id_municipio = as.character(code_muni),
              municipio,
              perc_dose_2009_2013 = round(perc_dose, 2),
              n_anos,
              classe  = as.character(classe),
              dependente,
              nota = mapply(nota_rj, id_municipio, perc_dose, n_anos)) |>
    arrange(desc(perc_dose_2009_2013))

  # (b) Municípios cuja primeira (ou única) receita registrada é 2020 — a
  #     concentração de "novos" em 2020 ajuda a explicar ilhas escuras no mapa
  #     nacional e é uma pendência de dados, não uma escolha de escala.
  primeiro_repasse <- banco |>
    filter(!is.na(royalties_deflacionado) & royalties_deflacionado > 0) |>
    group_by(id_municipio) |>
    summarise(primeiro_ano = min(ano), ultimo_ano = max(ano),
              n_anos_pos = n(), .groups = "drop") |>
    filter(primeiro_ano == 2020) |>
    left_join(banco |>
                filter(ano == 2020) |>
                select(id_municipio, municipio, sigla_uf,
                       royalties_deflacionado, populacao,
                       perc_royalties),
              by = "id_municipio") |>
    mutate(roy_pc_2020 = royalties_deflacionado / populacao) |>
    arrange(desc(roy_pc_2020)) |>
    transmute(id_municipio, municipio, sigla_uf,
              royalties_defl_2020 = round(royalties_deflacionado, 0),
              roy_pc_2020 = round(roy_pc_2020, 1),
              perc_royalties_2020 = round(perc_royalties, 2),
              n_anos_pos)

  write.csv(rj_tab, file.path(raiz, "saidas",
                              "mapas_rj_classificacao.csv"),
            row.names = FALSE, na = "")
  write.csv(primeiro_repasse, file.path(raiz, "saidas",
                                        "mapas_br_primeiro_repasse_2020.csv"),
            row.names = FALSE, na = "")

  # ---------------------------------------------------------------------------
  # 9. Execução
  # ---------------------------------------------------------------------------
  p_brasil <- mapa_brasil(brasil_a, estado_a)
  p_rj     <- mapa_rj(rj_a)

  salva_mapa(p_brasil, "mapa_royalties_brasil_2020", largura = 6.1, altura = 6.6)
  salva_mapa(p_rj,     "mapa_rj_petrodependentes_2009_2013",
             largura = 6.1, altura = 5.5)

  # Resumo numérico para o log de quem roda (não é console: é conferência)
  cat("\n== Mapas gerados ==\n")
  cat("Brasil: n =", nrow(brasil),
      "| sem repasse =", sum(is.na(brasil$roy_pc)), "| área (mi km²) =",
      round(area_br / 1e6, 2), "\n")
  cat("Classes per capita 2020:\n")
  print(table(cut(brasil$roy_pc, cortes_br, right = FALSE,
                  labels = rotulos_br), useNA = "ifany"))
  cat("\nRJ: n =", nrow(rj), "| dependentes =", sum(rj$dependente, na.rm = TRUE),
      "| área (mil km²) =", round(area_rj / 1e3, 1), "\n")
  cat("Classes de dependência (2009–2013):\n")
  print(table(rj$classe, useNA = "ifany"))
  cat("\nArquivos:\n")
  cat(paste0("  ", list.files(dir_preview, pattern = "^mapa_", full.names = TRUE)),
      sep = "\n")

}

if (sys.nframe() == 0L) main()
