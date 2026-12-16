# R/figuras/00_util.R
# Casa de estilo única das figuras não-mapa de *Petro-rendas e Política Local*.
#
# Contrato deste arquivo (usado por todos os scripts R/figuras/0*.R):
#   * raiz_projeto()      raiz do repositório (procura _quarto.yml para cima)
#   * tema_fig()          tema ggplot2 da casa. Usa R/viz_tema.R quando ele
#                         existe e exporta um tema reconhecível; senão usa o
#                         fallback local (theme_minimal endurecido).
#   * palette_*           paletas fixas e reusadas: dose ordenada, grupo binário,
#                         destaque/contexto. Todas auditáveis em cinza e daltonismo.
#   * fmt_*               rótulos em PT-BR (vírgula decimal, ponto de milhar).
#   * salva_fig()         grava PNG 200 dpi em saidas/preview/ e PDF
#                         vetorial em saidas/pdf/.
#   * coefs_es()/coefs_did()/coefs_lm()  coeficientes -> data frame arrumado
#                         (estimate, conf.low, conf.high), nunca por posição.
#
# Regra: nenhuma figura define tema, escala ou paleta localmente. Se algo
# precisa mudar, muda aqui e vale para o sistema inteiro.

# ---------------------------------------------------------------------------
# 0. Caminhos e dependências
# ---------------------------------------------------------------------------
options(stringsAsFactors = FALSE, scipen = 9999)

raiz_projeto <- function() {
  d <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:8) {
    if (file.exists(file.path(d, "_quarto.yml"))) return(d)
    pai <- dirname(d)
    if (identical(pai, d)) break
    d <- pai
  }
  stop("Não achei a raiz do projeto (nenhum _quarto.yml acima do wd).", call. = FALSE)
}

.dir_figuras <- function(...) file.path(raiz_projeto(), "R", "figuras", ...)
.dir_preview <- function(...) {
  p <- file.path(raiz_projeto(), "saidas", "preview", ...)
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  p
}
.dir_pdf <- function(...) {
  p <- file.path(raiz_projeto(), "saidas", "pdf", ...)
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  p
}
# Impressão digital dos insumos do tratamento (série S3 e R/00_tratamento.R)
# mais os arquivos extras de cada cache: um cache só vale com os mesmos insumos.
.insumos_tratamento <- function(...) {
  arqs <- file.path(raiz_projeto(), c("DADOS/serie_s3/serie_s3.csv", "R/00_tratamento.R", ...))
  if (!all(file.exists(arqs))) stop("insumo ausente: ", paste(arqs[!file.exists(arqs)], collapse = ", "))
  unname(tools::md5sum(arqs))
}

# População dos Censos 2000, 2010 e 2022, interpolada (R/dados/08_populacao_censos.R)
carregar_populacao_censos <- function(raiz = raiz_projeto()) {
  f <- file.path(raiz, "DADOS", "ibge", "populacao_censos_municipio_ano.csv")
  if (!file.exists(f)) stop("população dos censos ausente: rode R/dados/08_populacao_censos.R: ", f)
  p <- utils::read.csv(f, colClasses = c(id_municipio = "character"))
  if (anyDuplicated(p[c("id_municipio", "ano")])) stop("população dos censos com município-ano duplicado")
  p[c("id_municipio", "ano", "pop_censo")]
}

.dir_cache <- function(...) {
  p <- file.path(raiz_projeto(), "saidas", "cache", ...)
  dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
  p
}

.falta <- function(pkgs) {
  ausentes <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(ausentes)) {
    stop("Pacotes ausentes: ", paste(ausentes, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}
.falta(c("ggplot2", "dplyr", "tidyr", "tibble", "scales", "forcats", "patchwork"))

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(scales)
  library(forcats)
})

# ---------------------------------------------------------------------------
# 1. Tema da casa
# ---------------------------------------------------------------------------
# O tema externo (task-1, R/viz_tema.R) é procurado em um environment próprio,
# para não poluir o global e para não quebrar esta casa se ele ainda estiver
# em construção. Contrato acertado com viz-diagnostico: tema_livro() é o tema;
# pal_dose, pal_categorica, pal_antes_depois, pal_destaque, escala_cor_dose(),
# escala_fill_dose(), num_ptbr() etc. são os objetos exportados.
.tema_externo <- local({
  arq <- file.path(raiz_projeto(), "R", "viz_tema.R")
  if (!file.exists(arq)) return(NULL)
  env <- new.env(parent = globalenv())
  ok <- tryCatch({ sys.source(arq, envir = env); TRUE },
                 error = function(e) { message("viz_tema.R não carregou: ", conditionMessage(e)); FALSE })
  if (!ok) return(NULL)
  list(env = env)
})

# Lê um objeto do viz_tema.R, ou devolve o padrão local.
.pega <- function(nome, padrao = NULL) {
  if (!is.null(.tema_externo) &&
      exists(nome, envir = .tema_externo$env, inherits = FALSE)) {
    return(get(nome, envir = .tema_externo$env, inherits = FALSE))
  }
  padrao
}

# Observação: NÃO usamos usa_locale_ptbr() (OutDec = ","). Ele faz o rótulo
# default do scales colidir com o big.mark e emite aviso, e todos os rótulos
# desta casa passam por fmt_* com decimal.mark = "," explícito.

.informa_tema <- function() {
  if (is.null(.tema_externo)) "fallback local (R/figuras/00_util.R)"
  else "R/viz_tema.R::tema_livro()"
}

# tema_fig(): a única porta de tema das figuras. base_size segue o corpo do
# texto do livro (12 pt) e é reduzido quando a figura sai em duas colunas.
tema_fig <- function(base_size = 11, base_family = "") {
  f <- .pega("tema_livro")
  if (!is.null(f)) {
    tema <- tryCatch(f(base_size = base_size, base_family = base_family),
                     error = function(e) tryCatch(f(base_size = base_size),
                                                  error = function(e2) f()))
    return(tema)
  }
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      # fundo branco: a figura imprime em P&B e a tela do livro é clara
      plot.background   = ggplot2::element_rect(fill = "white", colour = NA),
      panel.background  = ggplot2::element_rect(fill = "white", colour = NA),
      panel.border      = ggplot2::element_blank(),
      # grade só horizontal, finíssima; nenhuma vertical (Tufte)
      panel.grid.major.y = ggplot2::element_line(colour = "grey90", linewidth = 0.3),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor   = ggplot2::element_blank(),
      # eixos: sem linha, sem tique, texto legível no tamanho final
      axis.line        = ggplot2::element_blank(),
      axis.ticks       = ggplot2::element_blank(),
      axis.text        = ggplot2::element_text(colour = "grey25", size = ggplot2::rel(0.9)),
      axis.title       = ggplot2::element_text(colour = "grey15"),
      # títulos: hierarquia por peso, não por caixa
      plot.title       = ggplot2::element_text(face = "bold", colour = "grey10",
                                               size = ggplot2::rel(1.05), hjust = 0),
      plot.subtitle    = ggplot2::element_text(colour = "grey30",
                                               size = ggplot2::rel(0.88), hjust = 0),
      plot.caption     = ggplot2::element_text(colour = "grey35",
                                               size = ggplot2::rel(0.78), hjust = 0),
      plot.caption.position = "plot",
      plot.title.position   = "plot",
      # legendas: topo, sem caixa
      legend.position    = "top",
      legend.justification = "left",
      legend.title     = ggplot2::element_text(size = ggplot2::rel(0.9)),
      legend.text      = ggplot2::element_text(size = ggplot2::rel(0.88)),
      legend.key       = ggplot2::element_blank(),
      legend.background = ggplot2::element_blank(),
      legend.margin    = ggplot2::margin(0, 0, 0, 0),
      # facetas sem a caixa cinza do default
      strip.text       = ggplot2::element_text(face = "bold", hjust = 0,
                                               colour = "grey10", size = ggplot2::rel(0.92)),
      strip.background = ggplot2::element_blank(),
      strip.placement  = "outside",
      plot.margin      = ggplot2::margin(6, 10, 6, 6)
    )
}

# Atalho para figuras de duas colunas (largura ~ 8,5 cm no PDF do livro)
tema_fig_compacto <- function() tema_fig(base_size = 9)

# ---------------------------------------------------------------------------
# 2. Paletas fixas (auditadas: contraste, cinza e daltonismo)
# ---------------------------------------------------------------------------
# Se R/viz_tema.R existe, as paletas dele mandam (escala de dose única do livro).
# O fallback local abaixo repete a mesma semântica, para as figuras rodarem
# antes de o tema da casa chegar e depois herdarem-no sem mudar de cor.
.pal_dose_fallback <- c(
  "Insignificante" = "#649A99",
  "Independente"   = "#458891",
  "Baixa"          = "#26758A",
  "Moderada"       = "#076084",
  "Alta"           = "#09497F",
  "Ext. Alta"      = "#22267E"
)
# Dose é ORDENADA (0 a 5): paleta sequencial de luminância, segura em P&B e em
# daltonismo. Direção: mais escuro = mais exposição. Não é qualitativa.
palette_dose <- .pega("pal_dose", .pal_dose_fallback)

# Dois grupos (tratado vs controle; pré vs pós): azul x vermelho-alaranjado,
# com forma redundante na legenda. Distinguem-se em cinza e em deuteranopia.
.pal_cat <- .pega("pal_categorica", c(preto = "#222222", azul = "#0072B2",
                                      vermelho = "#D55E00", verde = "#009E73"))
# viz_tema.R nomeia com maiúscula ("Azul", "Vermelho"); local usa minúscula.
.cor_nomeada <- function(pal, nomes, posicao) {
  for (n in nomes) if (n %in% names(pal)) return(unname(pal[[n]]))
  unname(pal[[posicao]])
}
palette_grupo <- c(controle = .cor_nomeada(.pal_cat, c("Azul", "azul"), 2),
                   tratado  = .cor_nomeada(.pal_cat, c("Vermelho", "vermelho"), 3))
palette_pre_post <- .pega("pal_antes_depois",
                          c(antes = "#A9C8DE", depois = "#0B3D6B"))
names(palette_pre_post) <- c("pré-choque", "pós-choque")

# Destaque: um elemento em cor, o resto em cinza (técnica de highlighting).
.pal_dest <- .pega("pal_destaque", c(destaque = "#0c3547", referencia = "#767676"))
cor_destaque   <- .cor_nomeada(.pal_dest, c("Destaque", "destaque"), 1)
cor_contexto   <- .cor_nomeada(.pal_dest, c("Referência", "referencia"), 2)
cor_referencia <- "grey35"

# Rampa contínua (mapas e magnitudes): perceptualmente uniforme, P&B-safe.
palette_continuo <- .pega("pal_sequencial",
                          c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B"))

# Paletas nomeadas da casa expostas no global (os scripts referenciam por nome):
# a mesma família de R/viz_tema.R, com o fallback local quando ele não existe.
pal_categorica <- .pega("pal_categorica",
                        c(Preto = "#222222", Azul = "#0072B2",
                          Vermelho = "#D55E00", Verde = "#009E73"))
pal_sinal <- .pega("pal_sinal",
                   c(Negativo = "#0B3D6B", Nulo = "#767676", Positivo = "#C0602A"))

# Escalas prontas de dose: cor + tipo de linha redundantes (P&B/daltonismo).
# Se viz_tema.R já as define, usa as dele; senão monta localmente.
escala_cor_dose <- function(...) {
  f <- .pega("escala_cor_dose")
  if (!is.null(f)) return(f(...))
  list(
    ggplot2::scale_colour_manual(values = palette_dose, name = "Dose", ...),
    ggplot2::scale_linetype_manual(
      values = c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash"),
      name = "Dose", ...)
  )
}
escala_fill_dose <- function(...) {
  f <- .pega("escala_fill_dose")
  if (!is.null(f)) return(f(...))
  ggplot2::scale_fill_manual(values = palette_dose, name = "Dose", ...)
}

# ---------------------------------------------------------------------------
# 3. Formatos PT-BR
# ---------------------------------------------------------------------------
fmt_num <- function(x, d = 1) formatC(x, format = "f", digits = d,
                                      decimal.mark = ",", big.mark = ".")
fmt_pct <- function(x, d = 1) paste0(fmt_num(x, d), "%")
fmt_pp  <- function(x, d = 1) paste0(fmt_num(x, d), " p.p.")
# R$ com centavos zero suprimidos; milhares com ponto
fmt_brl <- function(x, d = 0, prefixo = "R$ ") {
  paste0(prefixo, formatC(x, format = "f", digits = d,
                          decimal.mark = ",", big.mark = "."))
}
# R$ 1,2 mil / R$ 34 mil / R$ 1,3 mi
fmt_brl_curto <- function(x) {
  dplyr::case_when(
    abs(x) >= 1e6 ~ paste0("R$ ", fmt_num(x / 1e6, 1), " mi"),
    abs(x) >= 1e3 ~ paste0("R$ ", fmt_num(x / 1e3, 0), " mil"),
    TRUE          ~ paste0("R$ ", fmt_num(x, 0))
  )
}
label_brl <- function(d = 0) {
  function(x) fmt_brl(x, d = d, prefixo = "")
}

# Escalas reutilizáveis
scale_y_brl   <- function(...) scale_y_continuous(labels = label_brl(0), ...)
scale_y_pct   <- function(...) scale_y_continuous(labels = function(x) fmt_num(x, 0), ...)
scale_x_ano   <- function(quebras = NULL) {
  if (is.null(quebras)) quebras <- scales::breaks_pretty(5)
  scale_x_continuous(breaks = quebras, minor_breaks = NULL,
                     expand = expansion(mult = c(0.02, 0.04)))
}

# Título/captions da casa: a figura afirma, não rotula
# labs_fig(): labs() que IGNORA argumentos NULL, para que uma segunda chamada
# (ex.: só título e caption) não apague o eixo definido antes.
labs_fig <- function(...) {
  args <- list(...)
  args <- args[!vapply(args, is.null, logical(1))]
  do.call(ggplot2::labs, args)
}

# ---------------------------------------------------------------------------
# 4. Salvamento
# ---------------------------------------------------------------------------
# PNG 200 dpi (prévia para leitura) + PDF vetorial (arquivo de integração no
# livro). O PNG leva o mesmo fundo branco do PDF.
# Manifesto de tamanhos: alimenta a revisão visual (10_revisao_visual.R) para
# a prévia sair no tamanho final de cada figura.
.manifesto <- function(nome = NULL, width = NULL, height = NULL) {
  arq <- .dir_cache("manifesto_figuras.rds")
  m <- if (file.exists(arq)) readRDS(arq) else
    tibble::tibble(nome = character(), width = numeric(), height = numeric())
  if (!is.null(nome)) {
    m <- dplyr::filter(m, nome != !!nome)
    m <- dplyr::bind_rows(m, tibble::tibble(nome = nome, width = width, height = height))
    saveRDS(m, arq)
  }
  m
}

salva_fig <- function(p, nome, width = 7, height = 4.2, dpi = 200, verbose = TRUE) {
  stopifnot(inherits(p, c("ggplot", "patchwork", "gg")))
  .manifesto(nome, width, height)
  png <- .dir_preview(paste0(nome, ".png"))
  pdf <- .dir_pdf(paste0(nome, ".pdf"))
  ggplot2::ggsave(png, plot = p, width = width, height = height,
                  dpi = dpi, units = "in", bg = "white", limitsize = FALSE)
  ggplot2::ggsave(pdf, plot = p, width = width, height = height,
                  units = "in", bg = "white", device = grDevices::cairo_pdf,
                  limitsize = FALSE)
  if (verbose) message(sprintf("  [fig] %-34s %.1f x %.1f in -> %s", nome, width, height,
                               basename(png)))
  invisible(c(png = png, pdf = pdf))
}

# ---------------------------------------------------------------------------
# 5. Coeficientes -> data frame arrumado (nunca por posição)
# ---------------------------------------------------------------------------
# fixest: iplot() devolve x/ci_low/ci_high em ordem de aparição; aqui a extração
# é por nome de termo, com o ano de referência recolocado explicitamente em 0.
coefs_es <- function(modelo, ref, padrao_termo = "^event_time::(-?[0-9]+):") {
  ct <- fixest::coeftable(modelo)
  termos <- rownames(ct)
  m <- regmatches(termos, regexec(padrao_termo, termos))
  tem <- vapply(m, length, integer(1)) == 2
  if (!any(tem)) stop("Nenhum termo de event_time encontrado no modelo.", call. = FALSE)
  k <- as.numeric(vapply(m[tem], `[`, character(1), 2))
  out <- tibble(
    k         = k,
    estimate  = ct[tem, "Estimate"],
    std.error = ct[tem, "Std. Error"],
    conf.low  = ct[tem, "Estimate"] - 1.96 * ct[tem, "Std. Error"],
    conf.high = ct[tem, "Estimate"] + 1.96 * ct[tem, "Std. Error"],
    p.value   = ct[tem, "Pr(>|t|)"]
  ) |>
    bind_rows(tibble(k = ref, estimate = 0, std.error = 0,
                     conf.low = 0, conf.high = 0, p.value = NA_real_)) |>
    arrange(k)
  out
}

# Um ou vários fixest: β da interação dose × pós (termo exato, nunca posição)
coefs_did <- function(modelos, termo = "dose_num:pos2015") {
  purrr::imap_dfr(modelos, function(m, nm) {
    ct <- fixest::coeftable(m)
    if (!termo %in% rownames(ct)) {
      stop("Termo '", termo, "' ausente em ", nm, ".", call. = FALSE)
    }
    b  <- ct[termo, "Estimate"]
    se <- ct[termo, "Std. Error"]
    tibble(desfecho = nm, estimate = b, std.error = se,
           conf.low = b - 1.96 * se, conf.high = b + 1.96 * se,
           p.value = ct[termo, "Pr(>|t|)"], n = stats::nobs(m))
  })
}

# lm/glm: coeficiente de um termo exato, IC 95% (normal) e OR quando pedido
coefs_lm <- function(modelos, termo = "petro_dependentePetro-dependente",
                     exponenciar = FALSE) {
  purrr::imap_dfr(modelos, function(m, nm) {
    b  <- stats::coef(m)
    if (!termo %in% names(b)) stop("Termo '", termo, "' ausente em ", nm, ".", call. = FALSE)
    se <- sqrt(diag(stats::vcov(m)))[termo]
    lo <- b[[termo]] - 1.96 * se
    hi <- b[[termo]] + 1.96 * se
    if (exponenciar) {
      b <- exp(b); lo <- exp(lo); hi <- exp(hi); se <- NA_real_
    }
    tibble(desfecho = nm, estimate = b[[termo]], std.error = se,
           conf.low = lo, conf.high = hi,
           p.value = summary(m)$coefficients[termo, 4],
           n = stats::nobs(m))
  })
}

# ---------------------------------------------------------------------------
# 6. Utilitários de honestidade da escala
# ---------------------------------------------------------------------------
# Efeito de um deslocamento de dose (0 -> 5) em % do valor pré-choque.
# Para log(y): (exp(5β) - 1) * 100. Para y em nível: 5β / media_pre * 100.
# O IC é transformado monotonicamente; nada é recalculado por dentro.
efeito_pct <- function(estimate, conf.low, conf.high, escala = c("log", "nivel"),
                       media_pre = NA_real_) {
  escala <- match.arg(escala)
  if (escala == "log") {
    list(est = (exp(5 * estimate) - 1) * 100,
         lo  = (exp(5 * conf.low) - 1) * 100,
         hi  = (exp(5 * conf.high) - 1) * 100)
  } else {
    list(est = 5 * estimate / media_pre * 100,
         lo  = 5 * conf.low / media_pre * 100,
         hi  = 5 * conf.high / media_pre * 100)
  }
}

# Índice base 100 em um ano de referência, mantendo NA como lacuna
indexa <- function(x, ano, ano_ref) {
  base <- x[ano == ano_ref]
  if (!length(base) || all(is.na(base))) return(rep(NA_real_, length(x)))
  base <- base[!is.na(base)][1]
  100 * x / base
}

# Rótulo de referência do year zero em event study
rotulo_ref <- function(ref) paste0("ano de referência (", ref, ")")

message("[00_util] tema: ", .informa_tema())
