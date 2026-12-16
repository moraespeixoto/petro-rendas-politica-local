# anp_pe_parser.R
# Funções de leitura das tabelas de distribuição da participação especial (PE)
# publicadas pela ANP, uma tabela por pagamento. Não grava nada: é chamado
# por R/dados/02_pe_anp.R.
#
# Cada tabela (PDF, ou planilha Excel com extensão .pdf ou .xls) traz:
#   - a data de pagamento ("crédito em", "data de pagamento", "creditada em");
#   - o período de referência ("competência", "período de referência");
#   - uma linha por município no formato NOME-UF, com o valor em R$;
#   - o total distribuído aos municípios ("Municípios" ou "Total Municípios").
# A soma das linhas municipais tem de bater com o total da própria tabela:
# essa é a âncora interna de cada arquivo (ver FICHAS_EXTRACAO/anp.participacao_especial.md).

UFS <- c("AC", "AL", "AM", "AP", "BA", "CE", "DF", "ES", "GO", "MA", "MG", "MS",
         "MT", "PA", "PB", "PE", "PI", "PR", "RJ", "RN", "RO", "RR", "RS", "SC",
         "SE", "SP", "TO")

NUM_BR <- "-?\\(?[0-9]{1,3}(?:\\.[0-9]{3})*,[0-9]{2}\\)?"

num_br <- function(x) {
  neg <- grepl("^-|^\\(", x)
  v <- as.numeric(sub(",", ".", gsub("[().-]", "", x), fixed = TRUE))
  ifelse(neg, -v, v)
}

fmt_br <- function(v) formatC(round(v, 2), format = "f", digits = 2, big.mark = ".",
                              decimal.mark = ",")

# Texto da tabela, uma linha por linha física. Planilhas viram linhas com as
# células separadas por três espaços e os números no formato brasileiro, para
# que um único analisador sirva às duas origens.
linhas_tabela <- function(arq) {
  tipo <- system2("file", c("-b", shQuote(arq)), stdout = TRUE)
  if (grepl("PDF", tipo)) {
    return(system2("pdftotext", c("-layout", shQuote(arq), "-"), stdout = TRUE))
  }
  if (!grepl("Composite Document|Excel|Zip|OOXML", tipo)) {
    stop("formato não reconhecido: ", arq, " (", tipo, ")")
  }
  folhas <- readxl::excel_sheets(arq)
  out <- character()
  for (fo in folhas) {
    x <- suppressMessages(readxl::read_excel(arq, sheet = fo, col_names = FALSE,
                                             col_types = "list"))
    if (!nrow(x)) next
    for (i in seq_len(nrow(x))) {
      cel <- vapply(x[i, ], function(z) {
        z <- z[[1]]
        if (is.null(z) || (length(z) == 1 && is.na(z))) return(NA_character_)
        if (is.numeric(z)) return(fmt_br(z))
        if (inherits(z, "POSIXt") || inherits(z, "Date")) return(format(z, "%d/%m/%Y"))
        as.character(z)
      }, character(1))
      cel <- cel[!is.na(cel) & nzchar(trimws(cel))]
      out <- c(out, paste(cel, collapse = "   "))
    }
  }
  out
}

MESES <- c(jan = 1, fev = 2, mar = 3, abr = 4, mai = 5, jun = 6, jul = 7, ago = 8,
           set = 9, out = 10, nov = 11, dez = 12)
mes_pt <- function(s) unname(MESES[substr(tolower(iconv(s, to = "ASCII//TRANSLIT")), 1, 3)])

# Data de pagamento a partir do cabeçalho. Devolve list(data, origem).
data_pagamento <- function(cab) {
  t <- paste(cab, collapse = " ")
  t <- gsub("\\s+", " ", t)
  m <- regmatches(t, regexec("(?i)cr[ée]dito em:? ?([0-9]{1,2})/([0-9]{1,2})/([0-9]{4})", t, perl = TRUE))[[1]]
  if (length(m)) return(list(data = as.Date(sprintf("%s-%s-%s", m[4], m[3], m[2])), origem = "cabecalho"))
  m <- regmatches(t, regexec("(?i)pagamento:? ?([0-9]{1,2})[-/]([0-9]{1,2})[-/]([0-9]{4})", t, perl = TRUE))[[1]]
  if (length(m)) return(list(data = as.Date(sprintf("%s-%s-%s", m[4], m[3], m[2])), origem = "cabecalho"))
  m <- regmatches(t, regexec("(?i)pagamento:? ?([0-9]{1,2})-([a-zç]{3})[a-zç]*-([0-9]{2,4})", t, perl = TRUE))[[1]]
  if (length(m)) {
    a <- as.integer(m[4]); if (a < 100) a <- 2000L + a
    return(list(data = as.Date(sprintf("%d-%02d-%02d", a, mes_pt(m[3]), as.integer(m[2]))), origem = "cabecalho"))
  }
  m <- regmatches(t, regexec("(?i)(?:pagamento|creditada em):? ?([a-zç]+)(?: de | |[-/])([0-9]{4})", t, perl = TRUE))[[1]]
  if (length(m) && !is.na(mes_pt(m[2]))) {
    return(list(data = as.Date(sprintf("%s-%02d-15", m[3], mes_pt(m[2]))), origem = "cabecalho_mes"))
  }
  list(data = as.Date(NA), origem = NA_character_)
}

# Competência trimestral, quando declarada: c(trimestre, ano).
competencia <- function(cab) {
  t <- gsub("\\s+", " ", paste(cab, collapse = " "))
  m <- regmatches(t, regexec("(?i)([1-4]) ?[ºo°]? ?trim(?:estre|\\.)? ?(?:de )?([0-9]{4})", t, perl = TRUE))[[1]]
  if (length(m)) return(c(as.integer(m[2]), as.integer(m[3])))
  m <- regmatches(t, regexec("(?i)PE[- ]?([1-4])T_?([0-9]{4})", t, perl = TRUE))[[1]]
  if (length(m)) return(c(as.integer(m[2]), as.integer(m[3])))
  c(NA_integer_, NA_integer_)
}

# Calendário legal: a PE do trimestre é paga no segundo mês seguinte ao seu fim
# (1T em maio, 2T em agosto, 3T em novembro, 4T em fevereiro do ano seguinte).
pagamento_pela_competencia <- function(tri, ano) {
  if (is.na(tri)) return(as.Date(NA))
  mes <- c(5, 8, 11, 2)[tri]
  as.Date(sprintf("%d-%02d-15", ano + (tri == 4), mes))
}

# Analisa uma tabela. Devolve list(municipios = data.frame, meta = data.frame de 1 linha).
ler_tabela_pe <- function(arq) {
  lin <- linhas_tabela(arq)
  lin <- gsub(" ", " ", lin)
  cab <- head(lin[nzchar(trimws(lin))], 15)
  dp <- data_pagamento(cab)
  comp <- competencia(cab)
  if (is.na(dp$data)) {
    dp <- list(data = pagamento_pela_competencia(comp[1], comp[2]), origem = "competencia")
  }

  # Nome: palavras separadas por no máximo dois espaços (três ou mais separam
  # colunas, no PDF com layout e nas planilhas), hífen interno permitido
  # (Pindaré-Mirim), hífen da UF com ou sem espaços ("Pilar - AL").
  PAL <- "[A-Za-zÀ-ÿ'.]+"
  rx_mun <- sprintf("(%s(?: {1,2}%s)*(?:-%s(?: {1,2}%s)*)*?) ?- ?(%s)\\s+(%s)",
                    PAL, PAL, PAL, PAL, paste(UFS, collapse = "|"), NUM_BR)
  achados <- regmatches(lin, gregexpr(rx_mun, lin, perl = TRUE))
  pares <- unlist(achados)
  mun <- if (length(pares)) {
    p <- regmatches(pares, regexec(rx_mun, pares, perl = TRUE))
    data.frame(nome = trimws(vapply(p, `[`, "", 2)),
               uf = vapply(p, `[`, "", 3),
               valor = num_br(vapply(p, `[`, "", 4)),
               stringsAsFactors = FALSE)
  } else data.frame(nome = character(), uf = character(), valor = numeric())

  rx_tot <- sprintf("(?i)(?:^|\\s)(?:total )?munic[ií]pios\\s+(%s)", NUM_BR)
  lin_sem_esp <- gsub(" ", "", lin)
  rx_tot2 <- sprintf("(?i)(?:^|total)munic[ií]pios(%s)", NUM_BR)
  tl <- regmatches(lin, regexec(rx_tot, lin, perl = TRUE))
  sem <- lengths(tl) == 0
  tl[sem] <- regmatches(lin_sem_esp[sem], regexec(rx_tot2, lin_sem_esp[sem], perl = TRUE))
  tots <- vapply(tl[lengths(tl) > 0], `[`, "", 2)
  total <- if (length(tots)) num_br(tots[1]) else NA_real_

  meta <- data.frame(arquivo = basename(arq),
                     data_pagamento = dp$data, origem_data = dp$origem,
                     comp_tri = comp[1], comp_ano = comp[2],
                     n_municipios = nrow(mun), soma_municipios = sum(mun$valor),
                     total_tabela = total,
                     n_totais_achados = length(tots),
                     stringsAsFactors = FALSE)
  list(municipios = mun, meta = meta)
}
