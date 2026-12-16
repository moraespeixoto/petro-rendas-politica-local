# 02_pe_anp.R
# Participação especial (PE) distribuída a cada município, por ano de
# pagamento.
#
# Fontes (ficha FICHAS_EXTRACAO/anp.participacao_especial.md):
#   - 2008-2020: Anuário Estatístico da ANP, dados abertos, PE por beneficiário,
#     em R$ mil (tabela 2.18 da edição 2018 para 2008-2017; tabela 2.20 da
#     edição 2021 para 2018-2020). O Anuário soma, por ano de pagamento, todas
#     as tabelas de distribuição (trimestrais, complementares, auditorias).
#   - 2005-2007: as tabelas de distribuição da ANP, uma por pagamento
#     (R/dados/anp_pe_parser.R), somadas pelo ano da data de pagamento.
#     O Anuário em dados abertos não cobre esses anos.
#
# Âncoras:
#   (A) interna, por tabela: soma das linhas municipais = total "Municípios"
#       da tabela (tolerância R$ 1); vale para toda tabela usada em 2005-2007;
#   (B) cruzada, Anuário × tabelas: nos anos em que as tabelas estão completas e
#       legíveis (ANOS_CRUZADOS), a soma das tabelas por município e ano de
#       pagamento reproduz o Anuário (tolerância R$ 50 mil por município-ano e
#       0,1% no total do ano). É o que autoriza juntar as duas fontes numa série:
#       mostra que medem a mesma coisa;
#   (C) as edições 2018 e 2021 do Anuário concordam em 2011-2017 (arredondamento
#       de R$ 1 mil).
# Municípios fora da lista do Anuário (ou de todas as tabelas do ano) recebem
# zero: a lista é a dos beneficiários, e (B) mostra que ela fecha com o total.
#
# Saída: DADOS/serie_s3/pe_municipio_ano.csv e R/dados/saidas/pe_ancoras.tsv.
# Uso: Rscript R/dados/02_pe_anp.R   (da raiz do repositório)

suppressMessages(library(dplyr))
source("R/dados/anp_comum.R")
source("R/dados/anp_pe_parser.R")

ANOS_TABELAS <- 2005:2007
ANOS_ANUARIO <- 2008:2020
ANOS_CRUZADOS <- c(2010L, 2011L, 2013L, 2017L, 2018L, 2020L)
TOL_TABELA <- 1          # R$, âncora interna
TOL_MUN <- 50            # R$ mil, âncora cruzada por município-ano
TOL_ANO <- 0.001         # fração, âncora cruzada por ano

ponte <- ler_ponte()

# --- tabelas de distribuição -------------------------------------------------
man <- read.delim("R/dados/anp_arquivos.tsv", colClasses = "character")
arqs <- man$caminho[grepl("^DADOS/anp/pe/", man$caminho)]
res <- lapply(arqs, ler_tabela_pe)
meta <- bind_rows(lapply(res, `[[`, "meta")) |>
  mutate(ano_pag = as.integer(format(data_pagamento, "%Y")))
tab <- bind_rows(lapply(res, function(r) if (nrow(r$municipios))
  cbind(r$municipios, arquivo = r$meta$arquivo))) |>
  left_join(meta |> select(arquivo, ano_pag), by = "arquivo") |>
  mutate(chave = chave_nome(nome, uf))

usar <- meta |> filter(ano_pag %in% ANOS_TABELAS)
ruim <- usar |> filter(is.na(total_tabela) | abs(soma_municipios - total_tabela) > TOL_TABELA |
                         n_municipios == 0)
if (nrow(ruim)) { print(as.data.frame(ruim)); stop("âncora interna falhou em tabela usada em 2005-2007") }
sem_data <- meta |> filter(is.na(ano_pag))
cat(sprintf("tabelas PE: %d lidas; %d usadas em %s; %d sem data de pagamento (fora de 2005-2007)\n",
            nrow(meta), nrow(usar), paste(range(ANOS_TABELAS), collapse = "-"), nrow(sem_data)))
# toda tabela sem data tem de ser de pasta posterior a 2007 (coberta pelo Anuário)
if (any(as.integer(substr(sem_data$arquivo, 1, 4)) < 2008)) stop("tabela anterior a 2008 sem data de pagamento")

# --- Anuário -----------------------------------------------------------------
ler_anuario <- function(f) {
  x <- read.csv2(f, fileEncoding = "UTF-8-BOM", colClasses = "character", check.names = FALSE)
  names(x) <- c("benef", "ano", "valor")
  br <- grepl(",", x$valor)
  v <- numeric(nrow(x))
  v[br] <- as.numeric(gsub(",", ".", gsub(".", "", x$valor[br], fixed = TRUE)))
  v[!br] <- as.numeric(x$valor[!br])
  if (anyNA(v)) stop(f, ": valor não numérico")
  x$valor <- v; x$ano <- as.integer(x$ano)
  x |> filter(grepl("^Munic[ií]pio de", benef)) |>
    mutate(b = trimws(sub("^Munic[ií]pio de +", "", benef)),
           uf = sub(".*[(-]([A-Z]{2})\\)?$", "\\1", b),
           nome = trimws(sub(" ?[(-][A-Z]{2}\\)?$", "", b)),
           chave = chave_nome(nome, uf))
}
a18 <- ler_anuario("DADOS/anp/anuario/ae2018_anuario-2018-abertos-tabela2-18.csv")
a21 <- ler_anuario("DADOS/anp/anuario/ae2021_anuario-2021-dados_abertos-tabela2-20.csv")
ov <- inner_join(a18, a21, by = c("chave", "ano"), suffix = c("18", "21")) |>
  mutate(d = valor18 - valor21)
if (!nrow(ov) || max(abs(ov$d)) > 0.5 + 1e-9) stop("âncora (C): edições do Anuário divergem (max ",
                                                   max(abs(ov$d)), " mil)")
an <- bind_rows(a18 |> filter(ano <= 2017), a21 |> filter(ano >= 2018)) |>
  filter(ano %in% ANOS_ANUARIO)

# --- âncora cruzada (B) ------------------------------------------------------
tq <- tab |> group_by(chave, ano = ano_pag) |> summarise(tab = sum(valor) / 1000, .groups = "drop")
cz <- full_join(an |> select(chave, ano, anuario = valor), tq, by = c("chave", "ano")) |>
  filter(ano %in% ANOS_CRUZADOS) |>
  mutate(id = codigo_ibge(chave, ponte)) |>
  group_by(id, ano) |>       # junta grafias (PARATI/PARATY) pelo código
  summarise(anuario = sum(anuario, na.rm = TRUE), tab = sum(tab, na.rm = TRUE),
            chaves = paste(unique(chave), collapse = "/"), .groups = "drop") |>
  mutate(dif = tab - anuario)
if (anyNA(cz$id)) stop("âncora (B): grafia sem código: ", paste(cz$chaves[is.na(cz$id)], collapse = ", "))
cz_ano <- cz |> group_by(ano) |> summarise(anuario = sum(anuario), tab = sum(tab), .groups = "drop") |>
  mutate(raz = tab / anuario)
dir.create("R/dados/saidas", showWarnings = FALSE)
write.table(cz |> filter(anuario != 0 | tab != 0) |> arrange(ano, id) |>
              mutate(across(c(anuario, tab, dif), \(v) round(v, 1))),
            "R/dados/saidas/pe_ancoras.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
print(as.data.frame(cz_ano), digits = 8)
if (any(abs(cz_ano$raz - 1) > TOL_ANO)) stop("âncora (B): total anual tabelas × Anuário fora da tolerância")
if (any(abs(cz$dif) > TOL_MUN)) {
  print(as.data.frame(cz |> filter(abs(dif) > TOL_MUN)))
  stop("âncora (B): município-ano com |tabelas - Anuário| > ", TOL_MUN, " mil")
}

# --- série -------------------------------------------------------------------
pe_tab <- tab |> filter(ano_pag %in% ANOS_TABELAS) |>
  transmute(ano = ano_pag, chave, nome, uf, valor, fonte = "tabelas_distribuicao")
pe_an <- an |> transmute(ano, chave, nome, uf, valor = valor * 1000, fonte = "anuario")
pe <- bind_rows(pe_tab, pe_an) |>
  mutate(id_municipio = codigo_ibge(chave, ponte))
if (any(is.na(pe$id_municipio) & pe$valor != 0)) {
  stop("PE com valor e sem código IBGE: ",
       paste(unique(pe$chave[is.na(pe$id_municipio) & pe$valor != 0]), collapse = ", "))
}
pe <- pe |> filter(!is.na(id_municipio)) |>
  group_by(ano, id_municipio, fonte) |>
  summarise(pe = sum(valor), grafias_anp = paste(unique(chave), collapse = "/"), .groups = "drop")
if (anyDuplicated(pe[c("ano", "id_municipio")])) stop("município-ano duplicado na PE")
if (any(pe$pe < 0)) {
  print(as.data.frame(pe |> filter(pe < 0)))
  stop("PE anual negativa: estorno maior que o recebido no ano; decidir antes de seguir")
}
dir.create("DADOS/serie_s3", recursive = TRUE, showWarnings = FALSE)
write.csv(pe, "DADOS/serie_s3/pe_municipio_ano.csv", row.names = FALSE)
cat(sprintf("PE: %d município-ano com registro (%d municípios distintos), %s\n",
            nrow(pe), n_distinct(pe$id_municipio),
            paste(sprintf("%d=%.0f mi", sort(unique(pe$ano)),
                          tapply(pe$pe, pe$ano, sum) / 1e6), collapse = " ")))
