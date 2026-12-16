# 05_serie_s3.R
# Junta numerador (royalties + PE, ANP) e denominador (receita líquida, SICONFI)
# por id_municipio e ano, 2005-2020, e compara com o banco_relatorio antigo.
# Entradas (DADOS/serie_s3/, fora do git): royalties_municipio_ano.csv,
#   pe_municipio_ano.csv, receita_municipio_ano.csv; ponte em R/dados/ponte_municipios.tsv.
# Saídas: DADOS/serie_s3/serie_s3.csv (fora do git);
#   R/dados/saidas/serie_s3_resumo.tsv e serie_s3_vs_banco_relatorio.tsv (agregados).
# Regras: município sem receita no SICONFI fica com dependência NA, nunca zero;
#   royalties e PE ausentes são zero só porque a ANP publica zero explícito
#   (royalties) ou lista todos os beneficiários de PE.
# Uso: Rscript R/dados/05_serie_s3.R   (da raiz)

suppressMessages(library(dplyr))
ANOS <- 2005:2020
ler <- function(f) read.csv(file.path("DADOS/serie_s3", f), colClasses = c(id_municipio = "character"))

ponte <- read.delim("R/dados/ponte_municipios.tsv", colClasses = "character")
stopifnot(nrow(ponte) == 5570, !anyDuplicated(ponte$id_municipio))
roy <- ler("royalties_municipio_ano.csv")
pe  <- ler("pe_municipio_ano.csv")
rec <- ler("receita_municipio_ano.csv")
for (x in list(roy, pe, rec)) {
  if (anyDuplicated(x[c("ano", "id_municipio")])) stop("município-ano duplicado numa entrada")
  if (!all(x$id_municipio %in% ponte$id_municipio)) stop("código fora do ponte numa entrada")
}
if (!setequal(unique(roy$ano), ANOS)) stop("royalties não cobrem 2005-2020")

base <- tidyr::expand_grid(id_municipio = ponte$id_municipio, ano = ANOS)
s <- base |>
  left_join(roy |> select(ano, id_municipio, royalties), by = c("ano", "id_municipio"), relationship = "one-to-one") |>
  left_join(pe |> select(ano, id_municipio, pe, fonte_pe = fonte), by = c("ano", "id_municipio"), relationship = "one-to-one") |>
  left_join(rec, by = c("ano", "id_municipio"), relationship = "one-to-one") |>
  mutate(royalties_ausente_anp = is.na(royalties),
         royalties = coalesce(royalties, 0), pe = coalesce(pe, 0),
         rendas_petroleo = royalties + pe,
         receita_ausente = is.na(receita_orc_liq),
         dependencia = ifelse(receita_ausente, NA_real_, 100 * rendas_petroleo / receita_orc_liq),
         dependencia_corrente = ifelse(is.na(receita_corr_liq), NA_real_, 100 * rendas_petroleo / receita_corr_liq))
stopifnot(nrow(s) == 5570 * length(ANOS))

# Municípios que recebem renda e ficam sem denominador: listar, não esconder.
sem_den <- s |> filter(rendas_petroleo > 0, receita_ausente)
cat(sprintf("município-ano com renda de petróleo e sem receita no SICONFI: %d (R$ %.1f mi)\n",
            nrow(sem_den), sum(sem_den$rendas_petroleo) / 1e6))
if (any(s$dependencia > 100, na.rm = TRUE)) {
  print(as.data.frame(s |> filter(dependencia > 100) |> select(ano, id_municipio, rendas_petroleo, receita_orc_liq)))
  stop("dependência acima de 100%: renda de petróleo maior que a receita líquida")
}
write.csv(s, "DADOS/serie_s3/serie_s3.csv", row.names = FALSE)

resumo <- s |> group_by(ano) |> summarise(
  royalties_bi = sum(royalties) / 1e9, pe_bi = sum(pe) / 1e9,
  receita_bi = sum(receita_orc_liq, na.rm = TRUE) / 1e9,
  recebedores = sum(rendas_petroleo > 0), sem_receita = sum(receita_ausente),
  recebedores_sem_receita = sum(rendas_petroleo > 0 & receita_ausente),
  dep_acima_10 = sum(dependencia >= 10, na.rm = TRUE), dep_acima_20 = sum(dependencia >= 20, na.rm = TRUE))
write.table(resumo, "R/dados/saidas/serie_s3_resumo.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
print(as.data.frame(resumo), digits = 4)

# --- comparação com o banco_relatorio (diagnóstico, sem trava) ---------------
e <- new.env(); load("DADOS/banco_relatorio.Rda", envir = e)
b <- e$banco_relatorio |> ungroup() |> transmute(id_municipio = as.character(id_municipio), ano = as.integer(ano),
       roy_antigo = valor_receitas_royalties, rec_antiga = valor_receitas_orcamentarias) |> filter(ano %in% ANOS)
if (anyDuplicated(b[c("ano", "id_municipio")])) cat("AVISO: banco_relatorio tem município-ano duplicado\n")
cmp <- s |> left_join(b, by = c("ano", "id_municipio"), relationship = "one-to-one")
vs <- cmp |> group_by(ano) |> summarise(
  renda_nova_bi = sum(rendas_petroleo) / 1e9, roy_antigo_bi = sum(roy_antigo, na.rm = TRUE) / 1e9,
  rec_nova_bi = sum(receita_orc_liq, na.rm = TRUE) / 1e9, rec_antiga_bi = sum(rec_antiga, na.rm = TRUE) / 1e9,
  recebedores_novo = sum(rendas_petroleo > 0), recebedores_antigo = sum(roy_antigo > 0, na.rm = TRUE),
  antigo_recebe_nova_zero = sum(roy_antigo > 0 & rendas_petroleo == 0, na.rm = TRUE),
  nova_recebe_antigo_na_ou_zero = sum(rendas_petroleo > 0 & (is.na(roy_antigo) | roy_antigo == 0)),
  rec_antiga_na = sum(is.na(rec_antiga)))
write.table(vs, "R/dados/saidas/serie_s3_vs_banco_relatorio.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
print(as.data.frame(vs), digits = 4)
