# 12_saude_impostos_siops.R
# Despesa municipal em saúde (indicadores do SIOPS) nos 92 municípios do Rio de Janeiro, 2009-2018, atenção básica (SICONFI, subfunção 10.301), 2013-2018,
# e participação dos impostos próprios na receita dos municípios brasileiros (indicador 1.1 do SIOPS), 2006-2019. Alimenta as figuras do cap. 4.
# Fichas: FICHAS_EXTRACAO/siops.banco_saude.md e FICHAS_EXTRACAO/br_me_siconfi.municipio_despesas_funcao.md
#
# Âncora: despesa total em saúde do SIOPS contra a função Saúde do SICONFI/FINBRA (declaração separada, ao Tesouro), nos municípios presentes nas duas, ano a ano;
# para se, no estágio empenhado, a diferença mediana passar de TOL_MEDIANA ou a da soma passar de TOL_SOMA. O SIOPS reproduz o empenhado, e por isso a
# atenção básica é lida no mesmo estágio.
#
# Saídas: DADOS/objetos/siops_rj_municipio_ano.csv e DADOS/objetos/siops_impostos_municipio_ano.csv (fora do git);
#         R/dados/saidas/{siops_ancora,siops_perfil}.tsv e R/dados/ponte_regioes.tsv, com a região e a mesorregião do IBGE (versionados).
# Uso: Rscript R/dados/12_saude_impostos_siops.R   (da raiz; billing do BigQuery no ~/.Renviron)
suppressMessages({library(dplyr); library(tidyr)})
ANOS_RJ <- 2009:2018; ANOS_AB <- 2013:2018; ANOS_IMP <- 2006:2019; TOL_MEDIANA <- 0.05; TOL_SOMA <- 0.06
DIR_MUN <- Sys.getenv("DADOS_MUNICIPAIS", file.path(path.expand("~"), "dados_municipais"))
f_sav <- file.path(DIR_MUN, "SAUDE", "BANCO_SAUDE.sav"); f_cod <- file.path(DIR_MUN, "codigos.csv")
for (f in c(f_sav, f_cod)) if (!file.exists(f)) stop("fonte ausente: ", f)

cod <- utils::read.csv(f_cod, colClasses = "character")[c("id_municipio", "municipio", "sigla_uf", "regiao", "mesorregiao")]
stopifnot(nrow(cod) == 5570L, !anyDuplicated(cod$id_municipio))
s <- haven::zap_labels(haven::read_sav(f_sav)); s$id_municipio <- format(s$IBGE7, scientific = FALSE, trim = TRUE)
stopifnot(!anyDuplicated(s$id_municipio), all(s$id_municipio %in% cod$id_municipio))
longo <- function(prefixos, anos) {
  v <- unlist(lapply(prefixos, \(p) paste0(p, anos))); if (length(f <- setdiff(v, names(s)))) stop("colunas ausentes: ", paste(f, collapse = ", "))
  s[c("id_municipio", v)] |> pivot_longer(-id_municipio, names_to = c("var", "ano"), names_pattern = "^(.*?)(\\d{4})$") |> mutate(ano = as.integer(ano), value = as.numeric(value)) |>
    pivot_wider(names_from = var, values_from = value)
}
rj <- longo(c("DESP_TOTAL_SAUDE_", "DESP_RECU_SAUDE_", "PP_DES_PES_", "PP_TERC_SAUDE_", "PP_MEDI_SAUDE_", "PP_INVE_SAUDE_"), ANOS_RJ) |>
  rename(total = DESP_TOTAL_SAUDE_, propria = DESP_RECU_SAUDE_, pp_pessoal = PP_DES_PES_, pp_terceiros = PP_TERC_SAUDE_, pp_medicamentos = PP_MEDI_SAUDE_, pp_investimentos = PP_INVE_SAUDE_) |>
  inner_join(cod, by = "id_municipio", relationship = "many-to-one") |> filter(sigla_uf == "RJ") |>
  # soma das quatro rubricas acima de 100% é declaração incoerente: as parcelas do ano viram NA, o total fica
  mutate(mesorregiao = ifelse(mesorregiao == "Baixadas", "Baixadas Litorâneas", mesorregiao), soma_pp = rowSums(across(starts_with("pp_")), na.rm = TRUE), incoerente = soma_pp > 100.5,
         across(starts_with("pp_"), \(x) ifelse(incoerente, NA_real_, x)))
stopifnot(nrow(rj) == 92L * length(ANOS_RJ), !anyNA(rj$total), !anyNA(rj$propria), all(rj$total > 0), all(rj$propria > 0), n_distinct(rj$mesorregiao) == 6L)

consulta <- function(sql) { if (!nzchar(Sys.getenv("billing_project_id"))) stop("billing_project_id ausente (~/.Renviron)"); d <- basedosdados::read_sql(sql)
  for (v in names(d)) if (inherits(d[[v]], "integer64")) d[[v]] <- as.numeric(d[[v]]); d }
sic <- consulta(sprintf("SELECT ano, id_municipio, estagio, id_conta_bd, SUM(valor) AS valor, COUNT(*) AS n FROM `basedosdados.br_me_siconfi.municipio_despesas_funcao`
  WHERE sigla_uf = 'RJ' AND ano BETWEEN %d AND %d AND id_conta_bd IN ('3.10.000', '3.10.301') GROUP BY 1, 2, 3, 4", min(ANOS_RJ), max(ANOS_RJ))) |> mutate(ano = as.integer(ano))
stopifnot(all(sic$n == 1), all(sic$id_municipio %in% rj$id_municipio))
print(as.data.frame(count(sic, ano, estagio, id_conta_bd) |> pivot_wider(names_from = id_conta_bd, values_from = n)), row.names = FALSE)
# âncora: até 2012 o FINBRA traz um estágio só; de 2013 em diante compara-se com o liquidado e com o empenhado
anc <- sic |> filter(id_conta_bd == "3.10.000", !grepl("Restos", estagio)) |> inner_join(rj |> select(id_municipio, ano, total), by = c("id_municipio", "ano"), relationship = "many-to-one") |>
  group_by(ano, estagio) |> summarise(municipios = n(), siops_bi = sum(total) / 1e9, siconfi_bi = sum(valor) / 1e9, dif_soma = siops_bi / siconfi_bi - 1, dif_mediana = median(total / valor - 1), dentro_10pc = mean(abs(total / valor - 1) < .1), .groups = "drop")
print(as.data.frame(anc), row.names = FALSE, digits = 3)
ab <- sic |> filter(id_conta_bd == "3.10.301", estagio == "Despesas Empenhadas", ano %in% ANOS_AB) |> select(id_municipio, ano, atencao_basica = valor)
rj <- rj |> left_join(ab, by = c("id_municipio", "ano"), relationship = "one-to-one")

imp <- longo("PP_I_", ANOS_IMP) |> rename(pp_impostos = PP_I_) |> inner_join(cod, by = "id_municipio", relationship = "many-to-one") |>
  # zero é declaração em branco (nenhum município deixa de arrecadar ISS e IPTU por um ano inteiro): vira NA
  mutate(zero = pp_impostos %in% 0, pp_impostos = ifelse(zero, NA_real_, pp_impostos))
perfil <- bind_rows(imp |> group_by(ano) |> summarise(item = "impostos, Brasil", municipios = n(), ausentes = sum(is.na(pp_impostos) & !zero), zeros = sum(zero), media = mean(pp_impostos, na.rm = TRUE), maximo = max(pp_impostos, na.rm = TRUE)),
  rj |> group_by(ano) |> summarise(item = "saúde, RJ: total (R$ bi)", municipios = n(), ausentes = sum(is.na(total)), zeros = sum(incoerente), media = sum(total) / 1e9, maximo = max(total) / 1e9),
  rj |> filter(ano %in% ANOS_AB) |> group_by(ano) |> summarise(item = "atenção básica, RJ (R$ bi)", municipios = sum(!is.na(atencao_basica)), ausentes = sum(is.na(atencao_basica)), zeros = sum(atencao_basica %in% 0), media = sum(atencao_basica, na.rm = TRUE) / 1e9, maximo = max(atencao_basica, na.rm = TRUE) / 1e9))
print(as.data.frame(perfil), row.names = FALSE, digits = 3)
chave <- anc |> filter(ano <= 2012 | estagio == "Despesas Empenhadas"); stopifnot(setequal(chave$ano, ANOS_RJ), !anyDuplicated(chave$ano))
ruins <- chave |> filter(abs(dif_mediana) > TOL_MEDIANA | abs(dif_soma) > TOL_SOMA); if (nrow(ruins)) stop("âncora SIOPS x SICONFI fora da tolerância em ", paste(ruins$ano, collapse = ", "))
# de onde vem a diferença da soma: os cinco municípios de maior distância em cada ano
dif <- sic |> filter(id_conta_bd == "3.10.000", ano <= 2012 | estagio == "Despesas Empenhadas") |> inner_join(rj |> select(id_municipio, municipio, ano, total), by = c("id_municipio", "ano"), relationship = "many-to-one") |>
  mutate(dif_mi = (total - valor) / 1e6) |> group_by(ano) |> slice_max(abs(dif_mi), n = 3) |> ungroup() |> transmute(ano, municipio, siops_mi = total / 1e6, siconfi_mi = valor / 1e6, dif_mi)
print(as.data.frame(dif), row.names = FALSE, digits = 4)
utils::write.csv(rj |> select(-soma_pp), "DADOS/objetos/siops_rj_municipio_ano.csv", row.names = FALSE); utils::write.csv(imp, "DADOS/objetos/siops_impostos_municipio_ano.csv", row.names = FALSE)
utils::write.table(anc, "R/dados/saidas/siops_ancora.tsv", sep = "\t", row.names = FALSE, quote = FALSE); utils::write.table(perfil, "R/dados/saidas/siops_perfil.tsv", sep = "\t", row.names = FALSE, quote = FALSE)
utils::write.table(cod |> transmute(id_municipio, sigla_uf, regiao, mesorregiao = ifelse(sigla_uf == "RJ" & mesorregiao == "Baixadas", "Baixadas Litorâneas", mesorregiao)) |> arrange(id_municipio),
  "R/dados/ponte_regioes.tsv", sep = "\t", row.names = FALSE, quote = FALSE)
cat("ok\n")
