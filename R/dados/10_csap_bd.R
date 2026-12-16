# 10_csap_bd.R
# Internações (SIH) e óbitos (SIM) por Condições Sensíveis à Atenção Primária,
# por município de residência e ano, 2009-2020, da Base dos Dados.
# Ficha: FICHAS_EXTRACAO/br_ms_sih_sim.csap.md
#
# Âncora: total nacional de CSAP, ano a ano em 2012-2020, contra a série montada
# dos arquivos brutos do FTP do DATASUS (RDS emprestados, caminho independente);
# para se divergir mais de 2%.
#
# Saídas: DADOS/objetos/csap_municipio_ano.csv (fora do git);
#         R/dados/saidas/csap_ancora.tsv (versionado).
# Uso: Rscript R/dados/10_csap_bd.R   (da raiz; billing do BigQuery no ~/.Renviron)

suppressMessages({library(dplyr)})

ANOS <- 2009:2020
TOL_ANCORA <- 0.02
TETO_BYTES <- 40e9

# Lista Brasileira de ICSAP (Portaria SAS/MS 221/2008), prefixos CID-10, copiada
# de ideologia_hesitacao_vacinal/SCRIPTS/databases/sih_hosp_csap.R
CSAP <- c("A0","A170","A18","A19","A150","A151","A152","A153","A160","A161",
"A162","A154","A155","A156","A157","A158","A159","A163","A164","A165","A166",
"A167","A168","A169","A171","A172","A173","A174","A175","A176","A177","A178",
"A179","A36","A37","A33","A34","A35","A46","A50","A51","A52","A53","A95","B26",
"B06","B05","B16","B50","B51","B52","B53","B54","B77","D50","E10","E11","E12",
"E13","E14","E40","E41","E42","E43","E44","E45","E46","E5","E60","E61","E62",
"E63","E64","E86","G000","G40","G41","G45","G46","H66","I00","I01","I02","I10",
"I11","I20","I50","I63","I64","I65","I66","I67","I69","J00","J01","J02","J03",
"J06","J13","J14","J153","J154","J158","J159","J181","J20","J21","J31","J40",
"J41","J42","J43","J44","J45","J46","J47","J81","K25","K26","K27","K28","K920",
"K921","K922","L01","L02","L03","L04","L08","N10","N11","N12","N30","N34",
"N390","N70","N71","N72","N73","N75","N76","O23","P350")
stopifnot(length(CSAP) == 143L, !anyDuplicated(CSAP))
re <- paste0("^(", paste(CSAP, collapse = "|"), ")")

consulta <- function(sql) {
  proj <- Sys.getenv("billing_project_id")
  if (!nzchar(proj)) stop("billing_project_id ausente do ambiente (~/.Renviron)")
  d <- basedosdados::read_sql(sql)
  for (v in names(d)) if (inherits(d[[v]], "integer64")) d[[v]] <- as.numeric(d[[v]])
  d
}

ponte <- utils::read.delim("R/dados/ponte_municipios.tsv", colClasses = "character")
stopifnot(nrow(ponte) == 5570L, !anyDuplicated(ponte$id_municipio))
ponte$id6 <- substr(ponte$id_municipio, 1, 6)
stopifnot(!anyDuplicated(ponte$id6))

sih <- consulta(sprintf("SELECT ano, id_municipio_paciente AS id6, COUNT(*) AS n_hosp,
  COUNTIF(REGEXP_CONTAINS(COALESCE(cid_principal_subcategoria, cid_principal_categoria), r'%s')) AS n_hosp_csap
FROM `basedosdados.br_ms_sih.aihs_reduzidas` WHERE ano BETWEEN %d AND %d GROUP BY 1, 2",
  re, min(ANOS), max(ANOS)))
sim <- consulta(sprintf("SELECT ano, id_municipio, SUM(numero_obitos) AS n_obitos,
  SUM(IF(REGEXP_CONTAINS(causa_basica, r'%s'), numero_obitos, 0)) AS n_obitos_csap
FROM `basedosdados.br_ms_sim.municipio_causa`
WHERE ano BETWEEN %d AND %d AND id_municipio IS NOT NULL GROUP BY 1, 2",
  re, min(ANOS), max(ANOS)))

sih <- sih |> mutate(ano = as.integer(ano)) |> filter(id6 %in% ponte$id6) |>
  left_join(ponte[c("id6", "id_municipio")], by = "id6", relationship = "many-to-one")
sim <- sim |> mutate(ano = as.integer(ano)) |> filter(id_municipio %in% ponte$id_municipio)
stopifnot(!anyDuplicated(sih[c("ano", "id_municipio")]),
          !anyDuplicated(sim[c("ano", "id_municipio")]),
          setequal(unique(sih$ano), ANOS), setequal(unique(sim$ano), ANOS))

grade <- expand.grid(id_municipio = ponte$id_municipio, ano = ANOS, stringsAsFactors = FALSE)
csap <- grade |>
  left_join(sih |> select(-id6), by = c("id_municipio", "ano")) |>
  left_join(sim, by = c("id_municipio", "ano")) |>
  # município-ano sem nenhuma AIH ou óbito na fonte é zero de fato (a fonte é o universo)
  mutate(across(c(n_hosp, n_hosp_csap, n_obitos, n_obitos_csap), \(x) coalesce(x, 0))) |>
  arrange(id_municipio, ano)

# âncora: série dos arquivos brutos do FTP (2012-2020)
ftp_h <- readRDS("DADOS/DADOS/processed/sih_hosp_csap_municipio_ano.RDS")
ftp_m <- readRDS("DADOS/DADOS/processed/sim_mortalidade_csap_municipio_ano.RDS")
anc <- csap |> filter(ano >= 2012) |> group_by(ano) |>
  summarise(hosp_csap_bd = sum(n_hosp_csap), obitos_csap_bd = sum(n_obitos_csap)) |>
  left_join(ftp_h |> group_by(ano) |> summarise(hosp_csap_ftp = sum(n_hosp_csap, na.rm = TRUE)), by = "ano") |>
  left_join(ftp_m |> group_by(ano) |> summarise(obitos_csap_ftp = sum(n_obitos_csap, na.rm = TRUE)), by = "ano") |>
  mutate(dif_hosp = hosp_csap_bd / hosp_csap_ftp - 1, dif_obitos = obitos_csap_bd / obitos_csap_ftp - 1)
dir.create("R/dados/saidas", showWarnings = FALSE)
write.table(anc, "R/dados/saidas/csap_ancora.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
print(anc)
if (any(abs(c(anc$dif_hosp, anc$dif_obitos)) > TOL_ANCORA))
  stop("âncora: CSAP da Base dos Dados difere mais de 2% da série do FTP do DATASUS")

dir.create("DADOS/objetos", showWarnings = FALSE)
utils::write.csv(csap, "DADOS/objetos/csap_municipio_ano.csv", row.names = FALSE)
cat("CSAP:", n_distinct(csap$id_municipio), "municípios,", min(csap$ano), "-", max(csap$ano), "\n")
