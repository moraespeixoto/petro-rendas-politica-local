# 04_receita_siconfi.R
# Denominador da série S3: receita orçamentária líquida de deduções, exceto
# intraorçamentárias, por município e ano (2005-2020), e a variante com
# receitas correntes.
# Ficha: FICHAS_EXTRACAO/br_me_siconfi.municipio_receitas_orcamentarias.md
#
#   receita_orc_liq  = correntes + capital - deduções (de correntes e de capital)
#   receita_corr_liq = correntes - deduções de correntes
# A conta "Receitas Orçamentárias" da Base dos Dados não serve de total: inclui as
# receitas intraorçamentárias até 2018 e as exclui de 2019 em diante (medido no
# perfil e na DCA). Correntes + capital é a mesma coisa em todos os anos.
#   até 2012 (FINBRA): estagio == ""; correntes vem bruta e a dedução vem na conta
#                      "Deduções da Receita Corrente".
#   2013+ (SICONFI): estágio bruto ("Receitas Realizadas"/"Receitas Brutas
#                    Realizadas") menos a soma, em valor absoluto, dos estágios de dedução.
#
# Âncora: DCA Anexo I-C da API do SICONFI (Tesouro), RO1 + RO2 (correntes +
# capital) e suas deduções, para uma amostra fixa de municípios em 2014, 2016 e
# 2019; para se divergir mais de R$ 1.
#
# Saídas: DADOS/serie_s3/receita_municipio_ano.csv (fora do git),
#         R/dados/saidas/siconfi_perfil.tsv e siconfi_ancora.tsv (versionados).
# Uso: Rscript R/dados/04_receita_siconfi.R   (da raiz; billing do BigQuery no ~/.Renviron)

suppressMessages({library(dplyr); library(bit64)})

TABELA <- "basedosdados.br_me_siconfi.municipio_receitas_orcamentarias"
ANOS <- 2005:2020
CONTAS <- c("Receitas Correntes", "Receitas de Capital", "Deduções da Receita Corrente",
            "Receitas Orçamentárias")   # a última só para medir as intraorçamentárias
TETO_BYTES <- 2e9
ANOS_ANCORA <- c(2014L, 2016L, 2019L)   # a API não tem DCA de 2013
TOL_ANCORA <- 1   # R$

consulta <- function(sql) {
  proj <- Sys.getenv("billing_project_id")
  if (!nzchar(proj)) stop("billing_project_id ausente do ambiente (~/.Renviron)")
  b <- as.numeric(bigrquery::bq_perform_query_dry_run(sql, billing = proj))
  if (b > TETO_BYTES) stop("consulta estimada em ", b, " bytes, acima do teto")
  d <- basedosdados::read_sql(sql)
  for (v in names(d)) if (inherits(d[[v]], "integer64")) d[[v]] <- as.numeric(d[[v]])
  d
}

sql <- sprintf("SELECT ano, id_municipio, estagio, conta_bd, COUNT(*) AS n, SUM(valor) AS v
FROM `%s` WHERE ano BETWEEN %d AND %d AND conta_bd IN ('%s')
GROUP BY 1, 2, 3, 4", TABELA, min(ANOS), max(ANOS), paste(CONTAS, collapse = "','"))
d <- consulta(sql) |> mutate(ano = as.integer(ano))
stopifnot(all(d$ano %in% ANOS), !anyNA(d$id_municipio))

CONTA_CURTA <- c("Receitas Correntes" = "corr", "Receitas de Capital" = "cap",
                 "Receitas Orçamentárias" = "orc", "Deduções da Receita Corrente" = "corr")
d <- d |> mutate(
  conta = unname(CONTA_CURTA[conta_bd]),
  estado = case_when(
    ano <= 2012 & estagio == "" & conta_bd == "Deduções da Receita Corrente" ~ "ded",
    ano <= 2012 & estagio == "" ~ "bruta",
    ano >= 2013 & conta_bd == "Deduções da Receita Corrente" ~ "ignorar",  # não existe no SICONFI
    ano >= 2013 & estagio %in% c("Receitas Realizadas", "Receitas Brutas Realizadas") ~ "bruta",
    ano >= 2013 & grepl("^(Outras )?Dedu", estagio) ~ "ded",
    TRUE ~ NA_character_))
if (anyNA(d$estado)) stop("estágio não previsto na ficha: ",
                          paste(unique(paste(d$ano[is.na(d$estado)], d$estagio[is.na(d$estado)])), collapse = "; "))
d <- d |> filter(estado != "ignorar")

# perfil (versionado)
dir.create("R/dados/saidas", showWarnings = FALSE)
perfil <- d |> group_by(ano, estagio = ifelse(estagio == "", "(FINBRA)", estagio), conta_bd) |>
  summarise(municipios = n_distinct(id_municipio), linhas_max_por_municipio = max(n),
            negativos = sum(v < 0, na.rm = TRUE), soma_bi = round(sum(v, na.rm = TRUE) / 1e9, 3),
            .groups = "drop")
write.table(perfil, "R/dados/saidas/siconfi_perfil.tsv", sep = "\t", quote = FALSE, row.names = FALSE)

w <- d |> group_by(ano, id_municipio, k = paste(conta, estado, sep = "_")) |>
  summarise(v = if (grepl("_ded$", k[1])) sum(abs(v)) else sum(v), .groups = "drop") |>
  tidyr::pivot_wider(names_from = k, values_from = v)
for (v in c("corr_bruta", "cap_bruta", "orc_bruta", "corr_ded", "cap_ded", "orc_ded")) {
  if (!v %in% names(w)) w[[v]] <- NA_real_
}
w <- w |> mutate(
  deducao_ausente = is.na(corr_ded),
  capital_ausente = is.na(cap_bruta),
  receita_corr_liq = corr_bruta - coalesce(corr_ded, 0),
  receita_orc_liq = receita_corr_liq + coalesce(cap_bruta, 0) - coalesce(cap_ded, 0),
  receita_bruta = corr_bruta + coalesce(cap_bruta, 0),
  deducoes = coalesce(corr_ded, 0) + coalesce(cap_ded, 0),
  # intraorçamentárias implícitas na conta "Receitas Orçamentárias" da Base dos Dados
  intra_implicita = ifelse(ano <= 2012, orc_bruta - (receita_orc_liq),
                           orc_bruta - receita_bruta))
# Receita líquida <= 0 é declaração inválida (dedução igual ou maior que a
# receita bruta, ou FINBRA com zero): vira NA, nunca zero, com marca própria.
w <- w |> mutate(declaracao_invalida = !is.na(receita_orc_liq) & receita_orc_liq <= 0,
                 receita_orc_liq = ifelse(declaracao_invalida, NA_real_, receita_orc_liq),
                 receita_corr_liq = ifelse(declaracao_invalida | receita_corr_liq <= 0, NA_real_, receita_corr_liq))
# Valor implausível: receita líquida menor que 1/10 ou maior que 10 vezes a mediana
# dos anos vizinhos do próprio município (t-2..t+2, sem t; pelo menos 2 vizinhos).
# A mediana dos vizinhos é robusta a um pico isolado, que de outro modo faria os
# anos ao lado parecerem baixos. Casos típicos: R$ 1,00 ou R$ 68 mil num município
# de R$ 70 mi (declaração truncada) e R$ 1,4 bi num de R$ 14 mi (unidade trocada).
LIM_IMPLAUSIVEL <- 10
viz_med <- function(ano, v) vapply(seq_along(v), function(i) {
  j <- which(abs(ano - ano[i]) %in% 1:2 & !is.na(v))
  if (length(j) < 2) NA_real_ else median(v[j])
}, numeric(1))
w <- w |> arrange(id_municipio, ano) |> group_by(id_municipio) |>
  mutate(viz = viz_med(ano, receita_orc_liq)) |> ungroup() |>
  mutate(receita_implausivel = !is.na(viz) & !is.na(receita_orc_liq) &
           (receita_orc_liq < viz / LIM_IMPLAUSIVEL | receita_orc_liq > viz * LIM_IMPLAUSIVEL),
         declaracao_invalida = declaracao_invalida | receita_implausivel,
         receita_orc_liq = ifelse(receita_implausivel, NA_real_, receita_orc_liq),
         receita_corr_liq = ifelse(receita_implausivel, NA_real_, receita_corr_liq)) |>
  select(-viz)
cat(sprintf("receitas implausíveis (fora de 1/%d a %d vezes a mediana dos vizinhos): %d município-ano\n",
            LIM_IMPLAUSIVEL, LIM_IMPLAUSIVEL, sum(w$receita_implausivel)))
n_inv <- sum(w$declaracao_invalida)
cat(sprintf("declarações inválidas (receita líquida <= 0): %d município-ano; sem receita corrente: %d\n",
            n_inv, sum(is.na(w$corr_bruta))))
if (n_inv > 0.01 * nrow(w)) stop("declarações inválidas acima de 1%")
intra <- w |> group_by(ano) |> summarise(intra_bi = sum(intra_implicita, na.rm = TRUE) / 1e9,
                                         sem_deducao = sum(deducao_ausente), sem_capital = sum(capital_ausente))
print(as.data.frame(intra), digits = 4)

rec <- w |> transmute(ano, id_municipio, receita_orc_liq, receita_corr_liq, receita_bruta, deducoes,
                      deducao_ausente, capital_ausente, declaracao_invalida, receita_implausivel,
                      fonte = ifelse(ano <= 2012, "FINBRA", "SICONFI"))
if (anyDuplicated(rec[c("ano", "id_municipio")])) stop("município-ano duplicado")

# --- âncora: DCA Anexo I-C, API do SICONFI -----------------------------------
pe <- read.csv("DADOS/serie_s3/pe_municipio_ano.csv", colClasses = c(id_municipio = "character"))
maiores <- pe |> group_by(id_municipio) |> summarise(t = sum(pe)) |> arrange(desc(t)) |>
  slice_head(n = 5) |> pull(id_municipio)
set.seed(20261213)
sorteio <- sample(sort(unique(rec$id_municipio[rec$ano == 2016])), 5)
amostra <- c(maiores, sorteio)
dir.create("DADOS/siconfi_api", recursive = TRUE, showWarnings = FALSE)
anc <- list()
for (m in amostra) for (a in ANOS_ANCORA) {
  f <- sprintf("DADOS/siconfi_api/dca_I-C_%s_%d.json", m, a)
  if (!file.exists(f) || file.size(f) < 100) {
    u <- sprintf("https://apidatalake.tesouro.gov.br/ords/siconfi/tt/dca?an_exercicio=%d&id_ente=%s&no_anexo=DCA-Anexo%%20I-C", a, m)
    st <- system2("curl", c("-sf", "--retry", "3", "-o", shQuote(f), shQuote(u)))
    if (st != 0) stop("API do SICONFI falhou: ", u)
    Sys.sleep(1)
  }
  it <- jsonlite::fromJSON(f)$items
  if (!length(it) || !nrow(it)) { anc[[length(anc) + 1]] <- data.frame(id_municipio = m, ano = a, api_disponivel = FALSE); next }
  # RO1 (correntes) + RO2 (capital), códigos de nível 1 nos dois leiautes da DCA
  t <- it[grepl("^RO[12]\\.0\\.0\\.0\\.00\\.0(0\\.00|\\.0)$", it$cod_conta), c("coluna", "valor")]
  bru <- sum(t$valor[t$coluna %in% c("Receitas Brutas Realizadas", "Receitas Realizadas")])
  ded <- sum(abs(t$valor[grepl("^(Outras )?Dedu", t$coluna)]))
  bd <- w |> filter(id_municipio == m, ano == a) |> mutate(bruta = receita_bruta, deducao = deducoes)
  anc[[length(anc) + 1]] <- data.frame(id_municipio = m, ano = a, api_disponivel = TRUE,
                                       api_bruta = bru, bd_bruta = sum(bd$bruta),
                                       api_deducao = ded, bd_deducao = sum(bd$deducao))
}
anc <- bind_rows(anc) |> mutate(dif_bruta = bd_bruta - api_bruta, dif_deducao = bd_deducao - api_deducao)
write.table(anc, "R/dados/saidas/siconfi_ancora.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
ok <- anc |> filter(api_disponivel)
if (nrow(ok) < 0.8 * nrow(anc)) stop("âncora: API respondeu para só ", nrow(ok), " de ", nrow(anc), " pares")
if (any(abs(ok$dif_bruta) > TOL_ANCORA | abs(ok$dif_deducao) > TOL_ANCORA)) {
  print(as.data.frame(ok |> filter(abs(dif_bruta) > TOL_ANCORA | abs(dif_deducao) > TOL_ANCORA)))
  stop("âncora: Base dos Dados diverge da DCA do SICONFI")
}

dir.create("DADOS/serie_s3", recursive = TRUE, showWarnings = FALSE)
write.csv(rec, "DADOS/serie_s3/receita_municipio_ano.csv", row.names = FALSE)
cat(sprintf("receita: %d município-ano; âncora DCA: %d pares conferidos (de %d)\n",
            nrow(rec), nrow(ok), nrow(anc)))
print(as.data.frame(rec |> group_by(ano) |> summarise(municipios = n(),
      orc_liq_bi = sum(receita_orc_liq, na.rm = TRUE) / 1e9, sem_deducao = sum(deducao_ausente, na.rm = TRUE))))
