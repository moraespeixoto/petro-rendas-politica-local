# 08_populacao_censos.R
# Denominador do gasto per capita do cap. 4: população residente dos Censos de 2000,
# 2010 e 2022 (IBGE, SIDRA), interpolada geometricamente entre censos vizinhos.
# Ficha: FICHAS_EXTRACAO/ibge_sidra.populacao_censos.md
#
#   2004-2009: P2000 * (P2010/P2000)^((t-2000)/10)
#   2010-2022: P2010 * (P2022/P2010)^((t-2010)/12)
#   sem Censo 2000 (instalado entre 2001 e 2010): 2004-2009 extrapolados para trás com
#   a taxa 2010-2022, marcados pop_extrapolada = TRUE.
# Os censos têm referência em 1º de agosto; o ano t é lido como o ponto de agosto de t.
#
# Âncora: a soma dos municípios reproduz o total do Brasil (nível N1) da mesma tabela,
# com tolerância zero, e a contagem de municípios com valor é a da ficha.
#
# Saídas: DADOS/ibge/populacao_censos_municipio_ano.csv (fora do git);
#         R/dados/saidas/populacao_censos_perfil.tsv (versionado).
# Uso: Rscript R/dados/08_populacao_censos.R   (da raiz do repositório)

suppressMessages(library(dplyr))

dir_bruto <- file.path("DADOS", "ibge")
dir.create(dir_bruto, recursive = TRUE, showWarnings = FALSE)

baixa <- function(nome, url) {
  f <- file.path(dir_bruto, paste0(nome, ".json"))
  if (!file.exists(f) || file.size(f) == 0) {
    tmp <- paste0(f, ".parcial")
    st <- system2("curl", c("-sfL", "-o", shQuote(tmp), shQuote(url)))
    if (st != 0) stop("download falhou: ", url)
    file.rename(tmp, f)
  }
  d <- jsonlite::fromJSON(f)
  stopifnot(is.data.frame(d), nrow(d) > 1)
  d <- d[-1, , drop = FALSE]                       # a primeira linha é o cabeçalho
  stopifnot(all(d$D2C == "93"))
  d
}

api <- "https://apisidra.ibge.gov.br/values/t/"
m0010 <- baixa("t202_n6", paste0(api, "202/n6/all/v/93/p/2000,2010/c2/0/c1/0"))
b0010 <- baixa("t202_n1", paste0(api, "202/n1/all/v/93/p/2000,2010/c2/0/c1/0"))
m22   <- baixa("t4709_n6", paste0(api, "4709/n6/all/v/93/p/2022"))
b22   <- baixa("t4709_n1", paste0(api, "4709/n1/all/v/93/p/2022"))
stopifnot(all(m0010$D4C == "0"), all(m0010$D5C == "0"))

# "-" (município inexistente no censo) vira NA, nunca zero
num <- function(v) suppressWarnings(ifelse(grepl("^[0-9]+$", v), as.numeric(v), NA_real_))

censos <- bind_rows(
  tibble(id_municipio = m0010$D1C, ano = as.integer(m0010$D3C), pop = num(m0010$V)),
  tibble(id_municipio = m22$D1C,   ano = as.integer(m22$D3C),   pop = num(m22$V)))
stopifnot(!anyDuplicated(censos[c("id_municipio", "ano")]),
          all(nchar(censos$id_municipio) == 7))

# ---- Âncora -------------------------------------------------------------
brasil <- bind_rows(
  tibble(ano = as.integer(b0010$D3C), total = num(b0010$V)),
  tibble(ano = as.integer(b22$D3C),   total = num(b22$V)))
perfil <- censos |>
  group_by(ano) |>
  summarise(municipios_com_valor = sum(!is.na(pop)),
            municipios_sem_valor = sum(is.na(pop)),
            soma_municipios = sum(pop, na.rm = TRUE), .groups = "drop") |>
  left_join(brasil, by = "ano") |>
  rename(total_brasil_n1 = total)
esperado_n <- c(`2000` = 5507L, `2010` = 5565L, `2022` = 5570L)
if (any(perfil$soma_municipios != perfil$total_brasil_n1))
  stop("âncora: soma dos municípios difere do total do Brasil\n",
       paste(capture.output(print(perfil)), collapse = "\n"))
if (any(perfil$municipios_com_valor != esperado_n[as.character(perfil$ano)]))
  stop("âncora: contagem de municípios com valor difere da ficha\n",
       paste(capture.output(print(perfil)), collapse = "\n"))
write.table(perfil, "R/dados/saidas/populacao_censos_perfil.tsv", sep = "\t",
            row.names = FALSE, quote = FALSE)

# ---- Interpolação --------------------------------------------------------
largo <- tidyr::pivot_wider(censos, names_from = ano, values_from = pop,
                            names_prefix = "p")
anos <- 2004:2022
pop <- tidyr::expand_grid(largo, ano = anos) |>
  mutate(
    r_0010 = (p2010 / p2000)^(1 / 10),
    r_1022 = (p2022 / p2010)^(1 / 12),
    pop_extrapolada = ano < 2010 & is.na(p2000) & !is.na(p2010),
    pop_censo = case_when(
      ano >= 2010              ~ p2010 * r_1022^(ano - 2010),
      !is.na(p2000)            ~ p2000 * r_0010^(ano - 2000),
      TRUE                     ~ p2010 * r_1022^(ano - 2010))) |>
  select(id_municipio, ano, pop_censo, pop_extrapolada)

# trava: nos anos de censo, a série reproduz o censo
chk <- pop |> inner_join(censos, by = c("id_municipio", "ano")) |>
  filter(!is.na(pop))
# os cinco municípios instalados em 2013 não têm Censo 2010 e ficam sem série (NA)
sem_serie <- unique(chk$id_municipio[is.na(chk$pop_censo)])
stopifnot(nrow(chk) > 0, length(sem_serie) == 5L,
          max(abs(chk$pop_censo - chk$pop), na.rm = TRUE) < 1e-6)

write.csv(pop, file.path(dir_bruto, "populacao_censos_municipio_ano.csv"), row.names = FALSE)
cat(sprintf("População dos censos: %d municípios, %d-%d; âncora N1 conferida (%s)\n",
            n_distinct(pop$id_municipio), min(anos), max(anos),
            paste(perfil$ano, collapse = ", ")))
cat(sprintf("  extrapolados para trás (sem Censo 2000): %d municípios\n",
            n_distinct(pop$id_municipio[pop$pop_extrapolada])))
