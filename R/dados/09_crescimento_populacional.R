# 09_crescimento_populacional.R
# Crescimento populacional dos municípios petrodependentes (cap. 4): os municípios de
# dose alta crescem mais do que o estado, a microrregião, os vizinhos e o resto do
# litoral? Desde quando? E o crescimento acompanha as petro-rendas?
#
# Fichas: FICHAS_EXTRACAO/ibge_sidra.populacao_censos.md (Censos 1991-2022);
#         FICHAS_EXTRACAO/tse.comparecimento_municipio.md (eleitorado 2004-2024).
#
# Unidade: área mínima comparável 1991-2010 (AMC; IPEA/geobr, Ehrl 2017), porque os
# municípios instalados entre 1992 e 2001 saíram de outros (Carapebus de Macaé, Rio das
# Ostras de Casimiro de Abreu, Búzios de Cabo Frio, São Francisco de Itabapoana de São
# João da Barra). A dose da AMC é a dependência agregada da AMC em 2009-2013, calculada
# pelas funções de R/00_tratamento.R sobre a série S3 somada por AMC.
#
# Saídas (fora do git, em DADOS/objetos/):
#   crescimento_amc.csv       uma linha por AMC: populações, taxas, referências, dose
#   eleitorado_municipio.csv  aptos por município e ano (2004-2024)
# Perfil versionado: R/dados/saidas/eleitorado_perfil.tsv
#
# Insumos locais fora do repositório (variáveis de ambiente, com o padrão desta máquina):
#   AMC_PONTE  de-para município -> AMC (rds auditado em classe_media)
#   AMC_GPKG   malha das AMC (gpkg do IPEA)
#   TSE_COMPARECIMENTO  comparecimento por município (repositório canônico do TSE)
#   CODIGOS_MUNICIPIOS  arquivo-ponte de códigos
# Uso: Rscript R/dados/09_crescimento_populacional.R   (da raiz do repositório)

suppressMessages({library(dplyr); library(sf)})
sf_use_s2(FALSE)
source(file.path("R", "00_tratamento.R"))

ambiente <- function(var, padrao) {
  v <- Sys.getenv(var, padrao)
  if (!file.exists(v)) stop("insumo ausente (", var, "): ", v)
  v
}
f_ponte  <- ambiente("AMC_PONTE", "~/classe_media/data/processed/amc_1991_2010.rds")
f_gpkg   <- ambiente("AMC_GPKG", "~/classe_media/data/raw/ipea_amc/20261129_155318/AMC_1991_2010.gpkg")
f_tse    <- ambiente("TSE_COMPARECIMENTO", "~/novissimos_dados_tse/bancos/detalhe_munzona/comparecimento_municipio_1998_2026.rds")
f_cod    <- ambiente("CODIGOS_MUNICIPIOS", "~/dados_municipais/codigos.csv")
dir_obj  <- file.path("DADOS", "objetos"); dir.create(dir_obj, showWarnings = FALSE, recursive = TRUE)
dir_ibge <- file.path("DADOS", "ibge")

# ---- Censos 1991-2022 ---------------------------------------------------------
baixa <- function(nome, url) {
  f <- file.path(dir_ibge, paste0(nome, ".json"))
  if (!file.exists(f) || file.size(f) == 0) {
    tmp <- paste0(f, ".parcial")
    if (system2("curl", c("-sfL", "-o", shQuote(tmp), shQuote(url))) != 0) stop("download falhou: ", url)
    file.rename(tmp, f)
  }
  d <- jsonlite::fromJSON(f)[-1, , drop = FALSE]
  stopifnot(nrow(d) > 0, all(d$D2C == "93"))
  d
}
api <- "https://apisidra.ibge.gov.br/values/t/"
m91 <- baixa("t202_1991_n6", paste0(api, "202/n6/all/v/93/p/1991/c2/0/c1/0"))
b91 <- baixa("t202_1991_n1", paste0(api, "202/n1/all/v/93/p/1991/c2/0/c1/0"))
num <- function(v) suppressWarnings(ifelse(grepl("^[0-9]+$", v), as.numeric(v), NA_real_))
le <- function(d) tibble(id_municipio = d$D1C, ano = as.integer(d$D3C), pop = num(d$V))
censos <- bind_rows(le(m91),
                    le(jsonlite::fromJSON(file.path(dir_ibge, "t202_n6.json"))[-1, ]),
                    le(jsonlite::fromJSON(file.path(dir_ibge, "t4709_n6.json"))[-1, ]))
stopifnot(!anyDuplicated(censos[c("id_municipio", "ano")]))
# âncora 1991 (as de 2000-2022 estão em 08_populacao_censos.R)
if (sum(!is.na(censos$pop[censos$ano == 1991])) != 4491L ||
    sum(censos$pop[censos$ano == 1991], na.rm = TRUE) != num(b91$V))
  stop("âncora 1991: contagem ou soma dos municípios difere do total do Brasil (N1)")

# ---- AMC ----------------------------------------------------------------------
ponte <- readRDS(f_ponte) |> transmute(code_amc = as.character(code_amc), id_municipio = cod_ibge)
# os cinco instalados em 2013 entram na AMC do município de origem (ficha)
novos <- c("1504752" = "1506807", "4220000" = "4207007", "4212650" = "4209409",
           "5006275" = "5003256", "4314548" = "4302105")
stopifnot(!any(names(novos) %in% ponte$id_municipio), all(novos %in% ponte$id_municipio))
ponte <- bind_rows(ponte, tibble(id_municipio = names(novos),
                                 code_amc = ponte$code_amc[match(novos, ponte$id_municipio)]))
stopifnot(nrow(ponte) == 5570L, !anyDuplicated(ponte$id_municipio), n_distinct(ponte$code_amc) == 4298L)

pa <- censos |> inner_join(ponte, by = "id_municipio", relationship = "many-to-one") |>
  group_by(code_amc, ano) |> summarise(pop = sum(pop, na.rm = TRUE), .groups = "drop") |>
  tidyr::pivot_wider(names_from = ano, values_from = pop, names_prefix = "p")
if (sum(pa$p1991) != num(b91$V) || sum(pa$p2022) != 203080756)
  stop("âncora AMC: a soma por AMC não reproduz o total do Brasil em 1991 ou 2022")
stopifnot(all(pa$p1991 > 0), all(pa$p2022 > 0))

# ---- Dose da AMC (regra única de R/00_tratamento.R sobre a série somada) -------
s <- carregar_serie_s3(".")
dep <- s |> inner_join(ponte, by = "id_municipio", relationship = "many-to-one") |>
  mutate(id_municipio = code_amc) |>
  calcular_dependencia(.janela_tratamento) |>
  mutate(categoria = categorizar_dependencia(perc_petrodependencia)) |>
  adicionar_dose() |>
  transmute(code_amc = format(id_municipio, scientific = FALSE, trim = TRUE),
            perc_petrodependencia, categoria = as.character(categoria), dose_num)

# ---- Geografia: UF, microrregião, vizinhos, litoral ---------------------------
cod <- utils::read.csv(f_cod, colClasses = "character")
geo <- cod |> select(id_municipio, sigla_uf, id_microrregiao, municipio) |>
  inner_join(ponte, by = "id_municipio") |>
  group_by(code_amc) |>
  summarise(uf = first(sigla_uf), micro = first(id_microrregiao),
            nomes = paste(municipio, collapse = " + "), .groups = "drop")

g <- st_read(f_gpkg, quiet = TRUE) |> mutate(code_amc = as.character(code_amc)) |>
  st_transform(5880)
g <- st_make_valid(st_simplify(g, dTolerance = 200))
stopifnot(setequal(g$code_amc, pa$code_amc))
# vizinhas: a menos de 500 m (a malha tem frestas; o toque estrito isolava 50 AMCs)
nb <- st_is_within_distance(g, g, dist = 500)
nb <- lapply(seq_along(nb), function(i) setdiff(nb[[i]], i))
# litoral: AMC com mais de 2 km do contorno do país longe de fronteira terrestre
br <- st_union(st_buffer(g, 300))
contorno <- st_cast(st_boundary(br), "MULTILINESTRING")
outros <- st_transform(spData::world, 5880) |> filter(iso_a2 != "BR")
junto_pais <- st_union(st_buffer(st_make_valid(outros), 3000))
toca <- which(lengths(st_is_within_distance(g, contorno, dist = 1500)) > 0)
costa_m <- numeric(nrow(g))
costa_m[toca] <- vapply(toca, function(i) {
  seg <- st_difference(st_intersection(contorno, st_buffer(st_geometry(g)[i], 1500)), junto_pais)
  as.numeric(sum(st_length(seg)))
}, numeric(1))
viz <- tibble(code_amc = g$code_amc, costeira = costa_m > 2000,
              vizinhas = vapply(nb, function(k) paste(g$code_amc[k], collapse = ";"), ""))

# ---- Taxas e referências ------------------------------------------------------
per <- list(c9100 = c("p1991", "p2000", 8.92),   # 1/9/1991 a 1/8/2000
            c0010 = c("p2000", "p2010", 10),
            c1022 = c("p2010", "p2022", 12))
taxa <- function(a, b, t) 100 * ((b / a)^(1 / t) - 1)
d <- pa |> left_join(geo, by = "code_amc") |> left_join(viz, by = "code_amc") |>
  left_join(dep, by = "code_amc")
stopifnot(nrow(d) == 4298L, !anyNA(d$uf))
# referência = o agregado do grupo sem a própria AMC
ref_grupo <- function(a, b, t, grupo) {
  A <- ave(a, grupo, FUN = sum) - a; B <- ave(b, grupo, FUN = sum) - b
  ifelse(A > 0, taxa(A, B, t), NA_real_)
}
idx <- lapply(strsplit(d$vizinhas, ";"), function(k) match(k, d$code_amc))
for (k in names(per)) {
  a <- d[[per[[k]][1]]]; b <- d[[per[[k]][2]]]; t <- as.numeric(per[[k]][3])
  d[[k]]               <- taxa(a, b, t)
  d[[paste0(k, "_uf")]]  <- ref_grupo(a, b, t, d$uf)
  d[[paste0(k, "_mic")]] <- ref_grupo(a, b, t, d$micro)
  d[[paste0(k, "_costa_uf")]] <- ifelse(d$costeira,
    ref_grupo(a, b, t, ifelse(d$costeira, d$uf, paste0("int_", d$uf))), NA_real_)
  d[[paste0(k, "_viz")]] <- vapply(idx, function(j) {
    j <- j[!is.na(j)]; if (!length(j)) return(NA_real_)
    taxa(sum(a[j]), sum(b[j]), t)
  }, numeric(1))
}
utils::write.csv(select(d, -vizinhas), file.path(dir_obj, "crescimento_amc.csv"), row.names = FALSE)

# ---- Eleitorado (TSE), 2004-2024 ----------------------------------------------
x <- as.data.frame(readRDS(f_tse)) |>
  filter(turno == 1, cd_tipo_eleicao == "2", !exterior, !linha_fantasma,
         ano >= 2004, ano <= 2024,
         (ano %% 4 == 0 & cd_cargo == "11") | (ano %% 4 == 2 & cd_cargo == "3"))
stopifnot(!anyDuplicated(x[c("ano", "cod_tse")]))
# âncora: aptos das ordinárias de 2024 nos municípios (ARMADILHAS_TSE.md §16.5)
if (sum(x$aptos[x$ano == 2024]) != 155912680) stop("âncora TSE 2024: soma dos aptos difere de 155.912.680")
el <- x |> mutate(cod_tse = sprintf("%05d", as.integer(cod_tse))) |>
  inner_join(cod |> transmute(cod_tse = sprintf("%05d", as.integer(id_municipio_tse)), id_municipio),
             by = "cod_tse", relationship = "many-to-one") |>
  select(ano, id_municipio, aptos)
perfil <- x |> count(ano, name = "linhas") |>
  left_join(el |> count(ano, name = "casadas"), by = "ano")
utils::write.table(perfil, file.path("R", "dados", "saidas", "eleitorado_perfil.tsv"),
                   sep = "\t", row.names = FALSE, quote = FALSE)
if (any(perfil$linhas - perfil$casadas > 3)) stop("ponte TSE -> IBGE perdeu mais de 3 municípios num ano")
utils::write.csv(el, file.path(dir_obj, "eleitorado_municipio.csv"), row.names = FALSE)

cat(sprintf("Crescimento por AMC: %d AMCs (%d costeiras, %d sem vizinha); eleitorado %d-%d\n",
            nrow(d), sum(d$costeira), sum(lengths(nb) == 0), min(el$ano), max(el$ano)))
