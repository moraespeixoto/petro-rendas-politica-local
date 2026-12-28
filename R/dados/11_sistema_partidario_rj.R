# 11_sistema_partidario_rj.R
# Eleições gerais no Estado do Rio de Janeiro, 1998-2026 (cap. 7): votos e cadeiras por partido, índices do sistema
# partidário e participação por cargo e por município. Ficha: FICHAS_EXTRACAO/tse.eleicoes_gerais_rj.md
#
# Fonte: banco canônico do TSE (~/novissimos_dados_tse/bancos/tse.duckdb; variável de ambiente TSE_DUCKDB).
# Saídas em DADOS/objetos/ (fora do git; rj_perfil e rj_ancora_original, de conferência, em R/dados/saidas/): rj_votos_partido, rj_cadeiras, rj_indices, rj_volatilidade,
# rj_participacao_cargo, rj_participacao_municipio, rj_comparacao_uf,
# rj_abstencao_turno, rj_perfil, rj_ancora_original (.tsv).
# Uso: Rscript R/dados/11_sistema_partidario_rj.R   (da raiz do projeto)

suppressMessages({library(dplyr); library(tidyr); library(DBI); library(duckdb)})
if (!file.exists("_quarto.yml")) stop("rode da raiz do projeto")
amb <- function(v, padrao) path.expand(if (nzchar(Sys.getenv(v))) Sys.getenv(v) else padrao)
f_banco <- amb("TSE_DUCKDB", "~/novissimos_dados_tse/bancos/tse.duckdb")
f_linhagem <- file.path(dirname(f_banco), "linhagem_partidaria", "partidos.csv")
for (f in c(f_banco, f_linhagem)) if (!file.exists(f)) stop("ausente: ", f)

ANOS <- seq(1998L, 2026L, 4L)
CARGOS <- c("1" = "Presidente", "3" = "Governador", "5" = "Senador", "6" = "Deputado federal", "7" = "Deputado estadual")
VAGAS <- c("6" = 46L, "7" = 70L)
DATA <- as.Date(c("1998-10-04", "2002-10-06", "2006-10-01", "2010-10-03", "2014-10-05", "2018-10-07", "2022-10-02", "2026-10-04"))
names(DATA) <- ANOS
grava <- function(d, nome) utils::write.table(d, file.path(if (nome %in% c("rj_perfil", "rj_ancora_original")) "R/dados/saidas" else "DADOS/objetos", paste0(nome, ".tsv")), sep = "\t", row.names = FALSE, quote = FALSE, na = "")

con <- dbConnect(duckdb(shared_home = FALSE), f_banco, read_only = TRUE)
q <- function(sql) dbGetQuery(con, sql)
filtro <- "ano BETWEEN 1998 AND 2026 AND ano % 4 = 2 AND turno = 1 AND NOT suplementar AND NOT exterior AND cd_cargo IN (1,3,5,6,7)"

# 1. Votos válidos por partido -------------------------------------------------
v <- q(paste("SELECT ano, cd_cargo, nr_partido::INT nr, any_value(sg_partido) sg_fonte, count(DISTINCT cod_tse) n_mun,
  sum(votos_nominais_partido) nominais, sum(votos_legenda) legenda FROM voto_partido_municipio WHERE sg_uf = 'RJ' AND", filtro, "GROUP BY 1,2,3"))
numero <- q("SELECT id, nr::INT nr, desde, ate FROM partido_numero"); sigla <- q("SELECT id, sigla, desde FROM partido_sigla")
linhagem <- function(nr, ano) mapply(function(n, a) { d <- DATA[[as.character(a)]]
  k <- numero$id[numero$nr == n & (is.na(numero$desde) | numero$desde <= d) & (is.na(numero$ate) | numero$ate > d)]
  if (length(k) != 1) stop("número de partido sem linhagem única: ", n, " em ", a, " (", paste(k, collapse = ","), ")"); k }, nr, ano)
rotulo <- function(id, ano) mapply(function(i, a) { s <- sigla[sigla$id == i & (is.na(sigla$desde) | sigla$desde <= DATA[[as.character(a)]]), ]
  if (!nrow(s)) stop("linhagem sem sigla: ", i); s$sigla[order(s$desde, na.last = FALSE)][nrow(s)] }, id, ano)
v <- v |> mutate(partido = unname(linhagem(nr, ano)), sigla = unname(rotulo(partido, ano)), votos = nominais + legenda) |>
  group_by(ano, cd_cargo) |> mutate(pct = 100 * votos / sum(votos)) |> ungroup() |> filter(votos > 0) |> arrange(cd_cargo, ano, desc(votos))
stopifnot(!anyDuplicated(v[c("ano", "cd_cargo", "partido")]), setequal(v$ano, ANOS))

# 2. Cadeiras -------------------------------------------------------------------
cad <- q("SELECT ANO_ELEICAO ano, CD_CARGO cd_cargo, NR_PARTIDO::INT nr, partido_linhagem, count(*) cadeiras FROM candidatura
  WHERE SG_UF = 'RJ' AND CD_CARGO IN (6,7) AND ANO_ELEICAO BETWEEN 1998 AND 2026 AND ANO_ELEICAO % 4 = 2 AND eleito AND voto_da_chave
  AND NOT suplementar GROUP BY 1,2,3,4") |> mutate(partido = unname(linhagem(nr, ano)), sigla = unname(rotulo(partido, ano)))
if (!all(cad$partido == cad$partido_linhagem)) stop("linhagem calculada difere da do banco")
tot <- cad |> group_by(ano, cd_cargo) |> summarise(n = sum(cadeiras), .groups = "drop")
if (nrow(tot) != 2 * length(ANOS) || !all(tot$n == VAGAS[as.character(tot$cd_cargo)])) { print(tot); stop("cadeiras diferentes do número legal") }
# partido da mesma sigla em linhagens separadas pela fusão (PL antes e depois do Prona) fica na mesma linha da tabela
cad <- cad |> group_by(ano, cd_cargo) |> mutate(pct = 100 * cadeiras / sum(cadeiras)) |> ungroup() |> arrange(cd_cargo, ano, desc(cadeiras))

# 3. Participação ----------------------------------------------------------------
det <- q("SELECT ano, CD_CARGO::INT cd_cargo, cod_tse::INT cod_tse, sum(QT_APTOS) aptos, sum(QT_COMPARECIMENTO) comparecimento,
  sum(QT_VOTOS_BRANCOS) brancos, sum(coalesce(QT_TOTAL_VOTOS_VALIDOS, 0)) validos_detalhe, sum(coalesce(QT_VOTOS_NULOS_TECNICOS, 0)) + sum(coalesce(QT_TOTAL_VOTOS_ANULADOS, 0)) +
  sum(coalesce(QT_TOTAL_VOTOS_ANUL_SUBJUD, 0)) anulados FROM detalhe_munzona WHERE SG_UF = 'RJ' AND ano BETWEEN 1998 AND 2026 AND ano % 4 = 2 AND turno = 1
  AND NOT suplementar AND NOT exterior AND NOT linha_fantasma AND NOT coalesce(voto_transito, FALSE) AND CD_CARGO IN ('1','3','5','6','7') GROUP BY 1,2,3")
val <- q(paste("SELECT ano, cd_cargo, cod_tse, sum(votos_nominais_partido + votos_legenda) validos FROM voto_partido_municipio WHERE sg_uf = 'RJ' AND", filtro, "GROUP BY 1,2,3"))
mun <- q("SELECT cod_tse, id_municipio_ibge id_municipio, nm_municipio_ibge municipio FROM municipio WHERE sg_uf = 'RJ' AND NOT exterior")
# abstenção no 1º e no 2º turno (só onde houve 2º turno)
abst <- q("SELECT ano, turno::INT turno, CD_CARGO::INT cd_cargo, sum(QT_APTOS) aptos, sum(QT_COMPARECIMENTO) comparecimento FROM detalhe_munzona
  WHERE SG_UF = 'RJ' AND ano BETWEEN 1998 AND 2026 AND ano % 4 = 2 AND NOT suplementar AND NOT exterior AND NOT linha_fantasma AND NOT coalesce(voto_transito, FALSE)
  AND CD_CARGO IN ('1','3') GROUP BY 1,2,3 ORDER BY 3,1,2") |> mutate(cargo = CARGOS[as.character(cd_cargo)], pct_abstencao = 100 * (aptos - comparecimento) / aptos)
# comparação entre estados: assembleias (e Câmara Legislativa do DF, cargo 8)
v_uf <- q("SELECT ano, sg_uf uf, nr_partido::INT nr, sum(votos_nominais_partido + votos_legenda) votos FROM voto_partido_municipio WHERE ano BETWEEN 1998 AND 2026
  AND ano % 4 = 2 AND turno = 1 AND NOT suplementar AND NOT exterior AND cd_cargo IN (7,8) GROUP BY 1,2,3")
c_uf <- q("SELECT ANO_ELEICAO ano, SG_UF uf, NR_PARTIDO::INT nr, count(*) cadeiras FROM candidatura WHERE CD_CARGO IN (7,8) AND ANO_ELEICAO BETWEEN 1998 AND 2026
  AND ANO_ELEICAO % 4 = 2 AND eleito AND voto_da_chave AND NOT suplementar GROUP BY 1,2,3")
dbDisconnect(con, shutdown = TRUE)
p <- det |> left_join(val, by = c("ano", "cd_cargo", "cod_tse"), relationship = "one-to-one") |>
  left_join(mun, by = "cod_tse", relationship = "many-to-one") |>
  mutate(votos_eleitor = ifelse(cd_cargo == 5 & ano %in% c(2002, 2010, 2018, 2026), 2L, 1L), possiveis = comparecimento * votos_eleitor,
         nulos = possiveis - brancos - validos, nulos_digitados = ifelse(ano >= 2022, nulos - anulados, NA))
stopifnot(!anyNA(p$validos), !anyNA(p$id_municipio), all(p$nulos >= 0), !anyDuplicated(p[c("ano", "cd_cargo", "cod_tse")]))
n_mun <- p |> count(ano, cd_cargo); stopifnot(all(n_mun$n == ifelse(n_mun$ano == 1998, 91, 92)))

cargo_ano <- p |> group_by(ano, cd_cargo) |> summarise(across(c(aptos, comparecimento, possiveis, brancos, nulos, nulos_digitados, validos, validos_detalhe), sum), .groups = "drop") |>
  mutate(cargo = CARGOS[as.character(cd_cargo)], pct_abstencao = 100 * (aptos - comparecimento) / aptos, pct_brancos = 100 * brancos / possiveis,
         pct_nulos = 100 * nulos / possiveis, pct_nulos_digitados = 100 * nulos_digitados / possiveis)
# âncora 2: válidos por partido x válidos do detalhe (independentes). O detalhe de alguns anos não traz a legenda no total.
leg <- v |> group_by(ano, cd_cargo) |> summarise(legenda = sum(legenda), .groups = "drop")
anc <- cargo_ano |> left_join(leg, by = c("ano", "cd_cargo")) |>
  mutate(dif = pmin(abs(validos / validos_detalhe - 1), abs(validos / (validos_detalhe + legenda) - 1)))
if (any(anc$dif > 0.002)) { print(as.data.frame(anc[anc$dif > 0.002, c("ano", "cargo", "validos", "validos_detalhe", "legenda", "dif")])); stop("válidos divergem do detalhe da votação") }

# 4. Índices ----------------------------------------------------------------------
nep <- v |> group_by(ano, cd_cargo) |> summarise(nep_votos = 1 / sum((votos / sum(votos))^2), n_partidos = n(), .groups = "drop")
desp <- full_join(v |> filter(cd_cargo %in% 6:7) |> select(ano, cd_cargo, partido, pv = pct), cad |> select(ano, cd_cargo, partido, pc = pct), by = c("ano", "cd_cargo", "partido"),
                  relationship = "one-to-one") |> mutate(across(c(pv, pc), \(x) coalesce(x, 0)))
ind2 <- desp |> group_by(ano, cd_cargo) |> summarise(fragmentacao = 1 - sum((pc / 100)^2), nep_cadeiras = 1 / sum((pc / 100)^2), n_partidos_cadeira = sum(pc > 0),
  desproporcionalidade = sum(abs(pv - pc)) / 2, maior_bancada = max(pc) / 100 * VAGAS[[as.character(cd_cargo[1])]], .groups = "drop")
indices <- nep |> left_join(ind2, by = c("ano", "cd_cargo")) |> mutate(cargo = CARGOS[as.character(cd_cargo)], .after = cd_cargo)

# Volatilidade (Pedersen): soma dos |ΔV| / 2. Fusão ou incorporação entre as duas eleições: os votos de t-1 vão ao partido resultante.
lin <- utils::read.csv(f_linhagem, na.strings = c("NA", "")); lin$fim <- as.Date(lin$fim)
sucessor <- function(id, de, ate) { repeat { k <- lin[lin$id == id, ]; if (nrow(k) != 1) stop("linhagem ausente: ", id)
  if (is.na(k$fim) || k$fim <= de || k$fim > ate) return(id); id <- k$destino } }
vol1 <- function(cg, a, regra = TRUE) { d0 <- v[v$cd_cargo == cg & v$ano == a - 4, ]; d1 <- v[v$cd_cargo == cg & v$ano == a, ]
  if (regra) d0$partido <- vapply(d0$partido, sucessor, "", de = DATA[[as.character(a - 4)]], ate = DATA[[as.character(a)]])
  x <- full_join(d0 |> group_by(partido) |> summarise(p0 = sum(pct)), d1 |> select(partido, p1 = pct), by = "partido")
  sum(abs(coalesce(x$p1, 0) - coalesce(x$p0, 0))) / 2 }
volat <- expand_grid(cd_cargo = as.integer(names(CARGOS)), ano = ANOS[-1]) |> rowwise() |>
  mutate(volatilidade = vol1(cd_cargo, ano), sem_ajuste_fusao = vol1(cd_cargo, ano, FALSE)) |> ungroup() |>
  mutate(periodo = paste0(ano - 4, "–", ano), cargo = CARGOS[as.character(cd_cargo)])

# 4b. O Rio entre os estados: volatilidade, NEP em votos, NEP em cadeiras e cadeiras de PT e PSDB nas assembleias
tot_uf <- c_uf |> group_by(ano) |> summarise(n = sum(cadeiras), ufs = n_distinct(uf)); print(as.data.frame(tot_uf))
if (!all(tot_uf$ufs == 27 & tot_uf$n == 1059)) stop("assembleias: total diferente de 1.059 cadeiras em 27 unidades")
v_uf <- v_uf |> filter(votos > 0) |> mutate(partido = unname(linhagem(nr, ano))) |> group_by(ano, uf) |> mutate(pct = 100 * votos / sum(votos)) |> ungroup()
c_uf <- c_uf |> mutate(partido = unname(linhagem(nr, ano))) |> group_by(ano, uf) |> mutate(pct = 100 * cadeiras / sum(cadeiras)) |> ungroup()
vol_uf <- v_uf |> distinct(uf, ano) |> filter(ano > 1998) |> rowwise() |> mutate(volatilidade = { a <- ano; u <- uf; d0 <- v_uf[v_uf$uf == u & v_uf$ano == a - 4, ]
  if (!nrow(d0)) NA_real_ else { d0$partido <- vapply(d0$partido, sucessor, "", de = DATA[[as.character(a - 4)]], ate = DATA[[as.character(a)]])
    x <- full_join(d0 |> group_by(partido) |> summarise(p0 = sum(pct)), v_uf[v_uf$uf == u & v_uf$ano == a, c("partido", "pct")], by = "partido")
    sum(abs(coalesce(x$pct, 0) - coalesce(x$p0, 0))) / 2 } }) |> ungroup()
ufs <- c_uf |> group_by(ano, uf) |> summarise(nep_cadeiras = 1 / sum((pct / 100)^2), pct_pt = sum(pct[partido == "PT"]), pct_psdb = sum(pct[partido == "PSDB"]), .groups = "drop") |>
  left_join(v_uf |> group_by(ano, uf) |> summarise(nep_votos = 1 / sum((pct / 100)^2), .groups = "drop"), by = c("ano", "uf"), relationship = "one-to-one") |>
  left_join(vol_uf, by = c("ano", "uf"), relationship = "one-to-one")
print(as.data.frame(ufs |> filter(is.na(nep_votos)) |> select(ano, uf)))
chk <- ufs |> filter(uf == "RJ") |> left_join(volat |> filter(cd_cargo == 7) |> select(ano, vr = volatilidade), by = "ano"); stopifnot(all(abs(chk$volatilidade - chk$vr) < 1e-9, na.rm = TRUE))

# 5. Âncora contra o estudo original ---------------------------------------------
orig <- "historico/relatorio_faperj_html/RIO_SISTEMA_PARTIDARIO"; le <- function(f) { e <- new.env(); as.data.frame(ungroup(get(load(file.path(orig, f), e), e))) }
if (file.exists(file.path(orig, "NEP.Rda"))) {
  o <- bind_rows(
    le("NEP.Rda") |> filter(NR_TURNO == 1) |> transmute(indice = "nep_votos", ano = as.integer(as.character(ano)), cd_cargo = as.integer(CD_CARGO), original = nep),
    le("FRAG.Rda") |> transmute(indice = "fragmentacao", ano = as.integer(as.character(ano)), cd_cargo = 7L, original = frag_al),
    le("Indice_D.Rda") |> transmute(ano = as.integer(as.character(ano)), `7` = D_ALERJ, `6` = D_CAMARA) |> pivot_longer(-ano, names_to = "cd_cargo", values_to = "original") |> mutate(cd_cargo = as.integer(cd_cargo), indice = "desproporcionalidade"),
    le("volatilidade.Rda") |> select(cd_cargo = X11, starts_with("V_")) |> pivot_longer(-cd_cargo, names_to = "k", values_to = "original") |>
      transmute(indice = "volatilidade", ano = 2000L + as.integer(substr(k, 3, 4)), cd_cargo = as.integer(cd_cargo), original))
  novo <- bind_rows(indices |> select(ano, cd_cargo, nep_votos, fragmentacao, desproporcionalidade) |> pivot_longer(-c(ano, cd_cargo), names_to = "indice", values_to = "novo"),
                    volat |> transmute(ano, cd_cargo, indice = "volatilidade", novo = volatilidade))
  o <- o |> left_join(novo, by = c("indice", "ano", "cd_cargo"), relationship = "one-to-one") |> mutate(dif = novo - original, across(c(original, novo, dif), \(x) round(x, 4)))
  if (anyNA(o$novo)) stop("índice original sem correspondente"); grava(o, "rj_ancora_original"); print(as.data.frame(o), row.names = FALSE)
}

r <- function(d) mutate(d, across(where(is.double), \(x) round(x, 5)))
grava(r(v |> select(ano, cd_cargo, partido, sigla, votos, pct)), "rj_votos_partido"); grava(r(cad |> select(ano, cd_cargo, partido, sigla, cadeiras, pct)), "rj_cadeiras")
grava(r(indices), "rj_indices"); grava(r(volat), "rj_volatilidade"); grava(r(cargo_ano |> select(-validos_detalhe)), "rj_participacao_cargo")
grava(p |> filter(cd_cargo == 3) |> transmute(ano, id_municipio, municipio, aptos, comparecimento, brancos, nulos, nulos_digitados, validos) |> arrange(ano, id_municipio), "rj_participacao_municipio")
grava(r(ufs), "rj_comparacao_uf"); grava(r(abst), "rj_abstencao_turno"); print(as.data.frame(abst))
grava(v |> group_by(ano, cd_cargo) |> summarise(n_partidos = n(), n_mun = max(n_mun), nominais = sum(nominais), legenda = sum(legenda), .groups = "drop"), "rj_perfil")
print(as.data.frame(r(indices))); print(as.data.frame(r(volat))); print(as.data.frame(r(cargo_ano |> select(ano, cargo, starts_with("pct")))))
message("11_sistema_partidario_rj: ok")
