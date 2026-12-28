# 13_campos_2020.R
# Eleição de prefeito de Campos dos Goytacazes em 2020 (cap. 6): candidatos, partido, votos nos dois turnos, tempo de TV e participação.
# Ficha: FICHAS_EXTRACAO/tse.eleicao_prefeito_campos_2020.md. O tempo de TV vem do banco do estudo original (HGPE/dt_campos.Rda).
# Saídas (fora do git): DADOS/objetos/campos_2020_candidatos.tsv e campos_2020_participacao.tsv
# Uso: Rscript R/dados/13_campos_2020.R   (da raiz)
suppressMessages({library(dplyr); library(DBI)})
f_banco <- path.expand(if (nzchar(Sys.getenv("TSE_DUCKDB"))) Sys.getenv("TSE_DUCKDB") else "~/novissimos_dados_tse/bancos/tse.duckdb")
f_tv <- "dados/osf/Relatorio Faperj/HGPE/dt_campos.Rda"; for (f in c(f_banco, f_tv)) if (!file.exists(f)) stop("ausente: ", f)
con <- dbConnect(duckdb::duckdb(shared_home = FALSE), f_banco, read_only = TRUE)
v <- dbGetQuery(con, "SELECT turno::INT turno, nr_candidato::INT nr, sum(votos_nominais) votos, sum(votos_anulados) anulados, count(*) n FROM voto_candidato_municipio
  WHERE ano = 2020 AND cod_tse = 58190 AND cd_cargo = 11 AND NOT suplementar AND NOT voto_transito GROUP BY 1, 2")
cand <- dbGetQuery(con, "SELECT DISTINCT NR_CANDIDATO::INT nr, NM_URNA_CANDIDATO urna, partido_sigla_na_data partido, DS_COMPOSICAO_COLIGACAO coligacao FROM candidatura
  WHERE ANO_ELEICAO = 2020 AND cod_tse = 58190 AND CD_CARGO = 11 AND NR_TURNO = 1 AND NOT suplementar AND DS_SITUACAO_CANDIDATURA = 'APTO'")
det <- dbGetQuery(con, "SELECT turno::INT turno, sum(QT_APTOS) aptos, sum(QT_COMPARECIMENTO) comparecimento, sum(QT_VOTOS_BRANCOS) brancos, sum(QT_TOTAL_VOTOS_VALIDOS) validos, sum(QT_TOTAL_VOTOS_ANULADOS) anulados FROM detalhe_munzona
  WHERE ano = 2020 AND cod_tse = 58190 AND CD_CARGO = '11' AND NOT suplementar AND NOT linha_fantasma GROUP BY 1 ORDER BY 1")
dbDisconnect(con, shutdown = TRUE)
stopifnot(all(v$n == 1), all(v$anulados == 0), sum(v$turno == 1) == 10, sum(v$turno == 2) == 2, nrow(cand) == 11, !anyDuplicated(cand$nr))
e <- new.env(); load(f_tv, e); tv <- as.data.frame(e$dt_campos) |> transmute(nr = as.integer(NR_CANDIDATO), candidato = Candidato, votos_estudo = as.numeric(`Número.de.votos`), tempo_tv_s = as.numeric(`Tempo.em.segundos`))
soma <- tapply(v$votos, v$turno, sum); if (!all(soma == det$validos)) stop("soma dos candidatos difere dos votos válidos do detalhe")
# candidatura cujos votos foram anulados na totalização: fica na tabela, fora do denominador
d <- cand |> left_join(v |> filter(turno == 1) |> select(nr, votos_1t = votos), by = "nr") |> left_join(v |> filter(turno == 2) |> select(nr, votos_2t = votos), by = "nr") |>
  inner_join(tv, by = "nr", relationship = "one-to-one") |> mutate(anulados = is.na(votos_1t))
stopifnot(nrow(d) == 11, sum(d$anulados) == 1, all(d$votos_1t == d$votos_estudo, na.rm = TRUE), d$votos_estudo[d$anulados] == det$anulados[det$turno == 1], !anyNA(d$tempo_tv_s))
d <- d |> mutate(votos_1t = votos_estudo, pct_1t = ifelse(anulados, NA, 100 * votos_1t / det$validos[1]), pct_2t = 100 * votos_2t / det$validos[2]) |>
  select(nr, candidato, partido, coligacao, tempo_tv_s, votos_1t, pct_1t, anulados, votos_2t, pct_2t) |> arrange(desc(votos_1t)); print(d)
det <- det |> mutate(comparecimento_pct = 100 * comparecimento / aptos, abstencao_pct = 100 - comparecimento_pct, brancos_nulos_pct = 100 * (comparecimento - validos) / comparecimento); print(det)
grava <- function(x, n) utils::write.table(x, file.path("DADOS/objetos", n), sep = "\t", row.names = FALSE, quote = FALSE, na = "")
grava(d, "campos_2020_candidatos.tsv"); grava(det, "campos_2020_participacao.tsv"); cat("ok\n")
