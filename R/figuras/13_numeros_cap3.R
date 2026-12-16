# R/figuras/13_numeros_cap3.R — números da moldura do cap. 3, lidos da série S3 e não digitados.
#
# Numerador: royalties + participações especiais que a ANP pagou ao município
# (R$ correntes, deflacionados pelo IPCA para jan/2023); denominador: receita
# orçamentária líquida do SICONFI. Série 2005-2020 (R/dados/05_serie_s3.R).
# A população vem do banco do projeto (só para valores por habitante).
#
# Uso: source("R/figuras/13_numeros_cap3.R"); numeros_cap3()

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists("carregar_serie_s3", mode = "function")) source(file.path(raiz_projeto(), "R", "00_tratamento.R"))
if (!exists("deflator_ipca")) source(file.path(raiz_projeto(), "R", "deflator_ipca.R"))

.gini <- function(x) {
  x <- sort(x)
  n <- length(x)
  sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x))
}

numeros_cap3 <- function() {
  raiz <- raiz_projeto()
  s <- carregar_serie_s3(raiz)
  env <- new.env()
  load(file.path(raiz, "dados", "osf", "bancos_base", "banco_relatorio.Rda"), envir = env)
  b <- dplyr::ungroup(env$banco_relatorio)
  # população dos Censos, interpolada (R/dados/08_populacao_censos.R), não a
  # estimativa anual do IBGE
  pop <- carregar_populacao_censos(raiz) |>
    dplyr::transmute(id_municipio = as.numeric(id_municipio), ano, populacao = pop_censo)
  if (anyDuplicated(pop[c("id_municipio", "ano")])) stop("população com município-ano duplicado")

  a <- dependencia_anual(s) |>
    dplyr::left_join(deflator_ipca, by = "ano", relationship = "many-to-one") |>
    dplyr::mutate(real = rendas_petroleo * fator_ipca)
  if (anyNA(a$rendas_petroleo)) stop("série S3 com rendas_petroleo ausente")
  if (anyNA(a$real)) stop("deflator sem algum ano da série")

  # Totais anuais e fases
  tot <- a |> dplyr::group_by(ano) |>
    dplyr::summarise(real = sum(real) / 1e9, recebedores = sum(rendas_petroleo > 0), .groups = "drop")
  v <- function(k) tot$real[tot$ano == k]
  pico <- tot[which.max(tot$real), ]
  pico_pre <- tot[tot$ano <= 2014, ][which.max(tot$real[tot$ano <= 2014]), ]

  # Concentração acumulada
  acc <- a |> dplyr::group_by(id_municipio) |>
    dplyr::summarise(v = sum(real), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(v))
  conc <- function(k) 100 * sum(acc$v[seq_len(k)]) / sum(acc$v)

  # Gini por ano: todos os municípios (zero incluído) e só entre recebedores
  g <- a |> dplyr::group_by(ano) |>
    dplyr::summarise(todos = .gini(rendas_petroleo),
                     receb = .gini(rendas_petroleo[rendas_petroleo > 0]), .groups = "drop")

  # Percentual anual entre os que têm >= 1%
  med_ano <- a |> dplyr::filter(!is.na(perc_petro_anual), perc_petro_anual >= .limites_petro[1]) |>
    dplyr::group_by(ano) |>
    dplyr::summarise(med = stats::median(perc_petro_anual), n = dplyr::n(), .groups = "drop")
  mv <- function(k) med_ano$med[med_ano$ano == k]

  # Janela de tratamento 2009-2013: quem recebe pela ANP e em que grau
  d <- calcular_dependencia(s, .janela_tratamento) |> adicionar_dose()
  zero_anp <- sum(d$rendas == 0)
  ate1 <- sum(d$rendas > 0 & d$perc_petrodependencia <= .limites_petro[1], na.rm = TRUE)
  tratados <- lista_tratados(s) |> dplyr::filter(grau_alto(categoria_dose) %in% TRUE)

  # Petro-rendas fora da ANP: o que os municípios sem pagamento direto da ANP
  # declararam como royalties ao FINBRA em 2009-2012 (fundo especial e cota
  # estadual do art. 9º da Lei 7.990/1989). 2013 fica fora pela quebra da série.
  sem_anp <- as.numeric(d$id_municipio[d$rendas == 0])
  fin <- b |> dplyr::filter(ano %in% 2009:2012) |>
    dplyr::transmute(id_municipio = as.numeric(id_municipio), roy = royalties_deflacionado) |>
    dplyr::filter(id_municipio %in% sem_anp)
  fin_com <- dplyr::n_distinct(fin$id_municipio[fin$roy > 0 & !is.na(fin$roy)])
  fin_tot <- sum(fin$roy, na.rm = TRUE) / 1e9
  trat_fin <- b |> dplyr::filter(ano %in% 2009:2012,
                                 as.numeric(id_municipio) %in% as.numeric(tratados$id_municipio))
  trat_tot <- sum(trat_fin$royalties_deflacionado, na.rm = TRUE) / 1e9

  # Denominador de receitas correntes
  dc <- calcular_dependencia(s, .janela_tratamento, receita = "receita_corr_liq") |> adicionar_dose()
  m <- dplyr::inner_join(d |> dplyr::select(id_municipio, c1 = categoria_dose),
                         dc |> dplyr::select(id_municipio, c2 = categoria_dose),
                         by = "id_municipio", relationship = "one-to-one")
  alta_orc <- grau_alto(m$c1) %in% TRUE
  alta_cor <- grau_alto(m$c2) %in% TRUE

  # Reclassificação entre ciclos (2009-2012 -> 2013-2016)
  cc <- calcular_dependencia_ciclos(s) |> adicionar_dose()
  w <- cc |> dplyr::select(id_municipio, ciclo, dose_num) |>
    tidyr::pivot_wider(names_from = ciclo, values_from = dose_num)
  sob <- sum(w$`2013-2016` > w$`2009-2012`, na.rm = TRUE)
  des <- sum(w$`2013-2016` < w$`2009-2012`, na.rm = TRUE)
  ciclo_n <- cc |> dplyr::filter(perc_petrodependencia >= .limites_petro[1]) |> dplyr::count(ciclo)
  cn <- function(k) ciclo_n$n[ciclo_n$ciclo == k]
  ciclo_med <- cc |> dplyr::filter(perc_petrodependencia >= .limites_petro[1]) |>
    dplyr::group_by(ciclo) |> dplyr::summarise(med = stats::median(perc_petrodependencia), .groups = "drop")
  cm <- function(k) ciclo_med$med[ciclo_med$ciclo == k]

  # Tratados com petro-rendas por habitante maiores depois do choque
  r <- a |> dplyr::filter(id_municipio %in% as.numeric(tratados$id_municipio)) |>
    dplyr::left_join(pop, by = c("id_municipio", "ano"), relationship = "one-to-one") |>
    dplyr::mutate(pc = real / populacao) |>
    dplyr::group_by(id_municipio, municipio) |>
    dplyr::summarise(pre = mean(pc[ano %in% 2009:2013]), pos = mean(pc[ano %in% 2016:2020]),
                     .groups = "drop")
  if (anyNA(r$pre) || anyNA(r$pos)) stop("tratado sem população em algum ano")
  marica <- a |> dplyr::filter(id_municipio == 3302700)
  mr <- function(k) marica$real[marica$ano == k] / 1e6

  # Rio de Janeiro, 2020: valor por habitante entre recebedores
  rj20 <- a |> dplyr::filter(ano == 2020, sigla_uf == "RJ", rendas_petroleo > 0) |>
    dplyr::left_join(pop, by = c("id_municipio", "ano"), relationship = "one-to-one") |>
    dplyr::mutate(pc = real / populacao)
  pc_mun <- function(nm) rj20$pc[rj20$municipio == nm]

  list(
    c3_ano_ini = min(a$ano), c3_ano_fim = max(a$ano), c3_n_anos = dplyr::n_distinct(a$ano),
    royalties_bi = sum(tot$real),
    c3_real_2005 = v(2005), c3_real_2008 = v(2008), c3_real_2009 = v(2009),
    c3_real_2013 = v(2013), c3_real_2014 = v(2014), c3_real_2015 = v(2015),
    c3_real_2016 = v(2016), c3_real_2018 = v(2018), c3_real_2020 = v(2020),
    c3_queda_2015 = v(2015) / v(2014) - 1, c3_queda_2016 = v(2016) / v(2015) - 1,
    c3_pico_ano = pico$ano, c3_pico_pre_ano = pico_pre$ano,
    conc_10 = conc(10), conc_20 = conc(20),
    recebedores = sum(acc$v > 0),
    c3_receb_2020 = tot$recebedores[tot$ano == 2020],
    municipios = 5570L,
    sem_repasse_2020 = sum(a$ano == 2020 & a$rendas_petroleo == 0),
    gini = min(g$todos), gini_max = max(g$todos),
    gini_2005 = g$todos[g$ano == 2005], gini_2016 = g$todos[g$ano == 2016],
    gini_2020 = g$todos[g$ano == 2020],
    gini_rec_min = min(g$receb), gini_rec_max = max(g$receb),
    c3_med_2014 = mv(2014), c3_med_2016 = mv(2016), c3_med_2020 = mv(2020),
    c3_janela_receb = sum(d$rendas > 0), c3_janela_zero = zero_anp, c3_janela_ate1 = ate1,
    c3_janela_acima1 = sum(d$perc_petrodependencia > .limites_petro[1], na.rm = TRUE),
    c3_fora_anp_mun = fin_com, c3_fora_anp_bi = fin_tot, c3_trat_fin_bi = trat_tot,
    c3_corr_alta_orc = sum(alta_orc), c3_corr_alta_cor = sum(alta_cor),
    c3_corr_muda_alta = sum(alta_orc != alta_cor), c3_corr_muda_grau = sum(m$c1 != m$c2, na.rm = TRUE),
    c3_ciclo_sobem = sob, c3_ciclo_descem = des,
    c3_ciclo_n1_0912 = cn("2009-2012"), c3_ciclo_n1_1316 = cn("2013-2016"),
    c3_ciclo_med_0508 = cm("2005-2008"), c3_ciclo_med_0912 = cm("2009-2012"),
    c3_ciclo_med_1316 = cm("2013-2016"), c3_ciclo_med_1720 = cm("2017-2020"),
    c3_max_anual_min = min(tapply(a$perc_petro_anual, a$ano, max, na.rm = TRUE)),
    c3_tratados = nrow(tratados), c3_trat_subiram = sum(r$pos > r$pre),
    c3_trat_razao_med = stats::median(r$pos / r$pre),
    c3_marica_2009 = mr(2009), c3_marica_2013 = mr(2013), c3_marica_2014 = mr(2014),
    c3_marica_2016 = mr(2016), c3_marica_2018 = mr(2018),
    c3_marica_perc_2013 = marica$perc_petro_anual[marica$ano == 2013],
    c3_marica_perc_2018 = marica$perc_petro_anual[marica$ano == 2018],
    c3_rj20_pc_macae = pc_mun("Macaé"), c3_rj20_pc_campos = pc_mun("Campos dos Goytacazes"),
    c3_rj20_pc_cambuci = pc_mun("Cambuci"), c3_rj20_pc_itaocara = pc_mun("Itaocara"),
    c3_rj20_receb = nrow(rj20), c3_rj20_pc_med = stats::median(rj20$pc)
  )
}
