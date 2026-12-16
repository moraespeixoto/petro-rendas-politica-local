# R/00_tratamento.R
# Definição ÚNICA de petrodependência do livro (eixo C).
#
# Fonte: série S3, DADOS/serie_s3/serie_s3.csv, gerada por R/dados/01-05
# (numerador da ANP: royalties + participação especial pagos ao município;
# denominador do SICONFI/FINBRA: receita orçamentária líquida de deduções, sem
# intraorçamentárias). Ver README_DADOS.md e FICHAS_EXTRACAO/.
#
# Regra (soma sobre soma, em anos pareados):
#   dependência da janela = 100 * Σ rendas de petróleo / Σ receita líquida,
#   somando os dois só nos anos em que a receita do município existe. Ano sem
#   receita declarada (ou com receita implausível) sai do numerador e do
#   denominador; a renda que ficou fora vai em `rendas_sem_receita`.
#   Exige pelo menos metade dos anos da janela pareados (arredondando para cima);
#   abaixo disso a dependência é NA, nunca zero.
#   Graus, intervalos fechados à direita:
#   <=1 Insignificante | <=5 Independente | <=10 Baixa | <=15 Moderada |
#   <=25 Alta | >25 Ext. Alta
# A mesma regra vale para cada ciclo de quatro anos; o tratamento pré-choque é
# a janela 2009-2013. Cutias (1600212) é excluído em todas as janelas.
# Não há corte binário padrão: quem usa um corte o nomeia (cortes_binarios()).
#
# Uso: source("R/00_tratamento.R"); s3 <- carregar_serie_s3();
#      calcular_dependencia(s3, 2009:2013)
# Requer dplyr/purrr.

.ciclos_padrao <- list(
  "2005-2008" = 2005:2008,
  "2009-2012" = 2009:2012,
  "2013-2016" = 2013:2016,
  "2017-2020" = 2017:2020
)
# Dose do cap. 5: os anos do mandato antes do ano da eleição (t-3 a t-1), para
# que receita e decisões do ano eleitoral não entrem na exposição.
# O nome do ciclo é o do mandato, para casar com o desfecho.
.ciclos_pre_eleicao <- list(
  "2005-2008" = 2005:2007,
  "2009-2012" = 2009:2011,
  "2013-2016" = 2013:2015,
  "2017-2020" = 2017:2019
)
.janela_tratamento <- 2009:2013
.excluidos_padrao <- "1600212"

.categorias_petro <- c("Insignificante", "Independente", "Baixa",
                       "Moderada", "Alta", "Ext. Alta")
.limites_petro <- c(1, 5, 10, 15, 25)

carregar_serie_s3 <- function(raiz = ".") {
  f <- file.path(raiz, "DADOS", "serie_s3", "serie_s3.csv")
  if (!file.exists(f)) stop("série S3 ausente: rode R/dados/01-05 (README_DADOS.md): ", f)
  s <- utils::read.csv(f, colClasses = c(id_municipio = "character"))
  req <- c("ano", "id_municipio", "royalties", "pe", "rendas_petroleo",
           "receita_orc_liq", "receita_corr_liq")
  falta <- setdiff(req, names(s))
  if (length(falta)) stop("série S3 sem as colunas: ", paste(falta, collapse = ", "))
  if (anyDuplicated(s[c("ano", "id_municipio")])) stop("série S3 com município-ano duplicado")
  if (nrow(s) != 5570L * length(unique(s$ano))) stop("série S3 não é um painel completo de 5.570 municípios")
  ponte <- utils::read.delim(file.path(raiz, "R", "dados", "ponte_municipios.tsv"),
                             colClasses = "character")
  dplyr::left_join(s, ponte, by = "id_municipio", relationship = "many-to-one")
}

calcular_dependencia <- function(serie, anos, excluir = .excluidos_padrao,
                                 min_anos = ceiling(length(anos) / 2),
                                 receita = c("receita_orc_liq", "receita_corr_liq")) {
  receita <- match.arg(receita)
  if (!all(anos %in% serie$ano)) stop("janela fora da série S3: ", paste(setdiff(anos, serie$ano), collapse = ", "))
  serie |>
    dplyr::filter(ano %in% anos, !id_municipio %in% excluir) |>
    dplyr::mutate(rec = .data[[receita]], pareado = !is.na(rec)) |>
    dplyr::group_by(id_municipio) |>
    dplyr::summarise(
      municipio = dplyr::first(municipio),
      sigla_uf  = dplyr::first(sigla_uf),
      n_anos_janela = dplyr::n(),
      n_anos    = sum(pareado),
      rendas    = sum(rendas_petroleo[pareado]),
      royalties = sum(royalties[pareado]),
      pe        = sum(pe[pareado]),
      receita   = sum(rec[pareado]),
      rendas_sem_receita = sum(rendas_petroleo[!pareado]),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      perc_petrodependencia = dplyr::if_else(n_anos >= min_anos & receita > 0,
                                             100 * rendas / receita, NA_real_),
      perc_so_royalties = dplyr::if_else(n_anos >= min_anos & receita > 0,
                                         100 * royalties / receita, NA_real_),
      # numérico, como nos bancos do livro (IBGE-7 cabe exato num double)
      id_municipio = as.numeric(id_municipio)
    )
}

calcular_dependencia_ciclos <- function(serie, ciclos = .ciclos_padrao,
                                        excluir = .excluidos_padrao, ...) {
  purrr::imap_dfr(ciclos, function(anos, nome) {
    calcular_dependencia(serie, anos, excluir, ...) |>
      dplyr::mutate(ciclo = nome)
  })
}

categorizar_dependencia <- function(perc) {
  cut(perc,
      breaks = c(-Inf, .limites_petro, Inf),
      labels = .categorias_petro,
      right = TRUE, include.lowest = TRUE)
}

adicionar_dose <- function(d) {
  d |>
    dplyr::mutate(
      categoria_dose = categorizar_dependencia(perc_petrodependencia),
      dose_num = as.integer(categoria_dose) - 1L
    )
}

# Cortes binários só por nome explícito. O padrão do livro é grau_alto() (>15%);
# o único corte de robustez é a fronteira de Ext. Alta (>25%).
cortes_binarios <- function(d, cortes = .limites_petro[4:5]) {
  for (k in cortes) {
    d[[paste0("dependencia_acima_", k)]] <-
      dplyr::if_else(is.na(d$perc_petrodependencia), NA, d$perc_petrodependencia > k)
  }
  d
}

# Lista de tratados da janela de tratamento: é o objeto contra o qual o P3
# compara a lista de cada capítulo, do texto e do mapa.
lista_tratados <- function(serie, anos = .janela_tratamento, ...) {
  calcular_dependencia(serie, anos, ...) |>
    adicionar_dose() |>
    dplyr::filter(!is.na(perc_petrodependencia), rendas > 0) |>
    dplyr::arrange(dplyr::desc(perc_petrodependencia)) |>
    dplyr::select(id_municipio, municipio, sigla_uf, n_anos, n_anos_janela,
                  perc_petrodependencia, categoria_dose, rendas_sem_receita)
}

# Binário derivado da escala, não um corte novo: os dois graus mais altos do
# livro (Alta e Ext. Alta, dependência acima de 15%). É o "petrodependente" dos
# capítulos que precisam de dois grupos (cap. de impactos políticos, mapas).
grau_alto <- function(categoria) {
  if (!is.factor(categoria) || !identical(levels(categoria), .categorias_petro))
    stop("grau_alto() espera a categoria de categorizar_dependencia()")
  dplyr::if_else(is.na(categoria), NA, categoria %in% c("Alta", "Ext. Alta"))
}

# Robustez única do livro (decisão do autor, 14/12/2026): só o grau mais alto
# da escala, Ext. Alta (dependência acima de 25%). Não é tratamento principal.
grau_ext_alto <- function(categoria) {
  if (!is.factor(categoria) || !identical(levels(categoria), .categorias_petro))
    stop("grau_ext_alto() espera a categoria de categorizar_dependencia()")
  dplyr::if_else(is.na(categoria), NA, categoria %in% "Ext. Alta")
}

# Dependência anual (para séries e para o tratamento escalonado): 100 * rendas /
# receita líquida no ano; NA quando a receita do ano não existe.
dependencia_anual <- function(serie, excluir = .excluidos_padrao) {
  serie |>
    dplyr::filter(!id_municipio %in% excluir) |>
    dplyr::transmute(id_municipio = as.numeric(id_municipio), ano, municipio, sigla_uf,
                     royalties, pe, rendas_petroleo, receita_orc_liq,
                     perc_petro_anual = dplyr::if_else(is.na(receita_orc_liq), NA_real_,
                                                       100 * rendas_petroleo / receita_orc_liq))
}

# Primeiro ano com dependência anual acima de um corte NOMEADO por quem chama
# (sem padrão: o corte é robustez declarada, não o tratamento do livro).
primeiro_ano_acima <- function(serie, corte) {
  if (missing(corte)) stop("primeiro_ano_acima(): o corte é obrigatório e sem padrão")
  dependencia_anual(serie) |>
    dplyr::filter(!is.na(perc_petro_anual), perc_petro_anual > corte) |>
    dplyr::group_by(id_municipio) |>
    dplyr::summarise(g = as.integer(min(ano)), .groups = "drop")
}

# P3 por objeto: grava a lista de tratados que um capítulo usa e, ao lado, a que
# esta função calcula para o mesmo recorte (graus Alta e Ext. Alta, 2009-2013).
# As duas listas são comparadas depois do render.
registrar_lista_tratados <- function(nome, ids, uf = NULL, raiz = ".", serie = NULL) {
  if (is.null(serie)) serie <- carregar_serie_s3(raiz)
  ref <- lista_tratados(serie) |> dplyr::filter(grau_alto(categoria_dose) %in% TRUE)
  if (!is.null(uf)) ref <- dplyr::filter(ref, sigla_uf %in% uf)
  d <- file.path(raiz, "saidas", "cache", "listas_tratados")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  esc <- function(x, f) writeLines(c("id_municipio", sort(unique(format(as.numeric(x), scientific = FALSE, trim = TRUE)))), f)
  esc(ids, file.path(d, paste0(nome, ".tsv")))
  esc(ref$id_municipio, file.path(d, paste0(nome, ".ref.tsv")))
  invisible(ids)
}

# Rótulo dos dois grupos a partir de grau_alto(); sem dose fica NA (nunca "Outros").
rotulo_grau_alto <- function(alta) {
  dplyr::case_when(alta %in% TRUE ~ "Petro-dependente", alta %in% FALSE ~ "Outros")
}
