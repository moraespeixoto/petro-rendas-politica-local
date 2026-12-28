# R/figuras/run_all.R
# Reproduz TODAS as figuras não-mapa do livro a partir dos dados reais.
#
# Uso (a partir da raiz do projeto):
#   Rscript R/figuras/run_all.R
#
# O que ele faz:
#   1. carrega o tema único (R/viz_tema.R quando existir; fallback local em
#      R/figuras/00_util.R) e os formatos PT-BR;
#   2. reconstrói o painel do cap. 4 (banco_relatorio + PNUD + RDS) e reestima
#      os modelos (fixest, MatchIt, did) — cache em saidas/cache/;
#   3. reestima o glmer do cap. 5 e os OLS do cap. 9;
#   4. grava PNG 200 dpi em saidas/preview/ e PDF vetorial em
#      saidas/pdf/.
#
# Não renderiza o livro e não edita .qmd. A integração no livro é manual (ver
# saidas/FIGURAS.md).

raiz <- local({
  d <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (i in 1:8) {
    if (file.exists(file.path(d, "_quarto.yml"))) return(d)
    pai <- dirname(d); if (identical(pai, d)) break; d <- pai
  }
  stop("Rode a partir da raiz do projeto (com _quarto.yml).", call. = FALSE)
})
setwd(raiz)

source(file.path("R", "figuras", "00_util.R"))
message("Tema das figuras: ", .informa_tema())

# Cada script só define funções; a execução é explícita aqui (o bloco
# `if (sys.nframe() == 0L)` de cada arquivo serve para rodá-lo sozinho).
etapas <- list(
  list(arquivo = "01_dados_ch4.R",         chamada = "prepara_ch4()"),
  list(arquivo = "02_fig_event_studies.R", chamada = "faz_event_studies()"),
  list(arquivo = "03_fig_forest_did.R",    chamada = "faz_forest_did()"),
  list(arquivo = "04_fig_series_dose.R",   chamada = "faz_series_dose()"),
  list(arquivo = "05_fig_love.R",          chamada = "faz_love_plots()"),
  list(arquivo = "06_fig_sintese_cs.R",    chamada = "faz_sintese_cs()"),
  list(arquivo = "07_fig_cap5.R",          chamada = "faz_fig_cap5()"),
  list(arquivo = "19_nep_serie.R",         chamada = "faz_fig_nep_serie()"),
  list(arquivo = "20_fig_sistema_partidario.R", chamada = "faz_fig_cap7()"),
  list(arquivo = "21_fig_hgpe_campos.R",   chamada = "faz_fig_cap6()"),
  list(arquivo = "22_fig_recuperadas_cap5_cap8.R", chamada = "faz_recuperadas()"),
  list(arquivo = "23_fig_petrorendas_saude.R", chamada = "faz_fig_recuperadas_cap3_cap4()"),
  list(arquivo = "08_fig_cap9.R",          chamada = "faz_cap9()")
)

t0 <- Sys.time()
falhas_etapas <- character()
for (e in etapas) {
  cat("\n============================================================\n")
  cat("== ", e$arquivo, " -> ", e$chamada, "\n")
  cat("============================================================\n")
  ok <- tryCatch({
    source(file.path("R", "figuras", e$arquivo))
    eval(parse(text = e$chamada))
    TRUE
  }, error = function(err) {
    message("[run_all] FALHOU em ", e$arquivo, ": ", conditionMessage(err))
    FALSE
  })
  if (!ok) falhas_etapas <- c(falhas_etapas, e$arquivo)
}
dt <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
cat(sprintf("\n[run_all] concluído em %.1f min\n", dt))
if (length(falhas_etapas)) {
  cat("[run_all] ETAPAS COM FALHA:", paste(falhas_etapas, collapse = ", "), "\n")
} else {
  cat("[run_all] todas as etapas concluídas.\n")
}
png <- list.files(file.path("saidas", "preview"), pattern = "\\.png$",
                  full.names = FALSE)
png <- png[!grepl("^prev_", png)]
cat("[run_all] prévias geradas (", length(png), "):\n", paste(" -", png, collapse = "\n"), "\n")
