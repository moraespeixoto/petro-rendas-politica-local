# R/figuras/10_revisao_visual.R
# Ciclo de revisão visual da skill visualizacao-cientifica: para cada figura,
# gera prévia no tamanho final em cor, cinza, deuteranopia, protanopia e
# tritanopia, e roda as checagens automáticas de previa_figura.R.
#
# Saída em saidas/preview/: rev_<nome>.png, rev_<nome>_cinza.png, etc.
# As prévias são geradas a partir do PDF vetorial (fonte embutida) já gravado
# por salva_fig(), então o que se lê é o artefato que o livro receberia.
#
# Uso: Rscript R/figuras/10_revisao_visual.R

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))

script_previa <- path.expand(
  "~/.dsh/skills/visualizacao-cientifica/references/previa_figura.R")
if (!file.exists(script_previa)) {
  stop("previa_figura.R não encontrado: ", script_previa, call. = FALSE)
}
source(script_previa)

# Figuras que precisam de leitura visual prioritária (as que carregam o
# argumento do livro). As demais seguem o mesmo padrão de tema/paleta.
prioritarias <- c("fig-es-saude", "fig-es-painel", "fig-did-coef",
                  "fig-saude-pc-traj", "fig-esf-traj", "fig-csap-traj",
                  "fig-love-plot", "fig-smd-ratio", "fig-sintese-doses",
                  "fig-cs-painel", "fig-cs-esf", "cap5-reeleicao-or",
                  "cap9-comparecimento", "cap9-brancos-nulos", "cap9-forest-ols",
                  "fig-royalties-municipios-traj", "fig-municipios-saude-exemplo",
                  "fig-dist-dose",
                  "apx-heterogeneidade-porte")

m <- .manifesto()
res <- list()
for (nm in prioritarias) {
  pdf <- .dir_pdf(paste0(nm, ".pdf"))
  if (!file.exists(pdf)) {
    message("  [revisao] PDF ausente: ", nm, " (role run_all.R antes)")
    next
  }
  tam <- m[m$nome == nm, ]
  w <- if (nrow(tam)) tam$width[1] else 6.1
  h <- if (nrow(tam)) tam$height[1] else 4.0
  res[[nm]] <- tryCatch({
    r <- previa_figura(pdf, .dir_preview(paste0("rev_", nm)),
                       largura = w, altura = h, dpi = 150)
    message("  [revisao] ", nm, ": falhas = ", length(r$falhas),
            if (length(r$falhas)) paste0(" -> ", paste(r$falhas, collapse = "; ")) else "")
    r
  }, error = function(e) {
    message("  [revisao] ", nm, ": erro -> ", conditionMessage(e))
    NULL
  })
}

falhas <- unlist(lapply(res, function(r) r$falhas))
cat("\n[10_revisao_visual] figuras revisadas:", length(res),
    "| falhas automáticas:", length(falhas), "\n")
if (length(falhas)) cat(paste(" -", falhas, collapse = "\n"), "\n")
