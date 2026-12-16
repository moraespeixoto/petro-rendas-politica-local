# R/figuras/09_perfil.R
# Perfil descritivo obrigatório (skill analise-descritiva) da base analítica
# que as figuras do cap. 4 usam. Nenhuma transformação/estimativa nova: exporta
# o painel já construído por 01_dados_ch4.R e roda references/perfil_dados.R.
#
# Saída (não sobrescreve o perfil do cap. 4):
#   ANALISE/perfil_ch4_figuras/perfil.md, perfil.json, *.csv
#
# Uso: Rscript R/figuras/09_perfil.R

if (!exists("raiz_projeto", mode = "function")) source(file.path("R", "figuras", "00_util.R"))
if (!exists("prepara_ch4", mode = "function")) source(file.path("R", "figuras", "01_dados_ch4.R"))

d <- prepara_ch4()

painel <- d$painel |>
  dplyr::select(id_municipio, ano, sigla_uf, municipio, populacao,
                dose_num, categoria_dose, dep_bonanca,
                saude_pc, log_saude_pc, eg_cob_esf, cob_vac_inf, tx_med,
                tx_hosp_csap, tx_mort_csap, tmi, tmi_trienal,
                post2014, event_time) |>
  as.data.frame()

arq_base <- .dir_cache("painel_ch4_analitico.rds")
saveRDS(painel, arq_base)

out_dir <- file.path(raiz_projeto(), "ANALISE", "perfil_ch4_figuras")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

script_perfil <- path.expand(
  "~/.dsh/skills/analise-descritiva/references/perfil_dados.R")
if (!file.exists(script_perfil)) {
  stop("perfil_dados.R não encontrado em ", script_perfil, call. = FALSE)
}

args <- c(script_perfil, arq_base,
          "--safra", "ano",
          "--chave", "id_municipio,ano",
          "--desfecho", "log_saude_pc",
          "--grupo", "categoria_dose",
          "--out", out_dir)
message("[09_perfil] rodando perfil_dados.R em ", nrow(painel), " linhas...")
status <- system2("Rscript", args, stdout = TRUE, stderr = TRUE)
cat(status, sep = "\n")
if (!file.exists(file.path(out_dir, "perfil.json"))) {
  stop("perfil.json não foi gerado; veja a saída acima.", call. = FALSE)
}
cat("\n[09_perfil] perfil gravado em:", out_dir, "\n")
cat("  perfil.json: ", file.info(file.path(out_dir, "perfil.json"))$mtime, "\n")
