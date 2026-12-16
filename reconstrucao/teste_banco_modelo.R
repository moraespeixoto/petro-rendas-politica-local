suppressPackageStartupMessages({library(tidyverse); library(haven); library(lme4)})
bb <- path.expand("~/osf_petro_rendas_faperj/bancos_base")
load(file.path(bb, "banco_relatorio.Rda"))
load(path.expand("~/osf_petro_rendas_faperj/Petrorendas_reeleicao/bd_reeleicao.Rda"))
load(file.path(bb, "pref_eleitos.Rda"))
socio <- read_sav(file.path(bb, "socioeconomicas.sav"))

ciclo_petro <- banco_relatorio |>
  filter(ano >= 2005, id_municipio != 1600212) |>
  mutate(ciclo = case_when(ano %in% 2005:2008 ~ "2005-2008", ano %in% 2009:2012 ~ "2009-2012",
                           ano %in% 2013:2016 ~ "2013-2016", ano %in% 2017:2020 ~ "2017-2020"),
         royalties_per_capita = royalties_deflacionado / populacao) |>
  filter(!is.na(ciclo)) |>
  group_by(id_municipio, ciclo) |>
  summarise(perc_dependencia = sum(valor_receitas_royalties, na.rm = TRUE) / sum(valor_receitas_orcamentarias, na.rm = TRUE) * 100,
            soma_royalties_per_capita = sum(royalties_per_capita, na.rm = TRUE), municipio = first(municipio), uf = first(uf), .groups = "drop") |>
  mutate(ano_eleicao = case_when(ciclo == "2005-2008" ~ 2008, ciclo == "2009-2012" ~ 2012,
                                 ciclo == "2013-2016" ~ 2016, ciclo == "2017-2020" ~ 2020))
sit <- bd_reelicao |>
  select(id_municipio, id_municipio_tse, SIT_08, SIT_12, SIT_16, SIT_20) |>
  pivot_longer(starts_with("SIT_"), names_to = "sit", values_to = "situacao_candidato") |>
  mutate(ano_eleicao = as.numeric(paste0("20", substr(sit, 5, 6)))) |> select(-sit)
cov <- banco_relatorio |> filter(ano %in% c(2008, 2012, 2016, 2020)) |>
  select(id_municipio, ano, populacao, Nep_PREFEITO, Nep_VEREADOR, sigla_uf) |> rename(ano_eleicao = ano)
gen_prev <- pref_eleitos |> filter(ano_eleicao %in% c(2004, 2008, 2012, 2016)) |>
  transmute(id_municipio_tse, ano_eleicao = ano_eleicao + 4, DS_GENERO_inc = sexo)
gen_same <- pref_eleitos |> filter(ano_eleicao %in% c(2008, 2012, 2016, 2020)) |>
  transmute(id_municipio_tse, ano_eleicao, DS_GENERO_cand = sexo)

bm <- ciclo_petro |>
  left_join(sit, by = c("id_municipio", "ano_eleicao")) |>
  left_join(cov, by = c("id_municipio", "ano_eleicao")) |>
  left_join(socio |> select(ibge7, idhm_e_10, Iidhm_r_10, gini_10), by = c("id_municipio" = "ibge7")) |>
  left_join(gen_prev, by = c("id_municipio_tse", "ano_eleicao")) |>
  left_join(gen_same, by = c("id_municipio_tse", "ano_eleicao")) |>
  mutate(reeleito = as.integer(situacao_candidato == 1),
         Dependencia_20 = as.integer(perc_dependencia >= 20),
         ciclo = factor(ciclo), uf = factor(sigla_uf))

run <- function(dados, gen, rotulo) {
  dados$DS_GENERO <- factor(dados[[gen]])
  d <- subset(dados, situacao_candidato %in% c(1,2,3) & DS_GENERO %in% c("MASCULINO","FEMININO"))
  if (nrow(d) < 100) { cat(rotulo, ": N insuficiente\n"); return(invisible()) }
  m <- glmer(reeleito ~ Dependencia_20 + log(populacao) + idhm_e_10 + Iidhm_r_10 + gini_10 +
               Nep_PREFEITO + Nep_VEREADOR + DS_GENERO + (1 | ciclo/uf),
             data = d, family = binomial, control = glmerControl(optimizer = "bobyqa"))
  or <- exp(fixef(m))
  cat(sprintf("%-45s N=%6d | Dep20 OR=%.2f | logpop OR=%.3f | masc OR=%.2f\n",
              rotulo, nrow(d), or["Dependencia_20"], or["log(populacao)"], or["DS_GENEROMASCULINO"]))
}
run(bm, "DS_GENERO_inc", "1:3, genero do incumbente (prev)")
run(bm, "DS_GENERO_cand", "1:3, genero do candidato (mesmo ano)")
run(subset(bm, situacao_candidato %in% c(1,2)), "DS_GENERO_inc", "1:2, genero do incumbente")
run(subset(bm, situacao_candidato %in% c(1,2)), "DS_GENERO_cand", "1:2, genero do candidato")
cat("\nNAs:\n"); print(colSums(is.na(bm |> select(populacao, Nep_PREFEITO, idhm_e_10, gini_10, DS_GENERO_inc, DS_GENERO_cand))))
