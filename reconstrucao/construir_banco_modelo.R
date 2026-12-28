# Reconstrução de banco_modelo (cap. 5) a partir dos componentes locais
suppressPackageStartupMessages({library(tidyverse); library(haven)})
msg <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n", sep="")
bb <- path.expand("~/osf_petro_rendas_faperj/bancos_base")

load(file.path(bb, "banco_relatorio.Rda"))
load(path.expand("~/osf_petro_rendas_faperj/Petrorendas_reeleicao/bd_reeleicao.Rda"))
load(file.path(bb, "pref_eleitos.Rda"))
socio <- read_sav(file.path(bb, "socioeconomicas.sav"))

## ciclo de petrodependencia: regra única do livro (R/00_tratamento.R) sobre a
## série S3 (ANP + SICONFI). Rodar da raiz do repositório.
source("R/00_tratamento.R")
source("R/deflator_ipca.R")
s3 <- carregar_serie_s3()
pop <- banco_relatorio |> ungroup() |>
  transmute(id_municipio = as.numeric(id_municipio), ano = as.integer(ano), populacao)
# rendas do petróleo per capita somadas no ciclo, em R$ de jan/2023, só nos anos
# com receita (os mesmos anos pareados do percentual)
rendas_per_capita <- function(ciclos) {
  ciclos_ano <- tibble::enframe(ciclos, name = "ciclo", value = "ano") |> tidyr::unnest(ano)
  s3 |>
    filter(!is.na(receita_orc_liq), !id_municipio %in% .excluidos_padrao) |>
    mutate(id_municipio = as.numeric(id_municipio)) |>
    inner_join(ciclos_ano, by = "ano") |>
    left_join(deflator_ipca, by = "ano") |>
    left_join(pop, by = c("id_municipio", "ano")) |>
    group_by(id_municipio, ciclo) |>
    summarise(soma_rendas_per_capita = sum(rendas_petroleo * fator_ipca / populacao, na.rm = TRUE),
              .groups = "drop")
}
rendas_pc <- rendas_per_capita(.ciclos_padrao)
rendas_pc_pre <- rendas_per_capita(.ciclos_pre_eleicao) |>
  rename(soma_rendas_per_capita_pre = soma_rendas_per_capita)
ciclo_petro <- calcular_dependencia_ciclos(s3) |>
  adicionar_dose() |>
  left_join(rendas_pc, by = c("id_municipio", "ciclo")) |>
  transmute(id_municipio, ciclo, municipio, uf = sigla_uf,
            perc_dependencia = perc_petrodependencia, categoria_dose, dose_num,
            n_anos_pareados = n_anos, soma_rendas_per_capita) |>
  mutate(ano_eleicao = case_when(ciclo == "2005-2008" ~ 2008,
                                 ciclo == "2009-2012" ~ 2012,
                                 ciclo == "2013-2016" ~ 2016,
                                 ciclo == "2017-2020" ~ 2020))

## dose pré-eleitoral (anos do mandato antes do ano da eleição)
dose_pre <- calcular_dependencia_ciclos(s3, .ciclos_pre_eleicao) |>
  adicionar_dose() |>
  transmute(id_municipio, ciclo, perc_dependencia_pre = perc_petrodependencia,
            categoria_dose_pre = categoria_dose)
ciclo_petro <- ciclo_petro |> left_join(dose_pre, by = c("id_municipio", "ciclo")) |>
  left_join(rendas_pc_pre, by = c("id_municipio", "ciclo"))

## situacao do prefeito (bd_releicao)
sit <- bd_reelicao |>
  select(id_municipio, id_municipio_tse, SIT_08, SIT_12, SIT_16, SIT_20) |>
  pivot_longer(starts_with("SIT_"), names_to = "sit", values_to = "situacao_candidato") |>
  mutate(ano_eleicao = as.numeric(paste0("20", substr(sit, 5, 6)))) |>
  select(-sit)
# 2008: situação refeita onde a lista de eleitos de 2004 estava errada
source("reconstrucao/situacao_2008.R")
sit <- sit |>
  left_join(situacao_2008_corrigida(pref_eleitos), by = c("id_municipio_tse", "ano_eleicao"), relationship = "many-to-one") |>
  mutate(situacao_candidato = coalesce(situacao_nova, as.numeric(situacao_candidato))) |>
  select(-situacao_nova)

## covariáveis do ano eleitoral
cov <- banco_relatorio |>
  filter(ano %in% c(2008, 2012, 2016, 2020)) |>
  select(id_municipio, ano, populacao, Nep_PREFEITO, Nep_VEREADOR, sigla_uf) |>
  rename(ano_eleicao = ano)

## NEP da eleição anterior ao desfecho: o NEP da mesma eleição é
## resultado conjunto com a reeleição
nep_ant <- banco_relatorio |> ungroup() |>
  filter(ano %in% c(2004, 2008, 2012, 2016)) |>
  transmute(id_municipio = as.numeric(id_municipio), ano_eleicao = ano + 4,
            Nep_PREFEITO_ant = Nep_PREFEITO, Nep_VEREADOR_ant = Nep_VEREADOR)

## genero do incumbente: prefeito eleito na eleicao anterior
# genero do incumbente: prefeito eleito na eleicao anterior (ano_eleicao + 4)
gen <- pref_eleitos |>
  filter(ano_eleicao %in% c(2004, 2008, 2012, 2016)) |>
  transmute(id_municipio_tse, ano_genero = ano_eleicao + 4, DS_GENERO = sexo)

banco_modelo <- ciclo_petro |>
  left_join(sit, by = c("id_municipio", "ano_eleicao")) |>
  left_join(cov, by = c("id_municipio", "ano_eleicao")) |>
  left_join(nep_ant, by = c("id_municipio", "ano_eleicao")) |>
  left_join(socio |> select(ibge7, idhm_e_10, Iidhm_r_10, gini_10),
            by = c("id_municipio" = "ibge7")) |>
  left_join(gen, by = c("id_municipio_tse", "ano_eleicao" = "ano_genero")) |>
  mutate(reeleito = as.integer(situacao_candidato == 1),
         # tentou a reeleição: venceu (1) ou perdeu (2); 3 = não tentou, 4 = impedido
         concorreu = as.integer(situacao_candidato %in% c(1, 2)),
         # tratamento do livro: graus Alta e Ext. Alta (>15%), R/00_tratamento.R;
         # robustez única: grau Ext. Alta (>25%). Decisão do autor, 14/12/2026.
         petro_alta     = as.integer(grau_alto(categoria_dose)),
         petro_ext_alta = as.integer(grau_ext_alto(categoria_dose)),
         # os mesmos, com a dose pré-eleitoral (modelos do cap. 5)
         petro_alta_pre     = as.integer(grau_alto(categoria_dose_pre)),
         petro_ext_alta_pre = as.integer(grau_ext_alto(categoria_dose_pre)),
         ciclo = factor(ciclo), uf = factor(sigla_uf),
         DS_GENERO = factor(DS_GENERO))

# uma linha por município e eleição: a junção não pode multiplicar registros
stopifnot(nrow(banco_modelo) == nrow(ciclo_petro), !any(duplicated(banco_modelo[c("id_municipio", "ano_eleicao")])))
cat("dims: ciclo_petro", nrow(ciclo_petro), "| sit", nrow(sit), "| cov", nrow(cov), "| socio", nrow(socio), "| gen", nrow(gen), "\n")
cat("banco_modelo apos joins:", nrow(banco_modelo), "\n")
# grava no repositório (DADOS/, fora do git); a cópia antiga do acervo fica intacta
save(banco_modelo, file = file.path("DADOS", "banco_modelo.Rda"))
msg("banco_modelo salvo:", nrow(banco_modelo), "linhas")
cat("situacao x ciclo:\n"); print(table(banco_modelo$ano_eleicao, banco_modelo$situacao_candidato, useNA = "ifany"))
cat("genero:\n"); print(table(banco_modelo$DS_GENERO, useNA="ifany"))
cat("NAs por variavel:\n"); print(colSums(is.na(banco_modelo |> select(populacao, Nep_PREFEITO, Nep_VEREADOR, idhm_e_10, Iidhm_r_10, gini_10, DS_GENERO))))

# conferência das colunas do cap. 5 (os modelos estão em R/figuras/07_fig_cap5.R)
cat("concorreu x situacao:\n"); print(table(banco_modelo$concorreu, banco_modelo$situacao_candidato, useNA = "ifany"))
cat("grau alto: ciclo inteiro x pré-eleitoral:\n"); print(table(banco_modelo$petro_alta, banco_modelo$petro_alta_pre, useNA = "ifany"))
cat("NEP anterior ausente por eleição:\n"); print(tapply(is.na(banco_modelo$Nep_PREFEITO_ant), banco_modelo$ano_eleicao, sum))
