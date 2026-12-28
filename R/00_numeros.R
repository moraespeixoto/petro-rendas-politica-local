# R/00_numeros.R — objeto único de números de resultado do livro (F3).
# Cada valor tem origem no script/analysis correspondente. A prosa lê daqui.
# Atualizar SEMPRE que uma especificação mudar; nunca digitar o número na prosa.

numeros <- list(
  # Janelas
  ano_min = 2004L,
  ano_max = 2020L
)

# Cap. 3 — moldura da distribuição, lida da série S3 (R/figuras/13_numeros_cap3.R)
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/13_numeros_cap3.R", local = TRUE)
  suppressMessages(numeros_cap3())
}))
# Cap. 4 — gasto em saúde: componentes, duas especificações, primeiro estágio e
# sensibilidades (R/figuras/14_s4_gasto.R), lidos do cache dos modelos do cap. 4
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/01_dados_ch4.R", local = TRUE)
  source("R/figuras/14_s4_gasto.R", local = TRUE)
  s4 <- suppressMessages(prepara_s4(prepara_ch4()))
  grava_objetos_pa(s4)
  # crescimento populacional e eleitorado (R/figuras/15_crescimento_pop.R)
  source("R/figuras/15_crescimento_pop.R", local = TRUE)
  # insumos e desfechos de saúde (R/figuras/16_insumos.R)
  source("R/figuras/16_insumos.R", local = TRUE)
  c(numeros_cap4(s4), numeros_pop(prepara_pop(s4)), numeros_ins(prepara_ins(prepara_ch4())))
}))
# Cap. 5 — modelos multiníveis (R/figuras/07_fig_cap5.R, numeros_cap5()):
# tratamento do livro (graus Alta e Ext. Alta) e robustez (Ext. Alta). Lidos do
# cache dos modelos, que se reestima quando o banco ou o script mudam.
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/07_fig_cap5.R", local = TRUE)
  suppressMessages(numeros_cap5())
}))
# Cap. 5 — eleição de 2016, saúde × educação (R/figuras/12_fig_cap5_2016.R)
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/12_fig_cap5_2016.R", local = TRUE)
  suppressMessages(numeros_cap5_2016())
}))

fmt <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",")
pct_aumento <- function(or, d = 0) {
  paste0(formatC((or - 1) * 100, format = "f", digits = d, decimal.mark = ","), "%")
}
fmt_ic <- function(ic) paste0(fmt(ic[1]), "–", fmt(ic[2]))

pct_abs <- function(x, d = 1) paste0(formatC(abs(100 * x), format = "f", digits = d, decimal.mark = ","), "%")
pct_num <- function(x, d = 1) paste0(formatC(100 * x, format = "f", digits = d, decimal.mark = ","), "%")


# Cap. de impactos políticos — competição (R/figuras/19_nep_serie.R, numeros_cap9())
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/19_nep_serie.R", local = TRUE)
  suppressMessages(numeros_cap9())
}))
# Cap. 7 — participação e sistema partidário no estado (R/figuras/20_fig_sistema_partidario.R, numeros_cap7())
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/20_fig_sistema_partidario.R", local = TRUE)
  suppressMessages(numeros_cap7())
}))

# Cap. 6 — horário eleitoral e eleição de 2020 em Campos (R/figuras/21_fig_hgpe_campos.R)
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/21_fig_hgpe_campos.R", local = TRUE)
  c(numeros_hgpe(), numeros_campos2020())
}))
# Caps. 3 e 4 — petro-rendas por território, impostos e despesa em saúde (R/figuras/23_fig_petrorendas_saude.R)
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/23_fig_petrorendas_saude.R", local = TRUE)
  suppressMessages(numeros_petro_saude())
}))

numeros$contdid_att    <- -0.0719
numeros$contdid_se     <- 0.0129
numeros$contdid_acrt   <- 0.0046
numeros$contdid_acrt_se <- 0.0036

# Caps. 5 e 8 — composição de 2016, especificações originais e distribuições (R/figuras/22_fig_recuperadas_cap5_cap8.R)
numeros <- c(numeros, local({
  if (!exists("raiz_projeto", mode = "function")) source("R/figuras/00_util.R", local = TRUE)
  source("R/figuras/22_fig_recuperadas_cap5_cap8.R", local = TRUE)
  suppressMessages(numeros_recuperadas())
}))
