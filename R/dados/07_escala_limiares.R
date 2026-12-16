# R/dados/07_escala_limiares.R
# Medição para o F3: onde os limiares da escala do livro (1, 5, 10, 15, 25%)
# caem na distribuição da dependência entre os municípios que recebem rendas do
# petróleo, em cada janela, e quantos ficam a menos de 1 ponto de cada corte
# (a parte da classificação que depende de décimos).
# Saída: R/dados/saidas/escala_limiares.tsv (agregado, versionado).
# Uso: Rscript R/dados/07_escala_limiares.R   (da raiz)
suppressMessages(library(dplyr))
source("R/00_tratamento.R")
s3 <- carregar_serie_s3()
janelas <- c(list("2009-2013" = .janela_tratamento), .ciclos_padrao)
out <- purrr::imap_dfr(janelas, function(anos, nome) {
  d <- calcular_dependencia(s3, anos) |> filter(rendas > 0, !is.na(perc_petrodependencia))
  if (nrow(d) < 100) stop("janela ", nome, ": poucos recebedores (", nrow(d), ")")
  F <- ecdf(d$perc_petrodependencia)
  tibble::tibble(janela = nome, recebedores = nrow(d), limite = .limites_petro,
                 percentil_entre_recebedores = round(100 * F(.limites_petro), 1),
                 acima = vapply(.limites_petro, function(k) sum(d$perc_petrodependencia > k), 1L),
                 a_menos_de_1pp = vapply(.limites_petro, function(k) sum(abs(d$perc_petrodependencia - k) < 1), 1L))
})
write.table(out, "R/dados/saidas/escala_limiares.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
print(as.data.frame(out))
