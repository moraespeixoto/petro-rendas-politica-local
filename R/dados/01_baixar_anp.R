# 01_baixar_anp.R
# Baixa da ANP as tabelas que compõem o numerador da série de petrodependência
# (série S3) e confere cada arquivo contra o sha256 gravado no manifesto
# versionado R/dados/anp_arquivos.tsv. Os arquivos ficam em DADOS/anp/, fora do
# git. Arquivo presente com hash diferente para o script: a ANP republica
# tabelas, e uma republicação muda a série sem avisar.
#
# Fontes (ver FICHAS_EXTRACAO/anp.*.md):
#   - DADOS/anp/royalties/: tabelas anuais "jan-dez" de royalties por beneficiário;
#   - DADOS/anp/pe/: tabelas de distribuição da participação especial, uma por pagamento;
#   - DADOS/anp/anuario/: Anuário Estatístico, dados abertos (tabelas 2.17 a 2.20).
#
# Uso: Rscript R/dados/01_baixar_anp.R   (da raiz do repositório)

man <- read.delim("R/dados/anp_arquivos.tsv", colClasses = "character")
stopifnot(nrow(man) > 0, !anyDuplicated(man$caminho), all(nzchar(man$sha256)))

sha <- function(f) sub(" .*", "", system2("sha256sum", shQuote(f), stdout = TRUE))

baixados <- 0L
for (i in seq_len(nrow(man))) {
  f <- man$caminho[i]
  if (!file.exists(f) || file.size(f) == 0) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(f, ".parcial")
    st <- system2("curl", c("-sfL", "-A", shQuote("Mozilla/5.0"), "-o", shQuote(tmp),
                            shQuote(man$url[i])))
    if (st != 0) stop("download falhou: ", man$url[i])
    if (sha(tmp) != man$sha256[i]) {
      stop("sha256 do arquivo baixado difere do manifesto (a ANP republicou?): ", f,
           "\n  baixado mantido em ", tmp, " para comparação; o manifesto não foi alterado")
    }
    file.rename(tmp, f)
    baixados <- baixados + 1L
  }
  if (sha(f) != man$sha256[i]) stop("sha256 diverge do manifesto: ", f)
}
cat(sprintf("ANP: %d arquivos conferidos (%d baixados agora)\n", nrow(man), baixados))
