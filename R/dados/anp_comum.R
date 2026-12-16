# anp_comum.R
# Funções comuns da série S3: chave de nome, arquivo-ponte de municípios e
# casamento das grafias da ANP com o código IBGE.
#
# A ANP não publica código de município: suas tabelas trazem "NOME-UF". O
# casamento é feito por nome normalizado + UF contra o arquivo-ponte versionado
# (R/dados/ponte_municipios.tsv, extraído de ~/dados_municipais/codigos.csv),
# com uma tabela de grafias da ANP que diferem do nome do IBGE
# (R/dados/anp_nomes_alias.tsv). Toda linha da ANP com valor diferente de zero
# tem de casar com exatamente um código, e nenhum código pode receber duas
# grafias no mesmo ano; senão o script para.

chave_nome <- function(nome, uf) {
  n <- toupper(iconv(trimws(nome), from = "UTF-8", to = "ASCII//TRANSLIT"))
  paste0(gsub("[^A-Z]", "", n), "-", uf)
}

ler_ponte <- function() {
  p <- read.delim("R/dados/ponte_municipios.tsv", colClasses = "character",
                  encoding = "UTF-8")
  # auditoria mínima do ponte
  stopifnot(nrow(p) == 5570, !anyDuplicated(p$id_municipio),
            all(nchar(p$id_municipio) == 7))
  dv <- vapply(substr(p$id_municipio, 1, 6), function(s) {
    d <- as.integer(strsplit(s, "")[[1]]); w <- c(1, 2, 1, 2, 1, 2)
    pr <- d * w; pr <- ifelse(pr > 9, pr %/% 10 + pr %% 10, pr)
    (10 - sum(pr) %% 10) %% 10
  }, numeric(1))
  ok <- dv == as.integer(substr(p$id_municipio, 7, 7))
  # exceções medidas em 13/12/2026 sobre codigos.csv (sha256 71d9ec67...): os nove
  # códigos abaixo não seguem o DV módulo 10 e são válidos no cadastro do IBGE
  excecoes_dv <- c("2201919", "2201988", "2202251", "2611533", "3117836", "3152131",
                   "4305871", "5203939", "5203962")
  if (any(!ok & !p$id_municipio %in% excecoes_dv)) {
    stop("dígito verificador inválido no ponte: ",
         paste(p$id_municipio[!ok & !p$id_municipio %in% excecoes_dv], collapse = ", "))
  }
  p$chave <- chave_nome(p$municipio, p$sigla_uf)
  if (anyDuplicated(p$chave)) stop("chave nome-UF duplicada no ponte: ",
                                   paste(p$chave[duplicated(p$chave)], collapse = ", "))
  p
}

# Casa um vetor de chaves da ANP com o código IBGE. Devolve o código ou NA.
codigo_ibge <- function(chave, ponte = ler_ponte()) {
  al <- read.delim("R/dados/anp_nomes_alias.tsv", colClasses = "character",
                   encoding = "UTF-8", comment.char = "#")
  stopifnot(!anyDuplicated(al$chave_anp), all(al$id_municipio %in% ponte$id_municipio))
  # o nome do IBGE escrito no alias tem de ser o do ponte para aquele código
  nome_ponte <- ponte$municipio[match(al$id_municipio, ponte$id_municipio)]
  if (any(nome_ponte != al$nome_ibge)) {
    stop("alias com código que não é do município declarado: ",
         paste(al$chave_anp[nome_ponte != al$nome_ibge], collapse = ", "))
  }
  cod <- ponte$id_municipio[match(chave, ponte$chave)]
  sem <- is.na(cod)
  cod[sem] <- al$id_municipio[match(chave[sem], al$chave_anp)]
  cod
}
