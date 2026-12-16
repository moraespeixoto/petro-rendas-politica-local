# 03_royalties_anp.R
# Royalties do petróleo e do gás distribuídos a cada município, por ano de
# pagamento, a partir das tabelas anuais "jan-dez" da ANP (uma linha por
# município, 12 meses × [Lei 7.990/89, Lei 9.478/97, total do mês]).
# De 2018 em diante lê-se a folha TOTAL (concessão + partilha).
#
# Âncoras (ficha FICHAS_EXTRACAO/anp.royalties_beneficiarios.md):
#   (A) interna, por arquivo e mês: soma das linhas municipais = linha
#       "TOTAL MUNICÍPIOS" da própria tabela (tolerância R$ 10 por mês);
#   (B) externa, por ano e UF: soma municipal = "Municípios de <UF>" do
#       Anuário Estatístico da ANP (tabela 2.17 da edição 2018, 2008-2017;
#       tabela 2.19 da edição 2021, 2018-2020), em R$ mil (tolerância declarada
#       abaixo, TOL_ANUARIO).
#
# Saída: DADOS/serie_s3/royalties_municipio_ano.csv (fora do git) e o
# relatório de âncoras R/dados/saidas/royalties_ancoras.tsv (versionado).
#
# Uso: Rscript R/dados/03_royalties_anp.R   (da raiz do repositório)

suppressMessages(library(dplyr))
source("R/dados/anp_comum.R")

ANOS <- 2005:2020
TOL_MES <- 10            # R$, âncora interna por mês
TOL_ANUARIO <- 0.001     # fração, âncora externa por UF-ano (0,1%)
TOL_NACIONAL <- 0.003    # fração, âncora externa nacional por ano (0,3%)

ler_royalties_ano <- function(ano) {
  f <- sprintf("DADOS/anp/royalties/royalties-tabelas-jan-dez-%d.xlsx", ano)
  if (!file.exists(f)) stop("falta ", f, ": rode R/dados/01_baixar_anp.R")
  folhas <- readxl::excel_sheets(f)
  fo <- if ("TOTAL" %in% folhas) "TOTAL" else folhas[1]
  x <- suppressMessages(readxl::read_excel(f, sheet = fo, col_names = FALSE,
                                           col_types = "text"))
  m <- as.matrix(x)
  # O primeiro bloco "MUNICÍPIOS" é o dos municípios; um segundo bloco, no fim,
  # traz "Depósitos judiciais" (valor retido em juízo, não recebido), que fica
  # de fora, como no Anuário, que o publica em categoria própria.
  hs <- which(trimws(m[, 2]) %in% c("MUNICÍPIOS", "MUNICIPIOS"))
  if (!length(hs) || length(hs) > 2) stop(f, ": cabeçalho MUNICÍPIOS: ", length(hs), " ocorrências")
  h <- hs[1]
  col_tot <- grep("^(Concess[aã]o )?Total", m[h, ])
  if (length(col_tot) != 12) stop(f, ": esperava 12 colunas de total mensal, achei ", length(col_tot))
  fim <- grep("^TOTAL( MUNIC|$)", trimws(m[, 2]))
  fim <- fim[fim > h][1]
  if (is.na(fim)) stop(f, ": linha de total do bloco municipal ausente")
  if (length(hs) == 2 && fim > hs[2]) stop(f, ": total do bloco municipal depois do bloco de depósitos")
  corpo <- m[(h + 1):(fim - 1), , drop = FALSE]
  eh_mun <- grepl("-[A-Z]{2}$", trimws(corpo[, 2]))
  if (any(!eh_mun & !is.na(corpo[, 2]) & nzchar(trimws(corpo[, 2])))) {
    stop(f, ": linhas inesperadas no bloco municipal: ",
         paste(head(corpo[!eh_mun, 2], 5), collapse = " | "))
  }
  corpo <- corpo[eh_mun, , drop = FALSE]
  val <- apply(corpo[, col_tot], 2, function(z) as.numeric(z))
  if (anyNA(val)) stop(f, ": valor mensal não numérico em ", sum(is.na(val)), " células")
  tot_linha <- as.numeric(m[fim, col_tot])
  dif <- colSums(val) - tot_linha
  if (any(abs(dif) > TOL_MES)) {
    stop(f, ": âncora interna falhou; soma municipal - TOTAL MUNICÍPIOS por mês = ",
         paste(round(dif, 2), collapse = ", "))
  }
  nome_uf <- trimws(corpo[, 2])
  data.frame(ano = ano,
             nome = sub("-[A-Z]{2}$", "", nome_uf),
             uf = sub(".*-([A-Z]{2})$", "\\1", nome_uf),
             uf_coluna = trimws(corpo[, 1]),
             royalties = rowSums(val),
             meses_com_valor = rowSums(val != 0),
             dif_ancora_interna_max = max(abs(dif)),
             stringsAsFactors = FALSE)
}

roy <- bind_rows(lapply(ANOS, ler_royalties_ano))
if (any(roy$uf != roy$uf_coluna)) stop("UF do nome difere da coluna UF em ",
                                       sum(roy$uf != roy$uf_coluna), " linhas")

# --- código IBGE -------------------------------------------------------------
ponte <- ler_ponte()
roy$chave <- chave_nome(roy$nome, roy$uf)
roy$id_municipio <- codigo_ibge(roy$chave, ponte)
sem_cod <- roy |> filter(is.na(id_municipio))
if (any(sem_cod$royalties != 0)) {
  stop("linhas da ANP com royalties e sem código IBGE:\n",
       paste(unique(sem_cod$chave[sem_cod$royalties != 0]), collapse = "\n"))
}
dup <- roy |> filter(!is.na(id_municipio)) |> count(ano, id_municipio) |> filter(n > 1)
if (nrow(dup)) stop("código IBGE recebe duas grafias no mesmo ano: ",
                    paste(unique(dup$id_municipio), collapse = ", "))

# --- âncora externa: Anuário, municípios por UF ------------------------------
ler_anuario <- function(f) {
  x <- read.csv2(f, fileEncoding = "UTF-8-BOM", colClasses = "character",
                 check.names = FALSE)
  names(x) <- c("benef", "ano", "valor")
  br <- grepl(",", x$valor)   # edição 2018 mistura "457925,72" e "621148"
  v <- numeric(nrow(x))
  v[br] <- as.numeric(gsub(",", ".", gsub(".", "", x$valor[br], fixed = TRUE)))
  v[!br] <- as.numeric(x$valor[!br])
  if (anyNA(v)) stop(f, ": valor não numérico no Anuário")
  x$valor <- v
  x$ano <- as.integer(x$ano)
  x
}
UF_NOME <- c(AC = "Acre", AL = "Alagoas", AM = "Amazonas", AP = "Amapá", BA = "Bahia",
             CE = "Ceará", DF = "Distrito Federal", ES = "Espírito Santo", GO = "Goiás",
             MA = "Maranhão", MG = "Minas Gerais", MS = "Mato Grosso do Sul",
             MT = "Mato Grosso", PA = "Pará", PB = "Paraíba", PE = "Pernambuco",
             PI = "Piauí", PR = "Paraná", RJ = "Rio de Janeiro", RN = "Rio Grande do Norte",
             RO = "Rondônia", RR = "Roraima", RS = "Rio Grande do Sul", SC = "Santa Catarina",
             SE = "Sergipe", SP = "São Paulo", TO = "Tocantins")
an <- bind_rows(
  ler_anuario("DADOS/anp/anuario/ae2018_anuario-2018-abertos-tabela2-17.csv") |>
    filter(ano <= 2017) |> mutate(edicao = 2018L),
  ler_anuario("DADOS/anp/anuario/ae2021_anuario-2021-dados_abertos-tabela2-19.csv") |>
    filter(ano >= 2018) |> mutate(edicao = 2021L)) |>
  filter(grepl("^Munic", benef)) |>
  mutate(uf_nome = sub("^Munic[ií]pios de(\\(a\\)\\(o\\))? ", "", benef),
         uf = names(UF_NOME)[match(uf_nome, UF_NOME)])
if (anyNA(an$uf)) stop("UF do Anuário não reconhecida: ", paste(unique(an$uf_nome[is.na(an$uf)]), collapse = ", "))

anc <- roy |> group_by(ano, uf) |> summarise(anp_tabela = sum(royalties) / 1000, .groups = "drop") |>
  full_join(an |> select(ano, uf, anuario = valor, edicao), by = c("ano", "uf")) |>
  filter(ano %in% 2008:2020) |>
  mutate(anp_tabela = coalesce(anp_tabela, 0), anuario = coalesce(anuario, 0),
         dif = anp_tabela - anuario,
         dif_rel = ifelse(anuario > 0, dif / anuario, ifelse(anp_tabela > 0, Inf, 0)))
dir.create("R/dados/saidas", showWarnings = FALSE)
write.table(anc |> filter(anp_tabela > 0 | anuario > 0) |> arrange(ano, uf) |>
              mutate(across(c(anp_tabela, anuario, dif), \(v) round(v, 1)),
                     dif_rel = signif(dif_rel, 3)),
            "R/dados/saidas/royalties_ancoras.tsv", sep = "\t", quote = FALSE, row.names = FALSE)
tot_ano <- anc |> group_by(ano) |> summarise(anp = sum(anp_tabela), anuario = sum(anuario), .groups = "drop") |>
  mutate(raz = anp / anuario)
print(as.data.frame(tot_ano), digits = 7)
if (any(abs(tot_ano$raz - 1) > TOL_NACIONAL)) stop("âncora externa nacional falhou (tolerância ",
                                                   TOL_NACIONAL, ")")
exc <- read.delim("R/dados/royalties_ancora_excecoes.tsv", comment.char = "#",
                  colClasses = c("integer", "character", "numeric", "character"))
falha <- anc |> filter(abs(dif_rel) > TOL_ANUARIO, abs(dif) > 1) |>
  left_join(exc, by = c("ano", "uf"))
nova <- falha |> filter(is.na(dif_mil) | abs(dif - dif_mil) > 1)
if (nrow(nova)) {
  print(as.data.frame(nova))
  stop("âncora externa (Anuário, municípios por UF): ", nrow(nova),
       " divergência(s) fora de R/dados/royalties_ancora_excecoes.tsv ou com valor mudado")
}
sumidas <- anti_join(exc, falha, by = c("ano", "uf"))
if (nrow(sumidas)) stop("exceção registrada que não diverge mais (atualizar a lista): ",
                        paste(sumidas$ano, sumidas$uf, collapse = ", "))
cat(sprintf("âncora externa: %d UF-ano, %d divergências registradas e conferidas\n",
            nrow(anc), nrow(falha)))

dir.create("DADOS/serie_s3", recursive = TRUE, showWarnings = FALSE)
write.csv(roy |> filter(!is.na(id_municipio)) |>
            select(ano, id_municipio, nome_anp = nome, uf, royalties, meses_com_valor),
          "DADOS/serie_s3/royalties_municipio_ano.csv", row.names = FALSE)
cat(sprintf("royalties: %d município-ano, %d anos; âncoras interna e externa aprovadas\n",
            sum(!is.na(roy$id_municipio)), length(ANOS)))
