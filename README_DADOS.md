# Dados do livro — o que existe, de onde vem e o que pode ser redistribuído

**Atualizado em:** 13/12/2026.

## Estrutura local

O render lê a pasta `dados/` (não versionada; symlinks para o acervo do projeto):

| caminho | conteúdo |
|---|---|
| `dados/osf/` | árvore `~/osf_petro_rendas_faperj/`: `bancos_base/` (banco_relatorio, banco_modelo, mapa_royalties, estado, pref_eleitos, socioeconomicas), `Petrorendas_reeleicao/`, `Relatorio Faperj/HGPE/`, `artigo_vertice/bancos/` |
| `dados/impactos/` | microdados de 2024 do cap. 9: `unificado_royalties_receitas.Rda`, `resultados_finais_2024_rj.Rda`, `ABS_98_24_pop_mun.Rda`, `nep_96_24.Rda`, `fragmentacao_geral.Rda` |
| `DADOS/` | bancos processados do cap. 4 (PNUD 2010, RDS de saúde) e `banco_relatorio.Rda` |

Os quatro bancos reconstruídos em 2026 (`estado`, `mapa_royalties`, `pref_eleitos`, `banco_modelo`) estão descritos em `reconstrucao/README.md` e `reconstrucao/MANIFESTO_DADOS.tsv` (28 arquivos com md5).

## Série de petrodependência (S3): extração reprodutível

Gerada do zero, da raiz do repositório, nesta ordem (os dados ficam em `DADOS/`, fora do git):

| passo | script | o que faz | âncora (para com `stop()`) |
|---|---|---|---|
| 1 | `R/dados/01_baixar_anp.R` | baixa os 306 arquivos da ANP listados em `R/dados/anp_arquivos.tsv` | sha256 de cada arquivo contra o manifesto |
| 2 | `R/dados/02_pe_anp.R` | participação especial por município e ano de pagamento | soma das tabelas = total "Municípios"; tabelas × Anuário nos anos que fecham; edições 2018 × 2021 do Anuário |
| 3 | `R/dados/03_royalties_anp.R` | royalties por município e ano (12 meses) | soma mensal = total; UF-ano contra o Anuário, com as 8 exceções medidas em `R/dados/royalties_ancora_excecoes.tsv` |
| 4 | `R/dados/04_receita_siconfi.R` | receita orçamentária líquida de deduções, sem intraorçamentárias (BigQuery, Base dos Dados) | DCA Anexo I-C da API do SICONFI, amostra fixa, R$ 1 |
| 5 | `R/dados/05_serie_s3.R` | junta tudo em `DADOS/serie_s3/serie_s3.csv` e compara com o `banco_relatorio` | dependência acima de 100% para o script |

As decisões de cada fonte (conceito, filtros, perfil, âncora) estão em `FICHAS_EXTRACAO/`. Os municípios casam pelo código IBGE, via o ponte versionado `R/dados/ponte_municipios.tsv` (extraído de `~/dados_municipais/codigos.csv`) e os aliases conferidos de `R/dados/anp_nomes_alias.tsv`. Receita ausente ou implausível fica NA, nunca zero.

## Eleições e gasto em saúde (caps. 3, 4, 6 e 7)

As saídas ficam em `DADOS/objetos/`, fora do git; a ficha de cada fonte está em `FICHAS_EXTRACAO/`.

| script | o que faz |
|---|---|
| `R/dados/11_sistema_partidario_rj.R` | votos, cadeiras, índices do sistema partidário e participação nas eleições gerais do Rio de Janeiro, 1998–2026 |
| `R/dados/12_saude_impostos_siops.R` | despesa própria em saúde e parcela dos impostos na receita, por município |
| `R/dados/13_campos_2020.R` | candidatos, votos e tempo de televisão na eleição de prefeito de Campos dos Goytacazes, 2020 |
| `R/dados/14_base_2016_original.R` | situação do prefeito em 2016 e base dos modelos alternativos de reeleição do capítulo 5 |

## Fontes primárias

- **Royalties e participações especiais:** ANP (dados abertos) e Tesouro Nacional; agregação municipal no banco do projeto.
- **Finanças municipais:** FINBRA/SICONFI (Tesouro Nacional), 2004–2020.
- **Saúde:** DATASUS (SIH, SIM, SINASC), e-Gestor/CNES, PNI/SISVAN, IEPS.
- **Eleições:** TSE (candidatos, votos, comparecimento), 1998–2024.
- **Socioeconômicas:** PNUD Atlas do Desenvolvimento Humano 2010; IBGE (população).

## O que pode ser redistribuído

- **Pode:** os bancos agregados reconstruídos pelo projeto, os scripts, o manifesto e as tabelas derivadas.
- **Não redistribuir diretamente:** microdados de terceiros quando a licença de origem exigir obtenção na fonte (TSE, DATASUS, Tesouro). O leitor obtém os arquivos nas fontes públicas e roda os scripts de extração.
- **Estado atual:** o OSF do projeto (<https://osf.io/zjymd/>) mantém os PDFs e materiais de divulgação; o código, os scripts que reconstroem os bancos e o manifesto estão no GitHub (<https://github.com/moraespeixoto/petro-rendas-politica-local>). Os bancos reconstruídos não estão no repositório; a publicação do pacote completo de replicação é uma pendência declarada.

## Como reproduzir

1. Monte o acervo e crie os symlinks `dados/osf` e `dados/impactos` (ou ajuste os caminhos em `R/00_dados.R` quando ele existir).
2. `Rscript reconstrucao/construir_bancos_ausentes.R` e `construir_banco_modelo.R` para os bancos reconstruídos.
3. `quarto render`.
