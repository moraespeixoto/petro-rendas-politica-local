# br_me_siconfi.municipio_despesas_funcao

Base dos Dados, BigQuery. Lida por `R/dados/12_saude_impostos_siops.R`.

## Conceito
Frase do livro (cap. 4): "a despesa em atenção básica por habitante". Definição operacional: subfunção 10.301 da despesa por função,
estágio empenhado, municípios do Rio de Janeiro, 2013–2018. A função Saúde (10) é lida só como âncora do SIOPS.

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| `sigla_uf` | 27 | filtra = `RJ` | a figura é das mesorregiões fluminenses |
| `ano` | 1989–2024 | 2013–2018 na atenção básica; 2009–2018 na âncora | antes de 2013 a fonte (FINBRA) traz um estágio só |
| `id_conta_bd` | `3.10.000` Saúde; `3.10.301` Atenção Básica | filtra os dois | código harmonizado pela Base dos Dados; o rótulo `conta` não muda no período |
| `estagio` | Empenhadas; Liquidadas; Pagas; inscrição em restos a pagar processados e não processados (rótulo por extenso em 2017); vazio até 2012 | filtra = "Despesas Empenhadas" | é o estágio que o SIOPS reproduz |
| `portaria` | `10.301` a partir de 2013; `10301` em 2010–2012; vazio em 2009 | sem filtro | é a grafia do código; `id_conta_bd` já a harmoniza |

## Dicionário
Descrição das colunas em `INFORMATION_SCHEMA.COLUMN_FIELD_PATHS` da Base dos Dados e contagem de rótulos por ano, consultadas em 27/12/2026.
Função 10 e subfunção 301 seguem a Portaria MOG 42/1999.

## Perfil
Uma linha por município, ano, conta e estágio (conferido no script). No RJ, entre 85 (2014) e 92 (2017) municípios declararam por ano; a
atenção básica empenhada falta em 2 (2018) a 8 (2014) dos 92. Série em `R/dados/saidas/siops_perfil.tsv`.

## Âncora
A função Saúde da mesma tabela, no mesmo estágio, contra a despesa total do SIOPS, declarada em separado ao Ministério da Saúde: diferença
mediana abaixo de 1% de 2013 a 2018 (`R/dados/saidas/siops_ancora.tsv`). A subfunção 301 não tem outra fonte com a mesma definição no
arquivo do SIOPS, e a âncora vale para a declaração, e não para a repartição dela entre subfunções.
`ancora_script: R/dados/12_saude_impostos_siops.R`
