# tse.comparecimento_municipio

## Conceito
Frase do livro (cap. 4): "o eleitorado dos municípios de dose alta continuou a crescer
depois do choque". Definição operacional: eleitores aptos do município no 1º turno de
cada eleição ordinária de 2004 a 2024, no cargo de referência do ano (prefeito nas
municipais, governador nas gerais), como sinal bienal da população adulta entre os
censos. Não é a população: exclui menores de 16 anos, inclui quem mantém o título no
município sem morar nele, e cai com o cancelamento de títulos na revisão biométrica.

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| `cd_tipo_eleicao` | 1 suplementar; 2 ordinária (leiaute TSE; ARMADILHAS_TSE.md §6) | filtra = 2 | a suplementar repete o par (ano, município) |
| `turno` | 1, 2 | filtra = 1 | o 2º turno só cobre parte dos municípios |
| `cd_cargo` | 11 prefeito; 3 governador | 11 em ano municipal, 3 em ano geral | um cargo por ano evita multiplicar linhas (§16.7); aptos não variam entre cargos |
| `exterior` | lógico | filtra = FALSE | não é município |
| `linha_fantasma` | lógico (marcação do repositório) | filtra = FALSE | linha sem eleição real |
| `ano` | 1998–2026 | 2004–2024 | o último lote de municípios novos foi instalado em 2001; antes de 2004 o município-mãe perde eleitores na emancipação |

## Dicionário
Repositório canônico do TSE (cópia local em `~/novissimos_dados_tse`),
`bancos/detalhe_munzona/comparecimento_municipio_1998_2026.rds`, construído do
`detalhe_votacao_munzona` do TSE. ARMADILHAS_TSE.md lido: §6 (suplementares), §16
(perfil do eleitorado e universo), §17 (chave de município). Ponte TSE → IBGE-7 pelo
`~/dados_municipais/codigos.csv` (`id_municipio_tse`, com zeros à esquerda nos dois
lados).

## Perfil
Linhas por ano depois dos filtros (consulta de 15/12/2026): 5.560 (2004) a 5.570
(2018); 3 linhas sem casamento na ponte em toda a série. O DF só aparece nos anos
gerais. Saída do perfil em `R/dados/saidas/eleitorado_perfil.tsv` (gerado pelo script).

## Âncora
Soma dos aptos do 1º turno das ordinárias no Brasil, por ano, contra o total publicado
nas estatísticas do TSE reproduzido no ARMADILHAS_TSE.md §16.5 (2024: 155.912.680 nos
municípios). Tolerância zero em 2024. Trava em `R/dados/09_crescimento_populacional.R`.
