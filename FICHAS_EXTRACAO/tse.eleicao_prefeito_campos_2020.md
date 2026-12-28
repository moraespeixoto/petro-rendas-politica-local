# tse.eleicao_prefeito_campos_2020

Banco canônico do TSE (`~/novissimos_dados_tse/bancos/tse.duckdb`), tabelas `voto_candidato_municipio`, `candidatura` e `detalhe_munzona`.
Lido por `R/dados/13_campos_2020.R`.

## Conceito
Frase do livro (cap. 6): "os candidatos a prefeito de Campos dos Goytacazes em 2020, com votos e tempo de TV". Definição operacional: votos
nominais de cada candidatura a prefeito nos dois turnos da eleição ordinária de 2020 e parcela nos votos válidos do turno; comparecimento e
aptos do município em cada turno.

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| `cod_tse` | 58190 = Campos dos Goytacazes (IBGE 3301009) | filtra | o caso estudado |
| `ano` | 2020 | filtra | a eleição estudada |
| `cd_cargo` | 11 prefeito | filtra = 11 | não inclui vice nem vereador |
| `turno` | 1, 2 | os dois, em separado | cada turno tem o seu denominador |
| `suplementar` / `cd_tipo_eleicao` | 1 suplementar; 2 ordinária | filtra = ordinária | não houve suplementar em 2020 |
| `linha_fantasma`, `voto_transito` | lógico | filtra = FALSE | marcação do repositório |
| `DS_SITUACAO_CANDIDATURA` | APTO; INAPTO | filtra = APTO | sai o registro do PSDB substituído antes da eleição, que repete o número 45 |
| `QT_TOTAL_VOTOS_ANULADOS` | votos dados a candidatura e anulados na totalização | entram na tabela, fora dos válidos | os 1.267 votos de Jonathan Paes (PMB) foram anulados; o banco do TSE não os atribui a candidato, e o nome vem do banco do estudo original |

## Dicionário
`ARMADILHAS_TSE.md` do repositório canônico, §6 (suplementares) e §17 (chave de município), e leiaute das tabelas do banco.

## Perfil
Onze candidaturas aptas no 1º turno, dez delas com votos válidos, e duas no 2º, sem repetição (conferido no script).

## Âncora
A soma dos votos dos dez candidatos com voto válido tem de ser igual ao total de votos válidos do detalhe da apuração (246.808 no 1º turno; 231.268 no 2º),
arquivo separado do TSE, e os votos do 1º turno têm de repetir os do banco do estudo original (`HGPE/dt_campos.Rda`), e os votos anulados do detalhe têm de ser iguais aos do décimo primeiro candidato. Tolerância zero.
`ancora_script: R/dados/13_campos_2020.R`
