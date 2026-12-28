# tse.eleicoes_gerais_rj

## Conceito
Frases do livro (cap. 7): "número efetivo de partidos", "volatilidade eleitoral", "fragmentação" e "desproporcionalidade" nas
eleições gerais do Estado do Rio de Janeiro; "comparecimento, votos brancos e votos nulos" por cargo e por município. Definição
operacional: 1º turno das eleições gerais ordinárias de 1998 a 2026, votação por partido (nominal mais legenda, só votos válidos)
para presidente, governador, senador, deputado federal e deputado estadual; cadeiras de deputado federal e estadual por partido;
comparecimento, brancos e nulos por município.

## Colunas de população
| tabela | coluna | códigos | decisão | por quê |
|---|---|---|---|---|
| todas | `suplementar` (de `CD_TIPO_ELEICAO`: 1 suplementar, 2 ordinária) | lógico | filtra = FALSE | não houve suplementar estadual no período; o filtro fica como trava |
| todas | `turno` | 1, 2 | filtra = 1; a abstenção de presidente e governador sai também no 2º (`rj_abstencao_turno.tsv`) | o 2º turno só tem dois candidatos |
| todas | `sg_uf` | RJ | filtra = RJ; a comparação entre assembleias (`rj_comparacao_uf.tsv`) usa as 27 unidades, com o cargo 8 (deputado distrital) no DF | recorte do capítulo; presidente é o voto dado no RJ |
| todas | `cd_cargo` | 1 presidente; 3 governador; 5 senador; 6 dep. federal; 7 dep. estadual | os cinco, em separado | as disputas têm regras diferentes |
| `voto_partido_municipio` | `votos_nominais_partido`, `votos_legenda` | votos válidos | soma os dois | voto de partido em lista aberta inclui a legenda; votos anulados ficam fora |
| `candidatura` | `eleito` (cinco rótulos de `DS_SIT_TOT_TURNO`, "MÉDIA" incluída) | lógico | filtra = TRUE e `voto_da_chave` | uma linha por eleito |
| `candidatura`, votos | `NR_PARTIDO` + data | ver `partido_numero` | identidade = linhagem do partido na data | sigla e número são reaproveitados |
| `detalhe_munzona` | `QT_TOTAL_VOTOS_NULOS` + anulados + sub judice | contagem | nulos = comparecimento × votos por eleitor − brancos − válidos | até 2018 a fonte não separa o nulo digitado do voto anulado pela Justiça; a soma é a única definição comparável desde 1998. O nulo digitado de 2022 e 2026 sai à parte |
| `detalhe_munzona` | Senado | 1 ou 2 votos por eleitor | denominador = comparecimento × 2 em 2002, 2010, 2018 e 2026 | nesses anos cada eleitor vota duas vezes |
| `comparecimento_municipio` | `linha_fantasma`, `exterior` | lógico | filtra = FALSE | não são município |

## Dicionário
Repositório canônico do TSE, `~/novissimos_dados_tse` (variável `TSE_DUCKDB`), `bancos/tse.duckdb`, base v2.11 (retotalizações do TSE até
08/12/2026). `ARMADILHAS_TSE.md` lido: §1 (eleitos), §5 (Senado), §9 e §10 (vagas e votos), §25 (2026) e §28 (retotalização). Fusões
e incorporações: `bancos/linhagem_partidaria/partidos.csv` (TSE). A cadeira é a do resultado final: quando o TSE retotaliza, a cadeira
passa a quem herdou, e o partido pode mudar em relação ao dia da eleição.

## Perfil
`R/dados/saidas/rj_perfil.tsv` (votos, partidos e municípios por ano e cargo). 91 municípios em 1998 e 92 desde 2002 (Mesquita, instalada em
2001). `QT_VOTOS_NULOS_TECNICOS` só existe em 2022 e 2026. Os maiores blocos de voto anulado são o do Senado em 2022 e o de governador em
2026.

## Âncora
1. Cadeiras: 70 na ALERJ e 46 na Câmara, em todas as eleições (tolerância zero).
2. Votos válidos somados por partido contra o total válido do detalhe da votação, por ano e cargo: tolerância de 0,2%.
3. Número efetivo de partidos, fragmentação e desproporcionalidade recalculados contra os do estudo original (`NEP.Rda`, `FRAG.Rda`,
   `Indice_D.Rda`), quando os arquivos existem na máquina; diferenças gravadas em `R/dados/saidas/rj_ancora_original.tsv`.
   Resultado: número efetivo, fragmentação e volatilidade de governador e senador idênticos aos do original; as diferenças ficam na ALERJ (número
   efetivo 0,4 maior em 2022, que era voto preliminar, e 0,05 menor em 2018) e na desproporcionalidade (0,6 ponto maior na Câmara em 2002 e
   até 0,2 nas demais), compatíveis com retotalização; volatilidade de deputado até 2,3 pontos menor em
   2010, porque aqui o voto do partido fundido vai para o resultante. A volatilidade de presidente do original (0 ou 50) era erro de cálculo.
4. Assembleias: 1.059 cadeiras em 27 unidades, em todas as eleições. O Maranhão de 2022 não tem voto proporcional por partido na fonte
   (`ARMADILHAS_TSE.md` §24) e fica fora da volatilidade de 2022 e 2026.
ancora_script: `R/dados/11_sistema_partidario_rj.R`.
