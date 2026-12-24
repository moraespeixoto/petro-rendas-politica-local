# tse.nep_96_24

## Conceito
Frase do livro (cap. de impactos políticos): "número efetivo de partidos na disputa para vereador e para prefeito". Definição
operacional: 1/Σp² sobre a votação por partido no município, no 1º turno de cada eleição municipal ordinária de 2000 a 2024, RJ.

## Colunas de população
| coluna | códigos | decisão | por quê |
|---|---|---|---|
| `NR_TURNO` | 1, 2 | filtra = 1 | o 2º turno só tem dois candidatos |
| `DS_ELEICAO` | texto; "suplementar" em 13 linhas do RJ | exclui | repetem município × ano; a base não traz `CD_TIPO_ELEICAO`, e a trava de unicidade acusa o que o texto deixar passar |
| `CD_CARGO` | 11 prefeito; 13 vereador | as duas, em separado | as disputas têm regras diferentes |
| `COD_UF` | 33 = RJ | filtra = 33 | recorte do capítulo |
| `ANO_ELEICAO` | 2000–2024 | todas | em 2004 faltam dois municípios |

## Dicionário
Base derivada pela equipe em `dados/impactos/nep_96_24.Rda` (maio de 2025), sem dicionário próprio. Rótulos do leiaute do TSE.

## Perfil
RJ, por ano: 92 municípios por cargo (90 para vereador em 2004); 2º turno e suplementares só para prefeito.

## Âncora
NEP de 2024 recalculado dos votos nominais em `resultados_finais_2024_rj.Rda`: para prefeito, diferença mediana de 0,0001 e máxima de 1,0
em um município com candidatura anulada; para vereador, correlação de 0,999 e diferença mediana de 0,45, porque o recálculo não tem o voto
de legenda. As eleições anteriores não foram recalculadas. Trava de unicidade em `R/figuras/19_nep_serie.R`; ancora_script: conferência
manual de 23/12/2026, sem trava automática.
