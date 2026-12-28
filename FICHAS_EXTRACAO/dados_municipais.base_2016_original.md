# dados_municipais.base_2016_original

Base de um município por linha para as três especificações da reeleição de 2016 refeitas do estudo original (cap. 5).
Montada por `R/dados/14_base_2016_original.R` com arquivos de `~/dados_municipais`, o cadastro de candidaturas de 2016 do TSE
(`~/novissimos_dados_tse/bancos/candidaturas/candidaturas_2016.rds`) e os bancos do repositório. A saúde vem do SIOPS (ficha
`siops.banco_saude.md`). Saídas, fora do git: `DADOS/objetos/c5_situacao_2016.tsv` e `DADOS/objetos/c5_base_2016_original.rds`.

## Conceito
Frase do livro: "os prefeitos que concorreram à reeleição em 2016". Definição operacional: municípios com `SIT_16` igual a 1
(reeleito) ou 2 (concorreu e perdeu) em `REELEICAO/bd_reeleicao.Rda`. A pessoa é o eleito de 2012 (`pref_eleitos.Rda`), ligado ao
cadastro de 2016 por município e CPF; o CPF não é gravado na saída.

## Colunas de população
| coluna | códigos (fonte) | decisão | por quê |
|---|---|---|---|
| `SIT_16` | 1 reeleito; 2 derrotado; 3 não tentou; 4 impedido; vazio (3 municípios) | figura das etapas: todos; modelos: 1 e 2 | o modelo é entre os que concorreram |
| `CD_CARGO` (TSE) | 11 = prefeito | filtra = 11 | a pergunta é sobre o prefeito |
| `suplementar` | FALSE 16.687 linhas; TRUE 587 | filtra = FALSE | a eleição é a ordinária de outubro de 2016 |
| `NR_TURNO` | 1 (16.573 linhas ordinárias) e 2 (114) | filtra = 1 | uma linha por candidatura; o cadastro repete quem foi ao segundo turno |
| `DS_GRAU_INSTRUCAO` | 7 níveis e "NÃO DIVULGÁVEL" (16) | superior = "SUPERIOR COMPLETO" | variável do estudo original |
| vínculo da RAIS | todos os vínculos do ano, ativos ou não em 31/12 | sem filtro | é a contagem do arquivo da equipe; ver Âncora |
| `metropolitana` | 1 (1.389 municípios); 0 (4.181) | sem filtro | controle |

## Dicionário
Rótulos gravados nos `.sav`, lidos em 27/12/2026: `PIB_PER_2016`, "Produto Interno Bruto per capita, a preços correntes (R$ 1,00) em
2016"; `DEF_Gasto.por.aluno.13` a `.16`, "Gasto dos MUNICIPIOS com educação ... por ALUNO MATRICULADO no Ensino Fundamental, Creches e
Pré-Escolas. DEFLACIONADO IPC-A 05/2019". RAIS: `vinculo_ativo_3112` da tabela `br_me_rais.microdados_vinculos` da Base dos Dados.
`bd_reeleicao.Rda` não traz dicionário; os códigos de `SIT_16` são os de `situacao_candidato` em `DADOS/banco_modelo.Rda`, e o
script `22_fig_recuperadas_cap5_cap8.R` confere que as duas colunas são idênticas nos municípios comuns. TSE: `ARMADILHAS_TSE.md`.

## Perfil
`SIT_16`: 1.251, 1.415, 1.563 e 1.338 municípios, mais 3 vazios (Brasília, Fernando de Noronha e um município sem informação).
Educação: de 246 (2016) a 665 (2015) ausentes por ano; a média exige os quatro anos. RAIS: 5.570 municípios em 2013 e em 2016.
Cinco pares município-CPF aparecem duas vezes e dois, três vezes no cadastro do primeiro turno; fica a primeira linha.

## Âncora
RAIS: a soma do arquivo é igual, vínculo a vínculo, à contagem da tabela oficial na Base dos Dados (consulta de 27/12/2026): 75.400.510
em 2013 e 67.144.598 em 2016. São todos os vínculos do ano; os ativos em 31 de dezembro eram 48.948.433 e 46.060.198.
PIB: a soma de PIB per capita vezes população fica a menos de 1% dos R$ 6.269.328.000 mil publicados pelo IBGE (SIDRA, tabela 5938,
Brasil, 2016). Eleição: a situação 1 ou 2 é conferida com a presença do prefeito no cadastro de candidaturas de 2016 (mais de 99%).
`ancora_script: R/dados/14_base_2016_original.R`
