# ibge_sidra.populacao_censos

## Conceito
Frase do livro (cap. 4): "gasto em saúde por habitante, com a população ancorada nos
Censos". Definição operacional: população residente enumerada pelos Censos Demográficos
de 2000, 2010 e 2022 (data de referência em 1º de agosto de 2000, 2010 e 2022), por
município. Nos anos entre os censos, a população é interpolada geometricamente entre os
dois censos vizinhos. A estimativa anual do IBGE (`populacao` do `banco_relatorio`) deixa
de ser o denominador. Ela é uma projeção da tendência 2000–2010, e o Censo 2022 mostrou
que errou mais nos municípios de dose alta.

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| Variável (D2C) | 93 População residente | filtra = 93 | é a população enumerada |
| Sexo (c2, tabela 202) | 0 Total; 4 Homens; 5 Mulheres | filtra = 0 | total |
| Situação do domicílio (c1, tabela 202) | 0 Total; 1 Urbana; 2 Rural | filtra = 0 | total |
| Ano (D3C) | 202: 1970–2010; 4709: 2022 | 1991, 2000 e 2010 (202); 2022 (4709) | 2000, 2010 e 2022 cercam a janela 2004–2020; 1991 (acrescentado em 15/12/2026) só entra na comparação do crescimento populacional antes da bonança, por área mínima comparável |
| Nível territorial | N6 município; N1 Brasil | N6 para o dado; N1 só para a âncora | |
| Valor (V) | inteiro; "-" (2000) ou "..." (1991) quando o município não existia | qualquer valor não numérico vira NA, nunca zero | 58 municípios sem valor em 2000 (instalados depois), 5 sem valor em 2010 (instalados em 2013) |

## Dicionário
- IBGE, SIDRA, tabela 202 ("População residente, por sexo e situação do domicílio"),
  metadados em `servicodados.ibge.gov.br/api/v3/agregados/202/metadados` (consultado em
  14/12/2026).
- IBGE, SIDRA, tabela 4709 ("População residente, Variação absoluta de população
  residente e Taxa de crescimento geométrico", Censo 2022), metadados em
  `servicodados.ibge.gov.br/api/v3/agregados/4709/metadados` (consultado em 14/12/2026).
- Dados por `apisidra.ibge.gov.br/values/t/<tabela>/n6/all/v/93/p/<anos>[/c2/0/c1/0]`.

## Perfil
Contagem por ano em `R/dados/saidas/populacao_censos_perfil.tsv` (gerado pelo script).
Na consulta de 14/12/2026: 5.507 municípios com valor em 2000 e 58 com "-"; 5.565 em
2010; 5.570 em 2022. O código de município é o IBGE-7 em todos os anos, o mesmo do
`banco_relatorio` e da série S3.

Decisões que o perfil pede:
- município sem Censo 2000 (instalado entre 2001 e 2010): nos anos 2004–2009, a
  população é extrapolada para trás com a taxa geométrica 2010–2022 e marcada
  `pop_extrapolada`;
- município sem Censo 2010 (os cinco instalados em 2013): fica sem população de censo
  antes de 2013 e sem dose (a dose exige 3 anos em 2009–2013), de modo que não entra no
  painel do cap. 4.

Censo 1991 (consulta de 15/12/2026): 4.491 municípios com valor e 1.074 com "...",
de um total de 5.565 linhas (a malha de 2010). Como os municípios instalados depois de
1991 saíram de outros, a população de 1991 só se compara por área mínima comparável
(AMC 1991–2010 do IPEA, Ehrl 2017), nunca por município: o município-mãe perde
população quando o filho se emancipa. A AMC soma os municípios; os cinco instalados em
2013 entram na AMC do município de origem (Mojuí dos Campos → Santarém; Balneário Rincão
→ Içara; Pescaria Brava → Laguna; Paraíso das Águas → Costa Rica; Pinto Bandeira →
Bento Gonçalves). Paraíso das Águas saiu de três municípios; a atribuição a Costa Rica é
aproximação declarada.

## Âncora
A soma dos municípios reproduz o total do Brasil publicado na mesma tabela (nível N1):
1991, 146.825.475; 2000, 169.799.170; 2010, 190.755.799; 2022, 203.080.756. Tolerância zero. A contagem de
municípios com valor também é trava: 4.491 (1991), 5.507, 5.565 e 5.570. A soma
por AMC reproduz o mesmo total N1 em 1991 e em 2022 (trava em `R/dados/09_crescimento_populacional.R`).
`ancora_script: R/dados/08_populacao_censos.R` (bloco "Âncora").
