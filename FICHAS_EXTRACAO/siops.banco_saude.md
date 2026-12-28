# siops.banco_saude

Arquivo `~/dados_municipais/SAUDE/BANCO_SAUDE.sav` (indicadores municipais do SIOPS reunidos pela equipe em SPSS, 5.570 linhas).
Lido por `R/dados/12_saude_impostos_siops.R`.

## Conceito
Frases do livro (cap. 4): "a despesa em saúde com recursos próprios dos municípios fluminenses", "a parcela da despesa em saúde
gasta com pessoal" e "a parcela dos impostos na receita dos municípios". Definição operacional: indicadores 2.9 (despesa total),
2.8 (despesa com recursos próprios), 2.2, 2.3, 2.4 e 2.5 (parcelas de pessoal, medicamentos, serviços de terceiros de pessoa
jurídica e investimentos) e 1.1 (impostos na receita total, excluídas as deduções) do SIOPS. As parcelas são declaradas pelo
município e não somam 100%; o resto é mostrado como "outros gastos".

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| `IBGE7` | código do município, 7 dígitos | todas as 5.570 linhas; casadas com `codigos.csv` | chave única, sem casamento por nome |
| `UF` / `sigla_uf` | 27 | `RJ` nas despesas; sem filtro nos impostos | o texto fala dos municípios fluminenses e dos brasileiros |
| ano (no nome da coluna) | 2002 a 2019 | 2009–2018 nas despesas; 2006–2019 nos impostos | anos do estudo original, estendidos até o fim do arquivo |
| valor igual a zero no indicador 1.1 | declaração em branco | vira ausente (0 a 16 municípios por ano) | nenhum município passa um ano sem ISS e IPTU |
| soma das parcelas acima de 100% | declaração incoerente | parcelas do ano viram ausentes | nenhum caso no RJ |

## Dicionário
Rótulos gravados no próprio `.sav` (lidos com `attr(x, "label")` em 27/12/2026), com o número do indicador no SIOPS. O rótulo de 2.8
diz "despesas pagas com recursos próprios" e o de 2.9, "despesas totais com saúde"; nenhum dos dois informa o estágio da despesa. A
comparação com o SICONFI mostra que a despesa total é a empenhada (ver Âncora).

## Perfil
`R/dados/saidas/siops_perfil.tsv`. Os 92 municípios do RJ têm despesa total e própria nos dez anos. No indicador de impostos, os
ausentes vão de 2 (2018) a 124 (2012), com 65 em 2016; os zeros, de 0 a 16.

## Âncora
Despesa total do SIOPS contra a função Saúde declarada ao Tesouro (FINBRA até 2012, SICONFI de 2013 em diante, estágio empenhado),
nos municípios do RJ presentes nas duas fontes. De 2013 em diante a diferença mediana fica abaixo de 1% e a da soma vai de 2,9% a
5,0% (2014); de 2009 a 2012 a soma do SIOPS fica de 0,5% a 3,0% abaixo. O excesso de 2013 a 2018 vem sobretudo da cidade do Rio de
Janeiro (R$ 259 a 319 milhões por ano) e de Niterói (cerca de R$ 200 milhões em 2014 e 2015). Tolerância: 5% na mediana e 6% na
soma, a segunda fixada depois de visto o valor de 2014. Tabela em `R/dados/saidas/siops_ancora.tsv`.
`ancora_script: R/dados/12_saude_impostos_siops.R`
