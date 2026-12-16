# br_ms_sih.aihs_reduzidas e br_ms_sim.municipio_causa (CSAP)

## Conceito
Frase do livro (cap. 4): "internações por Condições Sensíveis à Atenção Primária (CSAP)"
e "óbitos por CSAP", por 100 mil habitantes, município de residência e ano.
Definição operacional: AIH do SIH-SUS (todas as aprovadas no ano de processamento) cujo
diagnóstico principal está na Lista Brasileira de ICSAP; óbito do SIM cuja causa básica
está na mesma lista. Contagem por município de **residência**. O denominador não vem
daqui: é a população dos Censos interpolada (`ibge_sidra.populacao_censos`).

Substitui os RDS `sih_hosp_csap_municipio_ano` e `sim_mortalidade_csap_municipio_ano`,
emprestados de outro projeto, que começam em 2012 por escolha de extração. A
Base dos Dados tem o SIH desde 2009 e o SIM desde 1996; a série do livro passa a
começar em 2009 nas duas fontes.

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| ano (SIH) | ano de processamento da AIH, 2009-2026 | filtra 2009-2020 | janela do cap. 4; 2009 é o primeiro ano da tabela |
| tipo_aih (SIH) | 1 = AIH normal; 5 = longa permanência (continuação) | sem filtro (1 e 5) | é o que os arquivos RD do FTP contêm e o que a série emprestada contava; o tipo 5 é 1,4% a 3,3% das AIH e cai ao longo da série (perfil) |
| id_municipio_paciente (SIH) | IBGE-6 de residência | só códigos da ponte de 5.570 municípios | residência, como no SIM; nenhum nulo no perfil |
| cid_principal_subcategoria / cid_principal_categoria (SIH) | CID-10; uma das duas vem preenchida (cerca de 10% só com a categoria de 3 caracteres) | usa a subcategoria e, na falta, a categoria | sem isso 10% das AIH ficariam sem diagnóstico; os códigos de 4 caracteres da lista não casam com a categoria sozinha, perda pequena e igual entre doses |
| id_municipio (SIM) | IBGE-7 de residência; nulo se ignorado | descarta o nulo | o óbito sem residência não tem município |
| causa_basica (SIM) | CID-10 com 4 caracteres | lista ICSAP por prefixo | definição da lista |
| ano (SIM) | 1996-2026 | filtra 2009-2020 | mesma janela do SIH |

## Dicionário
- Base dos Dados, descrição das colunas de `br_ms_sih.aihs_reduzidas` e
  `br_ms_sim.municipio_causa` (consultada em 15/12/2026).
- Lista Brasileira de Internações por Condições Sensíveis à Atenção Primária, Portaria
  SAS/MS nº 221, de 17/04/2008. A lista de prefixos CID-10 é a do script
  `SCRIPTS/databases/sih_hosp_csap.R` do projeto `ideologia_hesitacao_vacinal`
  (a mesma que gerou os RDS emprestados), copiada sem alteração para
  `R/dados/10_csap_bd.R`.

## Perfil
`R/dados/saidas/sih_aih_perfil.tsv`: AIH por ano × tipo, com contagem de residência e
diagnóstico ausentes. Mostrou: a tabela começa em 2009; nenhuma AIH sem residência;
cerca de 10% sem subcategoria (só categoria); 2020 tem 1,5 milhão de AIH a menos que
2019 (pandemia).

## Âncora
A série emprestada foi montada pelos arquivos brutos do FTP do DATASUS (RD e DO), um
caminho independente da Base dos Dados. Nos anos comuns (2012-2020), o total nacional de
internações e de óbitos por CSAP extraído aqui tem de ficar a menos de 2% do total da
série do FTP, ano a ano; a trava (`stop()`) está em `R/dados/10_csap_bd.R`
(`ancora_script: R/dados/10_csap_bd.R`). A diferença medida fica em
`R/dados/saidas/csap_ancora.tsv`.
