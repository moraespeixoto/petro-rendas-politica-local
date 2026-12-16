# anp.royalties_beneficiarios

## Conceito
Numerador da petrodependência, parte 1: **royalties de petróleo e gás natural
recebidos pelo município no ano-calendário**, soma dos 12 meses de crédito
(Lei 7.990/1989 + Lei 9.478/1997), 2005-2020, em R$ correntes.
Fonte: tabelas anuais da ANP `royalties-tabelas-jan-dez-AAAA.xlsx` (manifesto com
URL e sha256 em `R/dados/anp_arquivos.tsv`; arquivos em `DADOS/anp/royalties/`, fora
do git; baixados por `R/dados/01_baixar_anp.R`, que para se o sha256 divergir).

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| bloco da planilha | "MUNICÍPIOS" (beneficiários) e "Depósitos judiciais" | usa só o primeiro bloco, do cabeçalho "MUNICÍPIOS" à primeira linha "TOTAL MUNICÍPIOS"/"TOTAL" | depósito judicial não é receita do município no ano |
| folha | 2005-2017: folha única; 2018+: "TOTAL" (concessão + partilha) | usa "TOTAL" de 2018 em diante | partilha também é royalty pago ao município |
| colunas por mês | Lei 7.990, Lei 9.478, "Total - MÊS" (ou "Concessão Total") | usa só as colunas de total, `^(Concess[aã]o )?Total` | somar as leis e o total contaria duas vezes |
| município (nome + UF) | grafia ANP, cerca de 5.570 linhas com zero explícito | casa pela chave nome-UF no ponte `R/dados/ponte_municipios.tsv`; grafias divergentes no `R/dados/anp_nomes_alias.tsv`, conferidas contra o nome IBGE | a ANP não publica código IBGE; join por nome só com ponte auditado |

## Dicionário
- ANP, "Royalties – tabelas de distribuição aos beneficiários", jan-dez de cada ano,
  2005-2020 (URLs no manifesto).
- ANP, Anuário Estatístico, tabela 2.17 (ed. 2018, 2008-2017) e 2.19 (ed. 2021, 2011-2020):
  royalties distribuídos aos municípios por UF, em R$ mil.

## Perfil
Uma linha por município em todos os anos; 88.736 município-ano gravados em
`DADOS/serie_s3/royalties_municipio_ano.csv` (com `meses_com_valor`). Seis grafias
ANP precisaram de alias (Parati, Trajano de Morais, Embu, Moji das Cruzes, Queluzita,
"Satntoantonio dos Lopes"). Nenhuma linha com valor ficou sem código.

## Âncora
(A) interna: a soma municipal de cada mês reproduz a linha de total do bloco, até R$ 10.
(B) externa: soma por UF-ano contra o Anuário (ed. 2018 até 2017; ed. 2021 depois),
tolerância 0,1% por UF; 351 UF-ano conferidos (`R/dados/saidas/royalties_ancoras.tsv`).
Oito divergências acima da tolerância estão registradas uma a uma em
`R/dados/royalties_ancora_excecoes.tsv` (a maior, SE 2016, R$ 5,6 mi); o script para se
surgir divergência nova, se o valor de uma registrada mudar mais de R$ 1 mil ou se
uma registrada sumir. A tabela antiga dez-2016 e a jan-dez vigente são idênticas
município a município: a diferença está no Anuário. Razão nacional contra o Anuário
entre 0,9999998 e 1,0026.
ancora_script: R/dados/03_royalties_anp.R
