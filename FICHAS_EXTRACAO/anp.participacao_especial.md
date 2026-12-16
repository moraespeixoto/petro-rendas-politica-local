# anp.participacao_especial

## Conceito
Numerador da petrodependência, parte 2: **participação especial (PE) recebida pelo
município no ano-calendário de pagamento**, somando os pagamentos trimestrais, os
complementares e os de auditoria, 2005-2020, em R$ correntes. Convenção de ano: o ano
do crédito, não o da competência (o trimestre de produção). É a convenção do Anuário
da ANP, e a única que o reproduz (razão 1,0000 em 2010, 2011, 2013, 2017, 2018 e 2020
pelo ano de pagamento; pela competência, não fecha).

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| fonte por ano | tabelas de distribuição por pagamento (PDF/xls, 2005-2020) e Anuário (2008-2020) | 2005-2007: soma das tabelas de distribuição pela data de pagamento; 2008-2020: Anuário (tab. 2.18 ed. 2018 até 2017; tab. 2.20 ed. 2021 depois) | o Anuário inclui complementares e auditorias; as tabelas de 2008-2009 são PDFs-imagem, e as de 2012, 2015, 2016 e 2019 têm omissões medidas |
| data de pagamento | "crédito em", "data de pagamento", "creditada em" no cabeçalho | tabela sem data só é aceita de 2008 em diante (onde serve só à conferência) | sem data não há ano de pagamento |
| beneficiário | linhas município-UF e linha de total "Municípios" | só municípios; estados e União fora | o denominador é municipal |
| município (nome + UF) | grafia ANP | ponte + alias, como nos royalties | idem |

## Dicionário
- ANP, "Participação especial – distribuição aos beneficiários", tabelas por
  trimestre e pagamento (URLs e sha256 no manifesto `R/dados/anp_arquivos.tsv`).
- ANP, Anuário Estatístico 2018 (tab. 2.18) e 2021 (tab. 2.20), PE por município e ano,
  R$ mil. A edição 2018 mistura vírgula decimal e inteiros: parse condicional.

## Perfil
282 tabelas lidas, 22 usadas em 2005-2007, 12 sem data. 685 município-ano com PE
(54 municípios distintos), em `DADOS/serie_s3/pe_municipio_ano.csv` com a coluna
`fonte`. Omissões medidas nas tabelas: 2T2015 sem cerca de R$ 37 mi de SP; 3T2016 sem
cerca de R$ 1,4 mi; xls do 1T2019 com folhas duplicadas.

## Âncora
(A) cada tabela usada: soma municipal igual à linha "Municípios" até R$ 1.
(B) cruzada: nos anos em que as duas fontes fecham (2010, 2011, 2013, 2017, 2018,
2020), tabelas × Anuário por município-ano até R$ 50 mil e razão anual dentro de 0,1%
(medido: 0,99999974 a 1,00000034; `R/dados/saidas/pe_ancoras.tsv`).
(C) as edições 2018 e 2021 do Anuário concordam nos anos comuns até R$ 0,5 mil.
Trava adicional: PE anual negativa para o script.
ancora_script: R/dados/02_pe_anp.R
