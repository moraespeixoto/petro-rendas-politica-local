# br_me_siconfi.municipio_receitas_orcamentarias

## Conceito
Frase do livro (cap. 3 e glossário): petrodependência é "o percentual da receita
orçamentária total proveniente de royalties e participações especiais".
Definição operacional do denominador: **receita orçamentária líquida de deduções, exceto
intraorçamentárias**, por município e ano de exercício, 2005-2020:
receitas correntes + receitas de capital − deduções (de correntes e de capital).
Variante: **receita corrente líquida** (correntes − deduções).

Por que não a conta "Receitas Orçamentárias" da Base dos Dados: ela muda de conceito
duas vezes. Até 2012 (FINBRA) vem líquida de deduções e com as intraorçamentárias
dentro; de 2013 a 2018 vem bruta e com as intraorçamentárias; de 2019 em diante vem
bruta e sem elas. As intraorçamentárias (sobretudo contribuição patronal ao regime
próprio de previdência) são dupla contagem e pesam muito justamente nos municípios do
petróleo: na DCA, 16% da receita de Campos dos Goytacazes em 2016 (R$ 410 mi de
R$ 2,6 bi). Correntes + capital − deduções é o mesmo conceito em todos os anos.

## Colunas de população
| coluna | códigos (dicionário, ano) | decisão | por quê |
|---|---|---|---|
| ano | 1989-2024 | filtra 2005-2020 | janela do livro (ciclos 2005-2008 a 2017-2020) |
| estagio | "" (FINBRA, até 2012); "Receitas Realizadas", "Deduções da Receita" (2013); "Receitas Brutas Realizadas", "Deduções - FUNDEB", "Deduções - Transferências Constitucionais", "Outras Deduções da Receita" (2014+) | usa o campo original; bruta = "Receitas (Brutas) Realizadas"; dedução = todo estágio que começa por "Deduções" ou "Outras Deduções" | o estagio_bd da Base dos Dados rotula o FINBRA pré-2013 (líquido) como "Receitas Brutas Realizadas" e faria líquido passar por bruto |
| estagio_bd | harmonização da Base dos Dados | não usa | ver linha acima |
| conta_bd | "Receitas Correntes", "Receitas de Capital", "Deduções da Receita Corrente" (só FINBRA), "Receitas Orçamentárias" | usa correntes, capital e deduções; "Receitas Orçamentárias" só para medir as intraorçamentárias implícitas | ver Conceito |
| id_municipio | IBGE-7 | sem filtro; Cutias (1600212) sai no tratamento, não aqui | a extração entrega todos os municípios |
| sinal de `valor` nas deduções | 4.683 a 5.337 positivas e 193 a 504 negativas por ano, 2013-2020 | usa valor absoluto | convenção contábil varia entre municípios; com o sinal cru a receita líquida de quem lança negativo sobe cerca de 8% |

## Dicionário
- Base dos Dados, `br_me_siconfi.municipio_receitas_orcamentarias`, descrição das colunas
  (consultada em 13/12/2026).
- Tesouro Nacional, SICONFI, Declaração de Contas Anuais (DCA), Anexo I-C, API
  `apidatalake.tesouro.gov.br/ords/siconfi/tt/dca` (2013+), usada como âncora.
- Lei 4.320/1964 e Manual de Contabilidade Aplicada ao Setor Público (dedução da receita
  para formação do FUNDEB registrada como dedução a partir de 2013 no SICONFI).

## Perfil
Contagem por ano × estágio × conta em `R/dados/saidas/siconfi_perfil.tsv` (gerado pelo
script). O que mostrou:
- nenhuma linha duplicada por município × ano × estágio × conta em 2005-2019 (em 2020,
  pouquíssimos casos com 2 linhas, somados). O "2015 em dobro" do `banco_relatorio`
  não vem da fonte;
- intraorçamentárias implícitas em "Receitas Orçamentárias" (total menos correntes e
  capital): R$ 0,2 bi em 2005, R$ 13,0 bi em 2012, R$ 27,2 bi em 2018 e zero em 2019 e
  2020. É a segunda quebra da conta, invisível no total nacional;
- quebra em 2013 (FINBRA → SICONFI): sobre a conta orçamentária, a receita bruta
  mediana cresce 18,1% sobre 2012, e a líquida 5,7%, contra 11,8% em 2012 e 12,6% em
  2014. Usar a bruta em 2013+ produz o salto de 2013;
- deduções com sinal negativo em 193 a 504 municípios por ano (2013-2020): usa-se o
  valor absoluto;
- municípios sem estágio de dedução da receita corrente: 52 a 217 por ano em 2013-2020;
  tratados como já líquidos e marcados `deducao_ausente`;
- 32 município-ano com dedução igual ou maior que a receita bruta, e 6 sem receita
  corrente: viram NA (`declaracao_invalida`), nunca zero;
- 72 município-ano com receita líquida fora do intervalo de 1/10 a 10 vezes a mediana
  dos anos vizinhos do próprio município (t-2 a t+2, sem t, mínimo de 2 vizinhos):
  R$ 1,00 ou R$ 68 mil em municípios de R$ 20 a 70 mi (declaração truncada), R$ 1,4 bi
  num de R$ 14 mi (unidade trocada). Viram NA com a marca `receita_implausivel`. A
  mediana dos vizinhos foi escolhida porque a razão ao vizinho imediato marcava como
  baixos os anos ao lado de um pico;
- municípios sem receita no ano (FINBRA/SICONFI não declarado): 16 a 520 por ano;
  entre os que recebem renda de petróleo, até 112 (2008), somando R$ 4,4 bi em
  2005-2020, com Campos dos Goytacazes sem receita em 2007 e 2008 e Macaé em 2014.
  Ficam NA; o pareamento de anos é decisão do tratamento (`R/00_tratamento.R`);
- `ano` e contagens chegam como `integer64` no R: converter com bit64 antes de usar.

## Âncora
Número publicado pela própria fonte: a DCA Anexo I-C do SICONFI (API do Tesouro),
contas RO1 (receitas correntes) + RO2 (receitas de capital), estágio bruto e estágios
de dedução, para a amostra fixa do script (os 5 maiores recebedores de PE e 5
municípios sorteados com semente 20261213), em 2014, 2016 e 2019 (a API não tem DCA de
2013). Tolerância: R$ 1. Resultado em 13/12/2026: 29 de 30 pares com DCA disponível,
todos idênticos (`R/dados/saidas/siconfi_ancora.tsv`).
Limite: o FINBRA de 2005-2012 não tem API equivalente; a continuidade da série líquida
em 2012-2013 (perfil) é a conferência disponível.
ancora_script: R/dados/04_receita_siconfi.R
