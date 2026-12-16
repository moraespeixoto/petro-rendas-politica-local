# R/deflator_ipca.R
# Fatores de deflação do IPCA para jan/2023, por ano (preços de julho de cada ano).
# Gerados em 12/12/2026 com deflateBR::deflate(1, "07/AAAA", "01/2023", "ipca").
# Versionados para o render não depender da API do IPEA.
deflator_ipca <- tibble::tribble(
  ~ano, ~fator_ipca,
  2004, 2.821116,
  2005, 2.629997,
  2006, 2.528133,
  2007, 2.438169,
  2008, 2.298846,
  2009, 2.193522,
  2010, 2.092235,
  2011, 1.960627,
  2012, 1.868769,
  2013, 1.751491,
  2014, 1.644233,
  2015, 1.509933,
  2016, 1.387248,
  2017, 1.346862,
  2018, 1.290207,
  2019, 1.248190,
  2020, 1.222129
)
