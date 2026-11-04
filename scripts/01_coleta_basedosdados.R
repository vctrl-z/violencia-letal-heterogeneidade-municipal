# ============================================================
# Coleta de dados via Base dos Dados
#
# Bases coletadas:
# - RAIS: vínculos formais ativos em 31/12
# - IBGE: população municipal
# - MS: População por faixa etária
#
# Recorte temporal: 2013 a 2023
# Recorte espacial: municípios da Região Nordeste
# Observação: as coletas foram realizadas sem o município de Fernando de Noronha.
#
# Painel esperado:
# 19.723 observações = 1.793 municípios x 11 anos
# ============================================================

library(basedosdados)
library(dplyr)
library(readr)

set_billing_id("projetotcc-497020")

# Vínculos ativos: RAIS ####
query_rais_ne <- "
SELECT
  ano,
  id_municipio,
  sigla_uf,
  COUNT(*) AS emprego_formal
FROM `basedosdados.br_me_rais.microdados_vinculos`
WHERE ano BETWEEN 2013 AND 2023
  AND sigla_uf IN ('MA', 'PI', 'CE', 'RN', 'PB', 'PE', 'AL', 'SE', 'BA')
  AND id_municipio != '2605459'
  AND vinculo_ativo_3112 = '1'
  AND id_municipio IS NOT NULL
GROUP BY ano, id_municipio, sigla_uf
ORDER BY id_municipio, ano
"
rais_ne_13_23 <- read_sql(query_rais_ne)

# Check-up inicial da extração
rais_ne_13_23 %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    emprego_min = min(emprego_formal, na.rm = TRUE),
    emprego_max = max(emprego_formal, na.rm = TRUE),
    na_emprego = sum(is.na(emprego_formal))
  )

rais_ne_13_23 %>%
  count(ano) %>%
  arrange(ano)

# Observação: 
# Em 2015, a RAIS retornou 1792 municípios. Isso indica que um município-ano
# não apareceu na base agregada, provavelmente por ausência de vínculos 
# formais ativos em 31/12. 


# Salvar em .CSV
write_csv(
  rais_ne_13_23,
  "01_dados_brutos/pop_ocupada_RAIS.csv"
)


# Estimativas populacionais: IBGE####
query_pop_ibge_ne <- "
SELECT
  ano,
  sigla_uf,
  id_municipio,
  populacao AS pop_estimada
FROM `basedosdados.br_ibge_populacao.municipio`
WHERE ano BETWEEN 2013 AND 2023
  AND sigla_uf IN ('MA', 'PI', 'CE', 'RN', 'PB', 'PE', 'AL', 'SE', 'BA')
  AND id_municipio != '2605459'
ORDER BY id_municipio, ano
"
pop_ibge_ne_13_23 <- read_sql(query_pop_ibge_ne)

# Check-up inicial da extração
pop_ibge_ne_13_23 %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    pop_min = min(pop_estimada, na.rm = TRUE),
    pop_max = max(pop_estimada, na.rm = TRUE),
    na_pop = sum(is.na(pop_estimada))
  )
pop_ibge_ne_13_23 %>%
  count(ano) %>%
  arrange(ano)
# Sem NA's em pop_estimada


# Salvar em CSV
write_csv(
  pop_ibge_ne_13_23,
  "01_dados_brutos/pop_estimada_IBGE.csv"
)


# Estimativas populacionais por idade:  Ministério da Saúde ####
query_pop_ms_ne <- "
SELECT
  ano,
  id_municipio,

  SUM(populacao) AS pop_total_ms,

  SUM(
    CASE
      WHEN grupo_idade IN ('15-19 anos', '20-24 anos') THEN populacao
      ELSE 0
    END
  ) AS pop_15_24

FROM `basedosdados.br_ms_populacao.municipio`
WHERE ano BETWEEN 2013 AND 2023
  AND SUBSTR(id_municipio, 1, 2) IN ('21', '22', '23', '24', '25', '26', '27', '28', '29')
  AND id_municipio != '2605459'
GROUP BY ano, id_municipio
ORDER BY id_municipio, ano
"
pop_ms_ne_13_23 <- read_sql(query_pop_ms_ne)

# Check-up inicial da extração
pop_ms_ne_13_23 %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    pop_total_min = min(pop_total_ms, na.rm = TRUE),
    pop_total_max = max(pop_total_ms, na.rm = TRUE),
    pop_15_24_min = min(pop_15_24, na.rm = TRUE),
    pop_15_24_max = max(pop_15_24, na.rm = TRUE),
    na_pop_total = sum(is.na(pop_total_ms)),
    na_pop_15_24 = sum(is.na(pop_15_24))
  )
pop_ms_ne_13_23 %>%
  count(ano) %>%
  arrange(ano)
# Sem NA em pop_total_ms e pop_15_24


write_csv(
  pop_ms_ne_13_23,
  "01_dados_brutos/pop_estimada_idade_MS.csv"
)
