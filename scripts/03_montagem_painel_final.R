# ============================================================
# Montagem do painel final
#
# Entradas: bases tratadas em dados/processados
# Saídas:   painel completo, painel do modelo e relatório de valores ausentes
# ============================================================

source("scripts/00_configuracao.R")

library(dplyr)
library(readr)
library(tidyr)


# Importando as bases tratadas ####
ids_municipios_modelo <- read_csv(
  file.path(DIR_PROCESSADOS, "00_ids_municipios_modelo.csv"),
  col_types = cols(
    id_municipio = col_character(),
    municipio = col_character(),
    sigla_uf = col_character()
  )
)


homicidios_ne <- read_csv(
  file.path(DIR_PROCESSADOS, "homicidios_ne_2013_2023_tratado.csv"),
  col_types = cols(id_municipio = col_character())
)
pop_ibge_ne <- read_csv(
  file.path(DIR_PROCESSADOS, "pop_ibge_ne_2013_2023_tratado.csv"),
  col_types = cols(
    id_municipio = col_character(),
    id_municipio_7 = col_character()
  )
)
pop_ms_ne <- read_csv(
  file.path(DIR_PROCESSADOS, "pop_ms_idade_ne_2013_2023_tratado.csv"),
  col_types = cols(
    id_municipio = col_character(),
    id_municipio_7 = col_character()
  )
)
rais_ne <- read_csv(
  file.path(DIR_PROCESSADOS, "rais_ne_2013_2023_tratado.csv"),
  col_types = cols(
    id_municipio = col_character(),
    id_municipio_7 = col_character()
  )
)
educacao_ne <- read_csv(
  file.path(DIR_PROCESSADOS, "educacao_ne_2013_2023_tratado.csv"),
  col_types = cols(id_municipio = col_character())
)
pib_ne <- read_csv(
  file.path(DIR_PROCESSADOS, "pib_ne_2013_2023_tratado.csv"),
  col_types = cols(
    id_municipio = col_character(),
    id_municipio_7 = col_character()
  )
)
cad_total_ne <- read_csv(
  file.path(DIR_PROCESSADOS, "cadunico_total_ne_2013_2023_tratado.csv"),
  col_types = cols(id_municipio = col_character())
)


# Incorporando as variáveis numa única estrutura base ####
# Esqueleto município-ano
estrutura_base <- ids_municipios_modelo %>%
  crossing(ano = ANOS_ANALISE) %>%
  arrange(id_municipio, ano)

# Criando o painel completo: estrutura com variáveis brutas + finais
painel_completo <- estrutura_base %>%
  
  left_join(
    homicidios_ne %>%
      select(
        id_municipio, 
        ano, 
        mortes),
    by = c("id_municipio", "ano")
  ) %>%
  
  left_join(
    pop_ibge_ne %>%
      select(
        id_municipio, 
        ano, 
        pop_estimada),
    by = c("id_municipio", "ano")
  ) %>%
  
  left_join(
    pop_ms_ne %>%
      select(
        id_municipio,
        ano,
        pop_total_ms,
        pop_15_24
      ),
    by = c("id_municipio", "ano")
  ) %>%
  
  left_join(
    rais_ne %>%
      select(
        id_municipio, 
        ano, 
        emprego_formal),
    by = c("id_municipio", "ano")
  ) %>%
  
  left_join(
    educacao_ne %>%
      select(
        id_municipio, 
        ano, 
        reprv_tx_em, 
        aband_tx_em),
    by = c("id_municipio", "ano")
  ) %>%
  
  left_join(
    pib_ne %>%
      select(
        id_municipio,
        ano,
        pib_nominal_mil_reais,
        pib_nominal_reais,
        pib_percapita_nominal,
        pib_real_pc,
        log_pib_real_pc
      ),
    by = c("id_municipio", "ano")
  ) %>%
  
  left_join(
    cad_total_ne %>%
      select(
        id_municipio,
        ano,
        med_pop_caduni,
        n_meses_cadunico
      ),
    by = c("id_municipio", "ano")
  )


# Check-up do painel completo ####
painel_completo %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE)
  )

painel_completo %>%
  count(id_municipio, ano) %>%
  filter(n > 1)


# Incorporando as variáveis finais ao painel completo ####
painel_completo <- painel_completo %>%
  mutate(
    mortes_100milhab = (mortes / pop_estimada) * 100000,
    tx_emprego_formal = (emprego_formal / pop_estimada) * 100,
    tx_pop_caduni = (med_pop_caduni / pop_estimada) * 100,
    jovens_15_24 = (pop_15_24 / pop_total_ms) * 100
  ) %>%
  arrange(id_municipio, ano)


# Estrutura do painel modelo: base resumida para regressões e diagnósticos ####
painel_modelo <- painel_completo %>%
  select(
    id_municipio,
    municipio,
    sigla_uf,
    ano,
    
    # variável explicada
    mortes_100milhab,
    
    # variáveis explicativas
    log_pib_real_pc,
    tx_pop_caduni,
    tx_emprego_formal,
    reprv_tx_em,
    aband_tx_em,
    jovens_15_24,
    
    # variáveis auxiliares
    mortes,
    pop_estimada
    
  ) %>%
  arrange(id_municipio, ano)


# Check-up painel modelo ####
painel_modelo %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    na_mortes_100milhab = sum(is.na(mortes_100milhab)),
    na_log_pib_real_pc = sum(is.na(log_pib_real_pc)),
    na_tx_pop_caduni = sum(is.na(tx_pop_caduni)),
    na_tx_emprego_formal = sum(is.na(tx_emprego_formal)),
    na_jovens_15_24 = sum(is.na(jovens_15_24)),
    na_reprov = sum(is.na(reprv_tx_em)),
    na_aband = sum(is.na(aband_tx_em))
  )


# Compilação de observações com valores ausentes ####
variaveis_modelo <- c(
  "mortes_100milhab",
  "log_pib_real_pc",
  "tx_pop_caduni",
  "tx_emprego_formal",
  "jovens_15_24",
  "reprv_tx_em",
  "aband_tx_em"
)

observacoes_com_na <- painel_modelo %>%
  select(
    id_municipio,
    municipio,
    sigla_uf,
    ano,
    all_of(variaveis_modelo)
  ) %>%
  pivot_longer(
    cols = all_of(variaveis_modelo),
    names_to = "variavel",
    values_to = "valor"
  ) %>%
  filter(is.na(valor)) %>%
  select(
    id_municipio,
    municipio,
    sigla_uf,
    ano,
    variavel
  ) %>%
  arrange(sigla_uf, municipio, ano, variavel)


observacoes_com_na_resumo <- observacoes_com_na %>%
  group_by(id_municipio, municipio, sigla_uf, ano) %>%
  summarise(
    variaveis_com_na = paste(sort(unique(variavel)), collapse = ", "),
    .groups = "drop"
  ) %>%
  arrange(sigla_uf, municipio, ano)

# 52 observações ausentes para as variáveis abandono e reprovação do ensino médio
# 2 observações ausentes para a variável emprego formal


# Exportação dos painéis de dados ####
write_csv(
  painel_modelo,
  file.path(DIR_PROCESSADOS, "01_painel_modelo_ne_2013_2023.csv")
)

write_csv(
  painel_completo,
  file.path(DIR_PROCESSADOS, "02_painel_completo_ne_2013_2023.csv")
)

write_csv(
  observacoes_com_na,
  file.path(DIR_DIAGNOSTICOS, "observacoes_com_na_painel_modelo.csv")
)
write_csv(
  observacoes_com_na_resumo,
  file.path(DIR_DIAGNOSTICOS, "observacoes_com_na_resumo_painel_modelo.csv")
)


