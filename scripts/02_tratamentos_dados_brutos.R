# ============================================================
# Tratamento das bases brutas do TCC
# ============================================================

library(dplyr)
library(readr)
library(readxl)
library(janitor)
library(stringr)
library(tidyr)

# Importação dos arquivos Excel: Deflator, PIB, Homicídios, Educação ####
deflator_raw <- read_excel(
  "01_dados_brutos/fator_deflação_pib_IPEADATA.xlsx",
  sheet = "Deflator"
) %>%
  clean_names()


homicidios_raw <- read_excel(
  "01_dados_brutos/homicidios_ne_DATASUS.xlsx",
  sheet = "REGIÃO NORDESTE"
) %>%
  clean_names()


educacao_raw <- read_excel(
  "01_dados_brutos/indicadores_educacionais_INEP.xlsx",
  sheet = "Indicadores educacionais"
) %>%
  clean_names()


pib_raw <- read_excel(
  "01_dados_brutos/pib_municipal_IBGE.xlsx",
  sheet = "Tabela",
  skip = 4,
  col_names = c("id_municipio_7", "municipio_uf", paste0("x", 2012:2023))
) %>%
  clean_names()


# Importação dos arquivos CSV: População, CadÚnico, Emprego ####
pop_ibge_raw <- read_csv(
  "01_dados_brutos/pop_estimada_IBGE.csv",
  show_col_types = FALSE,
  col_types = cols(
    id_municipio = col_character()
  )
) %>%
  clean_names()


pop_ms_raw <- read_csv(
  "01_dados_brutos/pop_estimada_idade_MS.csv",
  show_col_types = FALSE,
  col_types = cols(
    id_municipio = col_character()
  )
) %>%
  clean_names()


cad_total_raw <- read_csv(
  "01_dados_brutos/pop_cad_unico_total_MDS.csv",
  locale = locale(encoding = "Latin1"),
  show_col_types = FALSE,
  col_types = cols(.default = col_character())
) %>%
  clean_names()


rais_raw <- read_csv(
  "01_dados_brutos/pop_ocupada_RAIS.csv",
  show_col_types = FALSE,
  col_types = cols(
    id_municipio = col_character(),
    sigla_uf = col_character(),
    ano = col_integer(),
    emprego_formal = col_double()
  )
) %>%
  clean_names()


# Tratamento 1: Homicídios [DATASUS] ####
# Criando a tabela de UF's para padronização do painel
tabela_ufs <- tibble(
  uf_codigo = c("21", "22", "23", "24", "25", "26", "27", "28", "29"),
  sigla_uf = c("MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA")
)


homicidios_ne <- homicidios_raw %>%
  select(-sigla_uf, -total, -x2012) %>%
  pivot_longer(
    cols = starts_with("x"),
    names_to = "ano",
    values_to = "mortes"
  ) %>%
  mutate(
    ano = as.integer(str_remove(ano, "x")),
    id_municipio = as.character(cod_mun),
    id_municipio = str_extract(id_municipio, "\\d+"),
    id_municipio = str_pad(id_municipio, width = 6, side = "left", pad = "0"),
    uf_codigo = substr(id_municipio, 1, 2),
    mortes = as.numeric(mortes)
  ) %>%
  filter(ano >= 2013, ano <= 2023) %>%
  left_join(tabela_ufs, by = "uf_codigo") %>%
  select(
    id_municipio,
    municipio,
    sigla_uf,
    ano,
    mortes
  ) %>%
  arrange(id_municipio, ano)


# Check-up
homicidios_ne %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    mortes_min = min(mortes, na.rm = TRUE),
    mortes_max = max(mortes, na.rm = TRUE),
    na_mortes = sum(is.na(mortes)),
    na_uf = sum(is.na(sigla_uf))
  )
homicidios_ne %>%
  count(ano) %>%
  arrange(ano)


# Salvar .CSV
write_csv(
  homicidios_ne,
  "02_dados_tratados/homicidios_ne_2013_2023_tratado.csv"
)


# Extraindo as ID's dos municípios para padronizar o painel 
ids_municipios_modelo <- homicidios_ne %>%
  distinct(id_municipio, municipio, sigla_uf) %>%
  arrange(id_municipio)

write_csv(
  ids_municipios_modelo,
  "02_dados_tratados/ids_municipios_modelo.csv"
)


# Tratamento 2: População estimada [IBGE] ####
pop_ibge_ne <- pop_ibge_raw %>%
  mutate(
    ano = as.integer(ano),
    id_municipio_7 = as.character(id_municipio),
    id_municipio = substr(id_municipio_7, 1, 6),
    sigla_uf = as.character(sigla_uf),
    pop_estimada = as.numeric(pop_estimada)
  ) %>%
  filter(ano >= 2013, ano <= 2023) %>%
  semi_join(
    ids_municipios_modelo,
    by = "id_municipio"
  ) %>%
  select(
    id_municipio,
    id_municipio_7,
    sigla_uf,
    ano,
    pop_estimada
  ) %>%
  arrange(id_municipio, ano)

# Check-up
pop_ibge_ne %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    pop_min = min(pop_estimada, na.rm = TRUE),
    pop_max = max(pop_estimada, na.rm = TRUE),
    na_pop = sum(is.na(pop_estimada))
  )
pop_ibge_ne %>%
  count(ano) %>%
  arrange(ano)


# Salvar .CSV
write_csv(
  pop_ibge_ne,
  "02_dados_tratados/pop_ibge_ne_2013_2023_tratado.csv"
)


# Tratamento 3: População por idade [Ministério da Saúde] ####
pop_ms_ne <- pop_ms_raw %>%
  mutate(
    ano = as.integer(ano),
    id_municipio_7 = as.character(id_municipio),
    id_municipio = substr(id_municipio_7, 1, 6),
    
    pop_total_ms = as.numeric(pop_total_ms),
    pop_15_24 = as.numeric(pop_15_24)
  ) %>%
  filter(ano >= 2013, ano <= 2023) %>%
  semi_join(
    ids_municipios_modelo,
    by = "id_municipio"
  ) %>%
  select(
    id_municipio,
    id_municipio_7,
    ano,
    pop_total_ms,
    pop_15_24
  ) %>%
  arrange(id_municipio, ano)

# Check-up
pop_ms_ne %>%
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
pop_ms_ne %>%
  count(ano) %>%
  arrange(ano)


# Salvar .CSV
write_csv(
  pop_ms_ne,
  "02_dados_tratados/pop_ms_idade_ne_2013_2023_tratado.csv"
)


# Tratamento 4: Emprego formal [RAIS] ####
rais_ne <- rais_raw %>%
  mutate(
    ano = as.integer(ano),
    id_municipio_7 = as.character(id_municipio),
    id_municipio = substr(id_municipio_7, 1, 6),
    sigla_uf = as.character(sigla_uf),
    emprego_formal = as.numeric(emprego_formal)
  ) %>%
  filter(ano >= 2013, ano <= 2023) %>%
  semi_join(
    ids_municipios_modelo,
    by = "id_municipio"
  ) %>%
  select(
    id_municipio,
    id_municipio_7,
    sigla_uf,
    ano,
    emprego_formal
  ) %>%
  complete(
    nesting(id_municipio, id_municipio_7, sigla_uf),
    ano = 2013:2023
  ) %>%
  # Tratamento de observação anômala do ano 2013 para o município Boa Nova/BA (id_municipio = 290370)
  mutate(
    emprego_formal = ifelse(
      id_municipio == "290370" & ano == 2013,
      NA_real_,
      emprego_formal
    )
  ) %>%
  arrange(id_municipio, ano)

# Check-up básico
rais_ne %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    emprego_min = min(emprego_formal, na.rm = TRUE),
    emprego_max = max(emprego_formal, na.rm = TRUE),
    na_emprego = sum(is.na(emprego_formal))
  )
rais_ne %>%
  count(ano) %>%
  arrange(ano)

rais_ne %>%
  filter(is.na(emprego_formal))
# Observação sobre valores ausentes na RAIS:
# Após o balanceamento do painel, foram identificadas duas observações sem valor válido
# para emprego formal:
#
# 1) Marajá do Sena/MA (id_municipio = 210635), ano de 2015:
#    o município-ano não apareceu na extração agregada da RAIS. 
#    A observação foi mantida como NA, sem imputação de valor zero.
#
# 2) Boa Nova/BA (id_municipio = 290370), ano de 2013:
#    foi identificado valor anômalo de emprego formal, incompatível com a série histórica
#    do município. Optou-se por tratar a observação como NA.
#
# Essas observações serão excluídas automaticamente das estimações ao utilizar apenas
# casos completos na base dos modelos.

# Salvar .CSV
write_csv(
  rais_ne,
  "02_dados_tratados/rais_ne_2013_2023_tratado.csv"
)


# Tratamento 5: Indicadores educacionais [INEP] ####
# Função para tratamento de valores decimais
parse_num <- function(x) {
  x_chr <- as.character(x)
  x_chr <- str_squish(x_chr)
  x_chr <- str_replace_all(x_chr, "%", "")
  x_chr <- na_if(x_chr, "")
  x_chr <- na_if(x_chr, "-")
  x_chr <- na_if(x_chr, "NA")
  
  tem_virgula <- str_detect(x_chr, ",")
  
  x_chr[tem_virgula] <- x_chr[tem_virgula] %>%
    str_replace_all("\\.", "") %>%
    str_replace(",", ".")
  
  as.numeric(x_chr)
}

educacao_ne <- educacao_raw %>%
  mutate(
    ano = as.integer(ano),
    
    cod_limpo = str_extract(as.character(codigo_do_municipio), "\\d+"),
    
    id_municipio = if_else(
      nchar(cod_limpo) >= 7,
      substr(cod_limpo, 1, 6),
      str_pad(cod_limpo, width = 6, side = "left", pad = "0")
    ),
    
    municipio = nome_do_municipio,
    reprv_tx_em = parse_num(total_reprovacao_no_ens_medio),
    aband_tx_em = parse_num(total_abandono_no_ens_medio)
  ) %>%
  filter(ano >= 2013, ano <= 2023) %>%
  semi_join(
    ids_municipios_modelo,
    by = "id_municipio"
  ) %>%
  select(
    id_municipio,
    municipio,
    ano,
    reprv_tx_em,
    aband_tx_em
  ) %>%
  arrange(id_municipio, ano)

# Check-up básico
educacao_ne %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    reprov_min = min(reprv_tx_em, na.rm = TRUE),
    reprov_max = max(reprv_tx_em, na.rm = TRUE),
    aband_min = min(aband_tx_em, na.rm = TRUE),
    aband_max = max(aband_tx_em, na.rm = TRUE),
    na_reprov = sum(is.na(reprv_tx_em)),
    na_aband = sum(is.na(aband_tx_em))
  )
educacao_ne %>%
  count(ano) %>%
  arrange(ano)
# Observação:
# A base de indicadores educacionais apresenta valores ausentes em alguns
# municípios. Esses casos foram mantidos como NA.
# Nas estimações, as observações com NA serão excluídas ao utilizar apenas
# casos completos na base dos modelos.

# Salvar .CSV
write_csv(
  educacao_ne,
  "02_dados_tratados/educacao_ne_2013_2023_tratado.csv"
)


# Tratamento 6: PIB e Deflator do PIB [IBGE] ####
deflator_ne <- deflator_raw %>%
  transmute(
    ano = as.integer(ano),
    fator_deflator = as.numeric(fator_deflator)
  ) %>%
  filter(ano >= 2013, ano <= 2023)


pib_ne <- pib_raw %>%
  mutate(
    id_municipio_7 = str_extract(as.character(id_municipio_7), "\\d+")
  ) %>%
  filter(
    str_detect(id_municipio_7, "^\\d{7}$")
  ) %>%
  pivot_longer(
    cols = starts_with("x"),
    names_to = "ano",
    values_to = "pib_nominal_mil_reais"
  ) %>%
  mutate(
    ano = as.integer(str_remove(ano, "x")),
    id_municipio = substr(id_municipio_7, 1, 6),
    pib_nominal_mil_reais = as.numeric(pib_nominal_mil_reais)
  ) %>%
  filter(ano >= 2013, ano <= 2023) %>%
  semi_join(
    ids_municipios_modelo,
    by = "id_municipio"
  ) %>%
  left_join(
    pop_ibge_ne %>%
      select(id_municipio, ano, pop_estimada),
    by = c("id_municipio", "ano")
  ) %>%
  left_join(
    deflator_ne,
    by = "ano"
  ) %>%
  mutate(
    pib_nominal_reais = pib_nominal_mil_reais * 1000,
    pib_percapita_nominal = pib_nominal_reais / pop_estimada,
    pib_real_pc = pib_percapita_nominal * fator_deflator,
    log_pib_real_pc = ifelse(
      pib_real_pc > 0,
      log(pib_real_pc),
      NA_real_
    )
  ) %>%
  select(
    id_municipio,
    id_municipio_7,
    ano,
    pib_nominal_mil_reais,
    pib_nominal_reais,
    pop_estimada,
    fator_deflator,
    pib_percapita_nominal,
    pib_real_pc,
    log_pib_real_pc
  ) %>%
  arrange(id_municipio, ano)

# Check-up básico
pib_ne %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    na_pib = sum(is.na(pib_nominal_mil_reais)),
    na_pop = sum(is.na(pop_estimada)),
    na_deflator = sum(is.na(fator_deflator)),
    na_log = sum(is.na(log_pib_real_pc)),
    pib_real_min = min(pib_real_pc, na.rm = TRUE),
    pib_real_max = max(pib_real_pc, na.rm = TRUE)
  )
pib_ne %>%
  count(ano) %>%
  arrange(ano)
pib_ne %>%
  count(id_municipio, ano) %>%
  filter(n > 1)

# Salvar .CSV
write_csv(
  pib_ne,
  "02_dados_tratados/pib_ne_2013_2023_tratado.csv"
)


# Tratamento 7: População cadastrada no CadÚnico [MDS] ####
cad_total_mensal_ne <- cad_total_raw %>%
  transmute(
    id_municipio = str_extract(as.character(codigo), "\\d+"),
    id_municipio = str_pad(id_municipio, width = 6, side = "left", pad = "0"),
    
    municipio = unidade_territorial,
    sigla_uf = uf,
    referencia = as.character(referencia),
    
    mes = as.integer(str_sub(referencia, 1, 2)),
    ano = as.integer(str_sub(referencia, 4, 7)),
    
    pop_cadunico = parse_number(
      numero_total_de_pessoas_cadastradas_no_cadastro_unico,
      locale = locale(decimal_mark = ",", grouping_mark = ".")
    )
  ) %>%
  filter(ano >= 2013, ano <= 2023) %>%
  semi_join(
    ids_municipios_modelo,
    by = "id_municipio"
  ) %>%
  arrange(id_municipio, ano, mes)

# Unificando a base mensal em uma base anual
cad_total_ne <- cad_total_mensal_ne %>%
  group_by(id_municipio, municipio, sigla_uf, ano) %>%
  summarise(
    med_pop_caduni = mean(pop_cadunico, na.rm = TRUE),
    n_meses_cadunico = n_distinct(mes),
    .groups = "drop"
  ) %>%
  arrange(id_municipio, ano)

# Check-up da base anual
cad_total_ne %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE),
    cad_min = min(med_pop_caduni, na.rm = TRUE),
    cad_max = max(med_pop_caduni, na.rm = TRUE),
    na_med_caduni = sum(is.na(med_pop_caduni))
  )

cad_total_ne %>%
  count(ano) %>%
  arrange(ano)

cad_total_ne %>%
  count(n_meses_cadunico)

# Salvar .CSV
write_csv(
  cad_total_ne,
  "02_dados_tratados/cadunico_total_ne_2013_2023_tratado.csv"
)
