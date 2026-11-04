# ============================================================
# Modelagem econométrica
# ============================================================

library(dplyr)
library(readr)
library(fixest)
library(modelsummary)

painel_modelo <- read_csv(
  "02_dados_tratados/01_painel_modelo_ne_2013_2023.csv",
  col_types = cols(
    id_municipio = col_character(),
    municipio = col_character(),
    sigla_uf = col_character()
  )
)

# Variáveis utilizadas nos modelos ####
variaveis_modelo <- c(
  "mortes_100milhab",
  "log_pib_real_pc",
  "tx_emprego_formal",
  "tx_pop_caduni",
  "jovens_15_24",
  "reprv_tx_em",
  "aband_tx_em"
)

# Base efetivamente utilizada nos modelos ####
base_modelos <- painel_modelo %>%
  filter(
    if_all(
      all_of(variaveis_modelo),
      ~ !is.na(.)
    )
  )

base_modelos %>%
  summarise(
    n_linhas = n(),
    n_municipios = n_distinct(id_municipio),
    ano_min = min(ano, na.rm = TRUE),
    ano_max = max(ano, na.rm = TRUE)
  )

# Criando filtros populacionais & dummies ####
faixa_pop_2013 <- painel_modelo %>%
  filter(ano == 2013) %>%
  distinct(id_municipio, .keep_all = TRUE) %>%
  transmute(
    id_municipio,
    pop_2013 = pop_estimada,
    
    dummy_cidade_media = as.integer(pop_2013 >= 100000 & pop_2013 < 300000),
    dummy_cidade_grande = as.integer(pop_2013 >= 300000),
    
    faixa_pop = case_when(
      pop_2013 < 50000 ~ "ate_50k",
      pop_2013 >= 50000 & pop_2013 < 100000 ~ "50_100k",
      pop_2013 >= 100000 & pop_2013 < 300000 ~ "100_300k",
      pop_2013 >= 300000 ~ "300mil_mais",
      TRUE ~ NA_character_
    )
  )

base_modelos <- base_modelos %>%
  left_join(
    faixa_pop_2013,
    by = "id_municipio"
  )

base_modelos %>%
  group_by(faixa_pop) %>%
  summarise(
    n_obs = n(),
    n_municipios = n_distinct(id_municipio),
    pop_2013_min = min(pop_2013, na.rm = TRUE),
    pop_2013_max = max(pop_2013, na.rm = TRUE),
    .groups = "drop"
  )


# Experiência 1: modelo geral e modelo com dummies de porte populacional ####
variaveis_base <- mortes_100milhab ~ 
  log_pib_real_pc + 
  tx_emprego_formal + 
  tx_pop_caduni +
  reprv_tx_em + 
  aband_tx_em +
  jovens_15_24 |
  sigla_uf + ano

mod1_geral <- feols(
  variaveis_base,
  data = base_modelos,
  vcov = ~id_municipio
)

mod1_dummies_portepop <- feols(
  mortes_100milhab ~ 
    log_pib_real_pc +
    tx_emprego_formal +
    tx_pop_caduni +
    reprv_tx_em +
    aband_tx_em +
    jovens_15_24 +
    dummy_cidade_media +
    dummy_cidade_grande |
    sigla_uf + ano,
  data = base_modelos,
  vcov = ~id_municipio
)


# Experiência 2: modelos por faixa, com cluster por município ####
mod2_ate_50k <- feols(
  variaveis_base,
  data = base_modelos %>% filter(faixa_pop == "ate_50k"),
  vcov = ~id_municipio
)

mod2_50_100k <- feols(
  variaveis_base,
  data = base_modelos %>% filter(faixa_pop == "50_100k"),
  vcov = ~id_municipio
)

mod2_100_300k <- feols(
  variaveis_base,
  data = base_modelos %>% filter(faixa_pop == "100_300k"),
  vcov = ~id_municipio
)

mod2_300mais <- feols(
  variaveis_base,
  data = base_modelos %>% filter(faixa_pop == "300mil_mais"),
  vcov = ~id_municipio
)

# Exportando os resultados ####
coef_map_modelos <- c(
  "log_pib_real_pc" = "Log do PIB real per capita",
  "tx_emprego_formal" = "Emprego formal (%)",
  "tx_pop_caduni" = "População no CadÚnico (%)",
  "reprv_tx_em" = "Reprovação no ensino médio (%)",
  "aband_tx_em" = "Abandono no ensino médio (%)",
  "jovens_15_24" = "Jovens de 15 a 24 anos (%)",
  "dummy_cidade_media" = "Cidade média",
  "dummy_cidade_grande" = "Cidade grande"
)

modelsummary(
  list(
    "Modelo geral" = mod1_geral,
    "Com dummies de porte" = mod1_dummies_portepop
  ),
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  statistic = "std.error",
  fmt = 3,
  coef_map = coef_map_modelos,
  gof_omit = "IC|Log|RMSE",
  notes = c(
    "Variável dependente: taxa de homicídios por 100 mil habitantes.",
    "Todos os modelos incluem efeitos fixos de UF e ano.",
    "Erros-padrão clusterizados por município entre parênteses.",
    "Categoria de referência das dummies: municípios com menos de 100 mil habitantes em 2013."
  ),
  output = "04_resultados/tabela_1_dummies_porte.html"
)


modelsummary(
  list(
    "Geral" = mod1_geral,
    "Até 50 mil" = mod2_ate_50k,
    "50 a 100 mil" = mod2_50_100k,
    "100 a 300 mil" = mod2_100_300k,
    "300 mil ou mais" = mod2_300mais
  ),
  stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
  statistic = "std.error",
  fmt = 3,
  coef_map = coef_map_modelos,
  gof_omit = "IC|Log|RMSE",
  notes = c(
    "Variável dependente: taxa de homicídios por 100 mil habitantes.",
    "Todos os modelos incluem efeitos fixos de UF e ano.",
    "Erros-padrão clusterizados por município entre parênteses.",
    "As faixas populacionais foram definidas com base na população municipal de 2013."
  ),
  output = "04_resultados/tabela_2_faixas_cluster_municipio.html"
)