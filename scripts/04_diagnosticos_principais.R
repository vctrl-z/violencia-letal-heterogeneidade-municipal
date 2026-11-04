# ============================================================
# Diagnósticos principais e estatísticas descritivas
# ============================================================

library(dplyr)
library(readr)
library(stargazer)
library(corrplot)
library(gt)
library(tibble)


painel_modelo <- read_csv(
  "02_dados_tratados/01_painel_modelo_ne_2013_2023.csv",
  col_types = cols(
    id_municipio = col_character(),
    municipio = col_character(),
    sigla_uf = col_character()
  )
)


# Base efetivamente utilizada nos modelos ####
variaveis_modelo <- c(
  "mortes_100milhab",
  "log_pib_real_pc",
  "tx_emprego_formal",
  "tx_pop_caduni",
  "jovens_15_24",
  "reprv_tx_em",
  "aband_tx_em"
)

base_modelos <- painel_modelo %>%
  filter(
    if_all(
      all_of(variaveis_modelo),
      ~ !is.na(.)
    )
  )

# Tratamento final das observações removidas do modelo ####
observacoes_removidas <- painel_modelo %>%
  anti_join(
    base_modelos %>% select(id_municipio, ano),
    by = c("id_municipio", "ano")
  ) %>%
  arrange(sigla_uf, municipio, ano)

municipios_totalmente_removidos <- painel_modelo %>%
  distinct(id_municipio, municipio, sigla_uf) %>%
  anti_join(
    base_modelos %>% distinct(id_municipio),
    by = "id_municipio"
  ) %>%
  arrange(sigla_uf, municipio)

resumo_obs_por_municipio <- painel_modelo %>%
  count(id_municipio, municipio, sigla_uf, name = "n_obs_painel") %>%
  left_join(
    base_modelos %>%
      count(id_municipio, name = "n_obs_modelo"),
    by = "id_municipio"
  ) %>%
  mutate(
    n_obs_modelo = if_else(is.na(n_obs_modelo), 0L, n_obs_modelo),
    n_obs_removidas = n_obs_painel - n_obs_modelo,
    status = case_when(
      n_obs_modelo == 0 ~ "removido_totalmente",
      n_obs_removidas > 0 ~ "perda_parcial",
      TRUE ~ "mantido_completo"
    )
  ) %>%
  arrange(desc(n_obs_removidas), sigla_uf, municipio)

resumo_obs_por_municipio %>%
  filter(status != "mantido_completo")


# Estatística descritiva ####
df_estatistica_d <- base_modelos %>%
  select(
    mortes_100milhab,
    log_pib_real_pc,
    tx_emprego_formal,
    tx_pop_caduni,
    reprv_tx_em,
    aband_tx_em,
    jovens_15_24
  ) %>%
  as.data.frame()

stargazer(
  df_estatistica_d, 
  type = "html",
  out = "04_resultados/tabela_3_estatistica_descritiva.html",
  title = "Estatística descritiva das variáveis analisadas: 2013 a 2023",
  covariate.labels = c(
    "Taxa de homicídios por 100 mil habitantes", 
    "Log do PIB real per capita", 
    "Emprego formal (%)",
    "População no CadÚnico (%)", 
    "Reprovação no ensino médio (%)", 
    "Abandono no ensino médio (%)",
    "Jovens de 15 a 24 anos (%)"
  ),
  summary = TRUE,
  summary.stat = c("min", "p25", "median", "mean", "p75", "max", "sd"),
  digits = 2,
  decimal.mark = ",", 
  digit.separator = "."
)


# Matriz de correlação de Pearson ####
vars_correlacao <- c(
  "log_pib_real_pc" = "Log PIB real pc",
  "tx_emprego_formal" = "Emprego formal (%)",
  "tx_pop_caduni" = "CadÚnico (%)",
  "reprv_tx_em" = "Reprovação EM (%)",
  "aband_tx_em" = "Abandono EM (%)",
  "jovens_15_24" = "Jovens 15-24 (%)"
)

matriz_correlacao <- base_modelos %>%
  select(all_of(names(vars_correlacao))) %>%
  cor(
    use = "complete.obs",
    method = "pearson"
  )

rownames(matriz_correlacao) <- unname(vars_correlacao)
colnames(matriz_correlacao) <- unname(vars_correlacao)

matriz_correlacao_lower <- matriz_correlacao
matriz_correlacao_lower[upper.tri(matriz_correlacao_lower)] <- NA

# Transformando em tabela
tabela_correlacao <- matriz_correlacao_lower %>%
  as.data.frame() %>%
  rownames_to_column("Variável")

# Exportando em HTML
tabela_correlacao %>%
  gt() %>%
  tab_header(
    title = "Matriz de correlação de Pearson das variáveis explicativas"
  ) %>%
  fmt_number(
    columns = -Variável,
    decimals = 3,
    dec_mark = ",",
    sep_mark = "."
  ) %>%
  sub_missing(
    columns = everything(),
    missing_text = ""
  ) %>%
  cols_align(
    align = "center",
    columns = -Variável
  ) %>%
  cols_align(
    align = "left",
    columns = Variável
  ) %>%
  gtsave(
    filename = "04_resultados/tabela_4_matriz_correlacao_pearson.html"
  )


