# ============================================================
# Modelagem econométrica
#
# Entradas: dados/processados/01_painel_modelo_ne_2013_2023.csv
# Saídas:
# - outputs/tables/tabela_1_composicao_modelos.html
# - outputs/tables/tabela_4_modelos_dummies_porte.html
# - outputs/tables/tabela_5_modelos_faixas_populacionais.html
#
# Todos os modelos: MQO com efeitos fixos de UF e ano e erros-padrão
# clusterizados por município (pacote fixest).
# ============================================================

source("scripts/00_configuracao.R")

library(dplyr)
library(readr)
library(fixest)
library(modelsummary)

painel_modelo <- read_csv(
  file.path(DIR_PROCESSADOS, "01_painel_modelo_ne_2013_2023.csv"),
  col_types = cols(
    id_municipio = col_character(),
    municipio = col_character(),
    sigla_uf = col_character()
  )
)

# Base efetivamente utilizada nos modelos ####
base_modelos <- painel_modelo %>%
  filter(
    if_all(
      all_of(VARIAVEIS_MODELO),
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

# Porte populacional (2013) e dummies ####
base_modelos <- base_modelos %>%
  left_join(
    classificar_porte(painel_modelo),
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


# Tabela I: Composição dos modelos estimados ####
amostra_modelo <- function(dados) {
  tibble::tibble(
    municipios = n_distinct(dados$id_municipio),
    observacoes = nrow(dados)
  )
}

composicao_modelos <- bind_rows(
  tibble::tibble(Modelo = "(1)", Especificação = "Geral") %>%
    bind_cols(amostra_modelo(base_modelos)),
  tibble::tibble(Modelo = "(2)", Especificação = "Dummies de porte populacional") %>%
    bind_cols(amostra_modelo(base_modelos)),
  tibble::tibble(
    Modelo = c("(3a)", "(3b)", "(3c)", "(3d)"),
    Especificação = NIVEIS_FAIXA_POP
  ) %>%
    bind_cols(
      bind_rows(lapply(
        names(NIVEIS_FAIXA_POP),
        function(faixa) amostra_modelo(filter(base_modelos, faixa_pop == faixa))
      ))
    )
)

tabela_composicao <- composicao_modelos %>%
  gt() %>%
  cols_label(
    municipios = "Municípios (n)",
    observacoes = "Observações (N)"
  ) %>%
  fmt_number(
    columns = c(municipios, observacoes),
    decimals = 0,
    sep_mark = "."
  ) %>%
  cols_align(align = "center", columns = c(Modelo, municipios, observacoes)) %>%
  tab_row_group(label = "Estimações por faixa populacional", rows = 3:6) %>%
  tab_row_group(label = "Amostra completa", rows = 1:2) %>%
  tabela_padrao(
    titulo = "Tabela I – Composição dos modelos estimados",
    subtitulo = "Porte populacional definido com base na população municipal de 2013",
    notas = "Categoria de referência das dummies do Modelo (2): municípios com menos de 100 mil habitantes."
  )

salvar_tabela(tabela_composicao, "tabela_1_composicao_modelos.html")


# Tabelas de regressão: padrão comum ####
coef_map_modelos <- c(
  "log_pib_real_pc"     = "Renda",
  "tx_emprego_formal"   = "Emprego formal",
  "tx_pop_caduni"       = "Proteção social",
  "reprv_tx_em"         = "Reprovação EM",
  "aband_tx_em"         = "Abandono EM",
  "jovens_15_24"        = "Composição demográfica",
  "dummy_cidade_media"  = "Cidade média (dummy)",
  "dummy_cidade_grande" = "Cidade grande (dummy)"
)

gof_map_modelos <- list(
  list(raw = "nobs",      clean = "Observações", fmt = function(x) formatar_br(x, 0)),
  list(raw = "r.squared", clean = "R²",          fmt = formatar_br),
  list(raw = "r2.within", clean = "Within R²",   fmt = formatar_br)
)

notas_regressao <- c(
  "Todos os modelos incluem efeitos fixos de UF e ano.",
  "Erros-padrão robustos clusterizados por município entre parênteses.",
  "*** significante a 1%; ** significante a 5%; * significante a 10%."
)

tabela_regressao <- function(modelos, titulo, subtitulo, notas_extras = NULL) {
  tabela <- modelsummary(
    modelos,
    output = "gt",
    stars = c("*" = 0.10, "**" = 0.05, "***" = 0.01),
    statistic = "({std.error})",
    fmt = formatar_br,
    coef_map = coef_map_modelos,
    gof_map = gof_map_modelos,
    notes = NULL
  ) %>%
    # remove a legenda automática de estrelas (em inglês); ela é substituída
    # pela nota em português definida em notas_regressao
    rm_source_notes()

  # linha separando os coeficientes das estatísticas de ajuste
  linha_observacoes <- which(tabela[["_data"]][[1]] == "Observações")

  tabela %>%
    tabela_padrao(
      titulo = titulo,
      subtitulo = subtitulo,
      notas = c(notas_regressao, notas_extras)
    ) %>%
    tab_options(table_body.hlines.style = "none") %>%
    tab_style(
      style = cell_borders(sides = "top", color = "#1f2937", weight = px(1)),
      locations = cells_body(rows = linha_observacoes)
    )
}

# Tabela IV: Modelos (1) e (2) ####
tabela_dummies <- tabela_regressao(
  list(
    "(1) Geral" = mod1_geral,
    "(2) Com dummies de porte" = mod1_dummies_portepop
  ),
  titulo = "Tabela IV – Estimações com variáveis dummy de porte populacional",
  subtitulo = "Variável dependente: taxa de homicídios por 100 mil habitantes",
  notas_extras = "Categoria de referência das dummies: municípios com menos de 100 mil habitantes em 2013."
)

salvar_tabela(tabela_dummies, "tabela_4_modelos_dummies_porte.html")

# Tabela V: Modelo (1) e estimações por faixa populacional ####
tabela_faixas <- tabela_regressao(
  list(
    "(1) Geral" = mod1_geral,
    "(3a) Até 50 mil" = mod2_ate_50k,
    "(3b) 50 a 100 mil" = mod2_50_100k,
    "(3c) 100 a 300 mil" = mod2_100_300k,
    "(3d) 300 mil ou mais" = mod2_300mais
  ),
  titulo = "Tabela V – Estimações por estrato de faixas populacionais",
  subtitulo = "Variável dependente: taxa de homicídios por 100 mil habitantes",
  notas_extras = "Faixas definidas com base na população municipal de 2013."
)

salvar_tabela(tabela_faixas, "tabela_5_modelos_faixas_populacionais.html")
