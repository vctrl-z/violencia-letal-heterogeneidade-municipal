# ============================================================
# Diagnósticos principais e estatísticas descritivas
#
# Entradas: dados/processados/01_painel_modelo_ne_2013_2023.csv
# Saídas:
# - outputs/tables/tabela_2_estatistica_descritiva.html
# - outputs/tables/tabela_3_matriz_correlacao.html
# - outputs/figures/grafico_1_evolucao_homicidios_porte.png
# ============================================================

source("scripts/00_configuracao.R")

library(dplyr)
library(readr)
library(tidyr)
library(tibble)
library(ggplot2)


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

# Amostra final: 1.790 municípios e 19.669 observações
base_modelos %>%
  summarise(
    n_obs = n(),
    n_municipios = n_distinct(id_municipio)
  )


# Tabela II: Estatística descritiva ####
estatistica_descritiva <- base_modelos %>%
  select(all_of(VARIAVEIS_MODELO)) %>%
  pivot_longer(everything(), names_to = "variavel", values_to = "valor") %>%
  group_by(variavel) %>%
  summarise(
    Mínimo = min(valor),
    Q1 = quantile(valor, 0.25),
    Mediana = median(valor),
    Média = mean(valor),
    Q3 = quantile(valor, 0.75),
    Máximo = max(valor),
    `Desvio-padrão` = sd(valor),
    .groups = "drop"
  ) %>%
  mutate(
    variavel = factor(variavel, levels = VARIAVEIS_MODELO),
    Variável = ROTULOS_VARIAVEIS[as.character(variavel)]
  ) %>%
  arrange(variavel) %>%
  select(Variável, Mínimo:`Desvio-padrão`)

tabela_descritiva <- estatistica_descritiva %>%
  gt() %>%
  fmt_number(
    columns = -Variável,
    decimals = 2,
    dec_mark = ",",
    sep_mark = "."
  ) %>%
  cols_align(align = "center", columns = -Variável) %>%
  tabela_padrao(
    titulo = "Tabela II – Estatística descritiva das variáveis analisadas",
    subtitulo = paste0(
      "Municípios do Nordeste, ", ANO_INICIAL, " a ", ANO_FINAL,
      " (", formatar_br(nrow(base_modelos), 0), " observações município-ano)"
    ),
    notas = "Q1 e Q3 correspondem ao primeiro e ao terceiro quartis."
  )

salvar_tabela(tabela_descritiva, "tabela_2_estatistica_descritiva.html")


# Tabela III: Matriz de correlação de Pearson ####
regressores <- setdiff(VARIAVEIS_MODELO, "mortes_100milhab")

matriz_correlacao <- base_modelos %>%
  select(all_of(regressores)) %>%
  cor(method = "pearson")

rotulos_curtos <- c(
  "log_pib_real_pc"   = "Renda",
  "tx_emprego_formal" = "Emprego formal",
  "tx_pop_caduni"     = "Proteção social",
  "reprv_tx_em"       = "Reprovação EM",
  "aband_tx_em"       = "Abandono EM",
  "jovens_15_24"      = "Composição demográfica"
)

rownames(matriz_correlacao) <- rotulos_curtos[regressores]
colnames(matriz_correlacao) <- rotulos_curtos[regressores]
matriz_correlacao[upper.tri(matriz_correlacao)] <- NA

tabela_correlacao <- matriz_correlacao %>%
  as.data.frame() %>%
  rownames_to_column("Variável") %>%
  gt() %>%
  fmt_number(
    columns = -Variável,
    decimals = 3,
    dec_mark = ",",
    sep_mark = "."
  ) %>%
  sub_missing(columns = everything(), missing_text = "") %>%
  cols_align(align = "center", columns = -Variável) %>%
  tabela_padrao(
    titulo = "Tabela III – Matriz de correlação entre os regressores",
    subtitulo = "Coeficientes de correlação de Pearson",
    notas = paste(
      "Renda: log do PIB real per capita; Proteção social: % da população no CadÚnico;",
      "EM: ensino médio; Composição demográfica: % de jovens de 15 a 24 anos."
    )
  )

salvar_tabela(tabela_correlacao, "tabela_3_matriz_correlacao.html")


# Gráfico I: Evolução da taxa média de homicídios por porte populacional ####
evolucao_porte <- painel_modelo %>%
  left_join(classificar_porte(painel_modelo), by = "id_municipio") %>%
  group_by(ano, faixa_pop) %>%
  summarise(
    taxa_media = mean(mortes_100milhab, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    faixa_pop = factor(
      NIVEIS_FAIXA_POP[faixa_pop],
      levels = NIVEIS_FAIXA_POP
    )
  )

grafico_evolucao <- ggplot(
  evolucao_porte,
  aes(x = ano, y = taxa_media, color = faixa_pop)
) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = ANOS_ANALISE) +
  scale_y_continuous(
    labels = function(x) formatar_br(x, 0),
    limits = c(0, NA),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_color_manual(
    values = c("#9ca3af", "#60a5fa", "#dc2626", "#1e3a8a")
  ) +
  labs(
    title = "Evolução da taxa média de homicídios por porte populacional",
    subtitle = paste0(
      "Municípios do Nordeste brasileiro, ", ANO_INICIAL, "–", ANO_FINAL,
      " (homicídios por 100 mil habitantes)"
    ),
    x = NULL,
    y = NULL,
    color = "Porte em 2013",
    caption = "Fonte: Elaboração própria, com base em dados do SIM/DataSUS e IBGE."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.caption = element_text(color = "#6b7280", hjust = 0),
    plot.caption.position = "plot",
    legend.position = "top",
    legend.justification = "left",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )

ggsave(
  file.path(DIR_FIGURAS, "grafico_1_evolucao_homicidios_porte.png"),
  grafico_evolucao,
  width = 9,
  height = 5.5,
  dpi = 200,
  bg = "white"
)
