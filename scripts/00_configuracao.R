# ============================================================
# Configurações gerais do projeto
#
# Este arquivo é carregado no início de todos os scripts.
# Ele reúne, em um só lugar:
# - o período de análise;
# - os caminhos das pastas;
# - o padrão visual das tabelas exportadas.
#
# Os scripts devem ser executados a partir da pasta raiz do projeto
# (abrindo o arquivo .Rproj no RStudio, isso acontece automaticamente).
# ============================================================

library(gt)

# Período de análise ####
# As bases baixadas dos portais (DataSUS, IBGE, INEP, Ipeadata e CadÚnico)
# vêm dos portais com anos fora do recorte. O filtro abaixo é o único ponto
# do projeto que define o período utilizado.
ANO_INICIAL <- 2013
ANO_FINAL   <- 2023
ANOS_ANALISE <- ANO_INICIAL:ANO_FINAL

# Pastas do projeto ####
DIR_BRUTOS         <- "dados/brutos"
DIR_INTERMEDIARIOS <- "dados/intermediarios"
DIR_PROCESSADOS    <- "dados/processados"
DIR_TABELAS        <- "outputs/tables"
DIR_FIGURAS        <- "outputs/figures"
DIR_DIAGNOSTICOS   <- "outputs/diagnostics"

for (pasta in c(DIR_PROCESSADOS, DIR_TABELAS, DIR_FIGURAS, DIR_DIAGNOSTICOS)) {
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
}

# Textos padrão das tabelas ####
FONTE_COMPLETA <- paste0(
  "Fonte: Elaboração própria, com base em dados do SIM/DataSUS, IBGE, Ipeadata, ",
  "MDS/SAGICAD, RAIS, MS e INEP, ", ANO_INICIAL, "–", ANO_FINAL, "."
)

# Rótulos das variáveis (mesmos nomes usados na monografia) ####
ROTULOS_VARIAVEIS <- c(
  "mortes_100milhab"    = "Taxa de homicídios (por 100 mil hab.)",
  "log_pib_real_pc"     = "Renda (log do PIB real per capita)",
  "tx_emprego_formal"   = "Emprego formal (%)",
  "tx_pop_caduni"       = "Proteção social (% da população no CadÚnico)",
  "reprv_tx_em"         = "Reprovação no ensino médio (%)",
  "aband_tx_em"         = "Abandono no ensino médio (%)",
  "jovens_15_24"        = "Composição demográfica (% de jovens de 15 a 24 anos)",
  "dummy_cidade_media"  = "Cidade média (100 a 300 mil hab.)",
  "dummy_cidade_grande" = "Cidade grande (300 mil hab. ou mais)"
)

# Variáveis utilizadas nos modelos ####
VARIAVEIS_MODELO <- c(
  "mortes_100milhab",
  "log_pib_real_pc",
  "tx_emprego_formal",
  "tx_pop_caduni",
  "reprv_tx_em",
  "aband_tx_em",
  "jovens_15_24"
)

# Porte populacional ####
# Classificação fixa ao longo do período, com base na população de 2013.
NIVEIS_FAIXA_POP <- c(
  "ate_50k"     = "Até 50 mil hab.",
  "50_100k"     = "50 a 100 mil hab.",
  "100_300k"    = "100 a 300 mil hab.",
  "300mil_mais" = "300 mil hab. ou mais"
)

classificar_porte <- function(painel) {
  painel %>%
    dplyr::filter(ano == ANO_INICIAL) %>%
    dplyr::distinct(id_municipio, .keep_all = TRUE) %>%
    dplyr::transmute(
      id_municipio,
      pop_2013 = pop_estimada,

      dummy_cidade_media = as.integer(pop_2013 >= 100000 & pop_2013 < 300000),
      dummy_cidade_grande = as.integer(pop_2013 >= 300000),

      faixa_pop = dplyr::case_when(
        pop_2013 < 50000 ~ "ate_50k",
        pop_2013 < 100000 ~ "50_100k",
        pop_2013 < 300000 ~ "100_300k",
        pop_2013 >= 300000 ~ "300mil_mais",
        TRUE ~ NA_character_
      )
    )
}

# Formatação numérica no padrão brasileiro (1.234,567) ####
formatar_br <- function(x, digitos = 3) {
  formatC(x, digits = digitos, format = "f", decimal.mark = ",", big.mark = ".")
}

# Padrão visual das tabelas ####
# Aplica o mesmo estilo a todas as tabelas: título numerado, subtítulo,
# fonte, notas, separador decimal brasileiro e linhas horizontais discretas.
tabela_padrao <- function(tabela_gt, titulo, subtitulo = NULL,
                          fonte = FONTE_COMPLETA, notas = NULL) {
  tabela_gt <- tabela_gt %>%
    tab_header(
      title = md(paste0("**", titulo, "**")),
      subtitle = subtitulo
    ) %>%
    tab_source_note(source_note = fonte)

  for (nota in notas) {
    tabela_gt <- tabela_gt %>% tab_source_note(source_note = paste("Nota:", nota))
  }

  tabela_gt %>%
    opt_table_font(font = c("Helvetica Neue", "Arial", "sans-serif")) %>%
    opt_align_table_header(align = "left") %>%
    tab_options(
      table.border.top.style = "solid",
      table.border.top.width = px(2),
      table.border.top.color = "#1f2937",
      table.border.bottom.style = "solid",
      table.border.bottom.width = px(2),
      table.border.bottom.color = "#1f2937",
      heading.title.font.size = px(17),
      heading.subtitle.font.size = px(13),
      heading.border.bottom.color = "#1f2937",
      column_labels.font.weight = "bold",
      column_labels.border.bottom.color = "#1f2937",
      column_labels.border.top.color = "#1f2937",
      row_group.font.weight = "bold",
      table_body.hlines.color = "#e5e7eb",
      table.font.size = px(14),
      source_notes.font.size = px(12),
      data_row.padding = px(5)
    )
}

salvar_tabela <- function(tabela_gt, nome_arquivo) {
  gtsave(tabela_gt, filename = file.path(DIR_TABELAS, nome_arquivo))
}
