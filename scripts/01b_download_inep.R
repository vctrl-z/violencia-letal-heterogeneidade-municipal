# ============================================================
# Download das Taxas de Rendimento Escolar por município [INEP]
#
# Baixa, do site oficial do INEP, os arquivos anuais com as taxas de
# aprovação, reprovação e abandono de todos os municípios do Brasil
# e salva a planilha de cada ano em dados/brutos/inep_educacao, com o
# nome padronizado tx_rend_municipios_<ano>.xlsx (ou .xls).
#
# Os arquivos somam cerca de 210 MB e, por isso, não ficam no
# repositório (ver .gitignore). Este script só precisa ser executado
# uma vez; anos já baixados são pulados.
#
# Página de origem:
# https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/indicadores-educacionais/taxas-de-rendimento-escolar
# ============================================================

source("scripts/00_configuracao.R")

DIR_INEP <- file.path(DIR_BRUTOS, "inep_educacao")
dir.create(DIR_INEP, showWarnings = FALSE, recursive = TRUE)

# O INEP mudou o padrão dos endereços ao longo dos anos
url_inep <- function(ano) {
  base <- "https://download.inep.gov.br/informacoes_estatisticas/indicadores_educacionais"
  arquivo <- dplyr::case_when(
    ano <= 2015 ~ paste0("taxa_rendimento/tx_rendimento_municipios_", ano, ".zip"),
    ano <= 2017 ~ paste0("TAXA_REND_", ano, "_MUNICIPIOS.zip"),
    ano == 2018 ~ paste0("TX_REND_MUNICIPIOS_", ano, ".zip"),
    TRUE        ~ paste0("tx_rend_municipios_", ano, ".zip")
  )
  paste(base, ano, arquivo, sep = "/")
}

# Arquivos grandes: amplia o tempo limite de download
options(timeout = max(900, getOption("timeout")))

for (ano in ANOS_ANALISE) {
  ja_baixado <- list.files(DIR_INEP, pattern = paste0("^tx_rend_municipios_", ano, "\\.xlsx?$"))

  if (length(ja_baixado) > 0) {
    message(ano, ": já existe, pulando.")
    next
  }

  message(ano, ": baixando ", url_inep(ano))
  arquivo_zip <- tempfile(fileext = ".zip")
  download.file(url_inep(ano), arquivo_zip, mode = "wb", quiet = TRUE)

  # Dentro do .zip há a mesma tabela em mais de um formato (.ods, .xlsx);
  # usamos a planilha Excel
  conteudo <- unzip(arquivo_zip, list = TRUE)$Name
  planilha <- conteudo[grepl("\\.xlsx?$", conteudo, ignore.case = TRUE)][1]

  if (is.na(planilha)) {
    stop("Nenhuma planilha Excel encontrada no arquivo de ", ano, ": ",
         paste(conteudo, collapse = ", "))
  }

  destino <- file.path(
    DIR_INEP,
    paste0("tx_rend_municipios_", ano, ".", tolower(tools::file_ext(planilha)))
  )

  pasta_temp <- tempfile()
  unzip(arquivo_zip, files = planilha, exdir = pasta_temp)
  file.copy(file.path(pasta_temp, planilha), destino)

  unlink(c(arquivo_zip, pasta_temp), recursive = TRUE)
  message(ano, ": salvo em ", destino)
}
