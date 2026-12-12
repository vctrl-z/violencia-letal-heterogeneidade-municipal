# Taxas de Rendimento Escolar por município (INEP)

As planilhas anuais do INEP (2013 a 2023) cobrem todos os municípios do Brasil
e somam cerca de 210 MB, por isso não ficam no repositório.

Para baixá-las do site oficial do INEP, execute a partir da pasta raiz do projeto:

```r
source("scripts/01b_download_inep.R")
```

Os arquivos são salvos aqui como `tx_rend_municipios_<ano>.xlsx`. O script
`02_tratamentos_dados_brutos.R` lê esses arquivos e gera a base tratada
`dados/processados/educacao_ne_2013_2023_tratado.csv`, com as taxas de
reprovação e abandono do ensino médio dos municípios do Nordeste.

Fonte: https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/indicadores-educacionais/taxas-de-rendimento-escolar
