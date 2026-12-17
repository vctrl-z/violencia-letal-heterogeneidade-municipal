# Violência letal e heterogeneidade municipal

**Uma análise dos fatores associados aos homicídios nos municípios do Nordeste brasileiro entre 2013 e 2023**

Trabalho de Conclusão de Curso em Ciências Econômicas (UFRPE, 2026), aprovado com nota máxima em julho de 2026.
Este repositório reúne todo o pipeline do estudo: a coleta dos dados, o tratamento, a montagem do painel, a estatística descritiva e a modelagem econométrica, todos em R.

[Monografia completa (PDF)](docs/Monografia%20-%20Luiz%20Victor%20Nunes.pdf)

![Evolução da taxa média de homicídios por porte populacional](outputs/figures/grafico_1_evolucao_homicidios_porte.png)

---

## Pergunta de pesquisa

Quais fatores econômicos, educacionais, demográficos e de proteção social estão associados às taxas de homicídio nos municípios nordestinos? **Essas relações são as mesmas em municípios pequenos, médios e grandes?**

## Principais resultados

- **Renda e emprego formal** têm associação **positiva** com os homicídios. Esse resultado vai contra a expectativa mais tradicional da economia do crime: maior dinamismo econômico, sozinho, não basta para reduzir a violência.
- **Reprovação e abandono no ensino médio** e a **proporção de jovens de 15 a 24 anos** também têm associação positiva com a violência letal.
- **A cobertura do CadÚnico** tem associação **negativa**: municípios com maior proporção da população cadastrada registram menos homicídios.
- **O porte populacional importa.** Mesmo com os controles do modelo, municípios de **100 a 300 mil habitantes** registram, em média, **12,3 homicídios a mais por 100 mil habitantes** do que os municípios com menos de 100 mil.
- **As associações não são homogêneas.** Separando a amostra por faixa populacional, a magnitude e a significância dos coeficientes mudam bastante. Os efeitos são mais claros justamente nas cidades médias. Uma análise agregada esconderia essa diferença.

| Variável | Modelo geral (1) | 100 a 300 mil hab. (3c) |
|---|---:|---:|
| Renda (log do PIB real per capita) | 5,522*** | 15,492*** |
| Emprego formal (%) | 0,586*** | 0,299 |
| Proteção social (% no CadÚnico) | −0,188*** | −0,366* |
| Reprovação no ensino médio (%) | 0,280*** | −0,083 |
| Abandono no ensino médio (%) | 0,225*** | 0,796** |
| Jovens de 15 a 24 anos (%) | 1,083*** | 1,003 |
| Observações | 19.669 | 462 |

<sub>Variável dependente: taxa de homicídios por 100 mil habitantes. Efeitos fixos de UF e ano; erros-padrão clusterizados por município. *** p<0,01; ** p<0,05; * p<0,1. Tabelas completas em [`outputs/tables`](outputs/tables).</sub>

## Dados

Painel anual de **1.793 municípios do Nordeste × 11 anos (2013–2023) = 19.723 observações**. Depois de excluir as observações com valores ausentes, a amostra das estimações ficou com **1.790 municípios e 19.669 observações**.

| Variável | Descrição | Fonte |
|---|---|---|
| Taxa de homicídios | Óbitos por agressão (CID-10 X85–Y09) por 100 mil habitantes | SIM/DataSUS; IBGE |
| Renda | Log do PIB municipal real per capita (deflator implícito do PIB) | IBGE; Ipeadata |
| Emprego formal | Vínculos formais ativos em 31/12 / população (%) | RAIS; IBGE |
| Proteção social | Média anual de pessoas no CadÚnico / população (%) | MDS/SAGICAD; IBGE |
| Reprovação e abandono | Taxas no ensino médio (%) | INEP |
| Composição demográfica | População de 15 a 24 anos / população total (%) | Ministério da Saúde |

Como cada base chega ao painel:

- **RAIS, população do IBGE e população por idade do Ministério da Saúde:** consultas **SQL no BigQuery**, via [Base dos Dados](https://basedosdados.org) (script `01`).
- **Taxas de rendimento escolar do INEP:** um script baixa as planilhas anuais do site do INEP (script `01b`), e o código localiza as colunas de reprovação e abandono do ensino médio, que mudam de layout ao longo dos anos.
- **Homicídios do SIM/DataSUS:** exportados do TabNet, um arquivo por estado. O código junta os 9 estados e completa com zero os municípios que o TabNet omite por não terem nenhum óbito no período.
- **PIB municipal (IBGE), CadÚnico (MDS) e deflator do PIB (Ipeadata):** arquivos baixados dos portais oficiais.

Toda a consolidação e o tratamento são feitos em código (script `02`). Os homicídios correspondem aos óbitos por agressão (CID-10 X85–Y09), segundo o município de ocorrência, na faixa de 5 a 74 anos (recorte da tabela "Óbitos por causas evitáveis" do TabNet).

## Método

Modelos de dados em painel estimados por MQO com **efeitos fixos de UF e de ano** e **erros-padrão robustos clusterizados por município**, usando o pacote [`fixest`](https://lrberge.github.io/fixest/):

```
homicídios_it = β₁·renda_it + β₂·emprego_it + β₃·cadúnico_it + β₄·reprovação_it
              + β₅·abandono_it + β₆·jovens_it + α_UF + γ_ano + ε_it
```

A estratégia empírica tem duas etapas:

1. **Modelo geral (1)** e **modelo com dummies de porte populacional (2)**: cidade média (100 a 300 mil hab.) e cidade grande (300 mil hab. ou mais).
2. **Estimações separadas por faixa populacional (3a–3d)**: até 50 mil, 50 a 100 mil, 100 a 300 mil e 300 mil habitantes ou mais.

O porte de cada município é definido pela população de 2013, para que os grupos fiquem fixos ao longo do período.

## Estrutura do repositório

```
├── scripts/
│   ├── 00_configuracao.R            # período, caminhos e padrão visual das tabelas
│   ├── 01_coleta_basedosdados.R     # consultas SQL no BigQuery (Base dos Dados)
│   ├── 01b_download_inep.R          # download das taxas de rendimento escolar (INEP)
│   ├── 02_tratamentos_dados_brutos.R # consolidação e tratamento de todas as bases
│   ├── 03_montagem_painel_final.R
│   ├── 04_diagnosticos_principais.R # estatística descritiva, correlações e gráfico
│   └── 05_modelagem_econometrica.R  # modelos de efeitos fixos e tabelas de resultados
├── dados/
│   ├── brutos/                      # arquivos como baixados das fontes
│   ├── intermediarios/              # deflator do PIB organizado a partir do Ipeadata
│   └── processados/                 # bases tratadas e painel final
├── outputs/
│   ├── tables/                      # Tabelas I a V da monografia (HTML)
│   ├── figures/                     # Gráfico I
│   └── diagnostics/                 # relatório de valores ausentes
└── docs/                            # monografia em PDF
```

## Como reproduzir

1. Abra `violencia-letal-heterogeneidade-municipal.Rproj` no RStudio. Isso define a pasta do projeto como diretório de trabalho.
2. Instale os pacotes:

   ```r
   install.packages(c(
     "dplyr", "readr", "readxl", "janitor", "stringr", "tidyr", "tibble",
     "ggplot2", "gt", "fixest", "modelsummary"
   ))
   ```

3. Rode `01b_download_inep.R` uma vez para baixar as planilhas do INEP. São cerca de 210 MB, e por isso elas não ficam no repositório.
4. Rode os scripts em ordem, de `02` a `05`. Os demais dados brutos já estão no repositório.

O script `01` só é necessário para refazer a coleta no BigQuery. Ele exige o pacote `basedosdados` e um projeto no Google Cloud, informado na variável de ambiente `BASEDOSDADOS_BILLING_ID`.

O período de análise é definido em um único lugar, no arquivo `scripts/00_configuracao.R`.

## Ferramentas

**R** (dplyr, tidyr, readxl, janitor, fixest, modelsummary, gt, ggplot2) · **SQL / Google BigQuery** · Base dos Dados

---

**Autor:** Luiz Victor Nunes da Silva · [LinkedIn](https://www.linkedin.com/in/luizvictornunes/) · [GitHub](https://github.com/vctrl-z)\
**Orientador:** Prof. Dr. Diego Firmino Costa da Silva (UFRPE)

> SILVA, Luiz Victor Nunes da. *Violência letal e heterogeneidade municipal: uma análise dos fatores associados aos homicídios nos municípios do Nordeste brasileiro entre 2013 e 2023*. 2026. Trabalho de Conclusão de Curso (Bacharelado em Ciências Econômicas) – Universidade Federal Rural de Pernambuco, Recife, 2026.
