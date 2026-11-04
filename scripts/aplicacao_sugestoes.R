library(tidyverse)
library(readr)
library(car)
library(fixest)
library(plm)
library(dplyr)
library(clipr)



#### importando ####
dados <- read.csv("paineldados13_22.csv", sep=";", header=TRUE, dec='.')
dados_ne <- dados %>%
  mutate(
    across(starts_with(c("reprv", "aband")), 
           ~ as.numeric(str_trim(str_replace(as.character(.), ",", ".")))),
    id_municipio = as.character(id_municipio),
    ano = as.numeric(as.character(ano)),
    UF = as.character(UF)
  )


#### tratamento de variáveis #####

# criando e incluindo a tabela deflator do PIB ao painel (fonte: ipeadata, deflatores transformados em fator. ano base = 2022)
tabela_deflatores <- data.frame(
  ano = 2013:2022,
  fator_deflator = c(1.850, 1.716, 1.595, 1.475, 1.423, 1.362, 1.307, 1.227, 1.086, 1.000)
)
dados_ne <- left_join(dados_ne, tabela_deflatores, by = "ano")

# mortes a cada 100 mil habitantes
dados_ne <- dados_ne %>%
mutate(
  mortes_100milhab = mortes / pop_estimada * 100000
)

# PIB municipal real per capita em log (ano base = 2022)
dados_ne$log_pib_real_pc <- log(dados_ne$pib_percapita * dados_ne$fator_deflator)
# cobertura do cad unico (% da pop estimada)
dados_ne$tx_pop_caduni <- (dados_ne$med_pop_caduni / dados_ne$pop_estimada) * 100
# população em emprego formal (% da pop estimada)
dados_ne$tx_emprego_formal <- (dados_ne$pop_ocupada / dados_ne$pop_estimada) * 100
# proporção de jovens 15 a 24 anos (% da pop estimada)
dados_ne$jovens_n_abs <- (dados_ne$X15_19anos + dados_ne$X20_25anos)
dados_ne$jovens_15_24 <- (dados_ne$jovens_n_abs / dados_ne$pop_estimada) * 100


#### criando um pdata.frame sem as variáveis brutas ####

colnames(dados_ne)
painel_tratado <- dados_ne %>%
  transmute(
    id_municipio,
    ano,
    UF,
    municipio,
    pop_estimada,
    mortes_100milhab,
    log_pib_real_pc,
    tx_pop_caduni,
    tx_emprego_formal,
    reprv_tx_em, aband_tx_em,
    jovens_15_24
  )

### criando os filtros populacionais ####
ids_50k <- painel_tratado %>% 
  filter(ano == 2013 & pop_estimada <= 50000) %>% 
  pull(id_municipio)
ids_50k_100k <- painel_tratado %>% 
  filter(ano == 2013 & pop_estimada > 50000 & pop_estimada <= 100000) %>%
  pull(id_municipio) 
ids_100k_300k <- painel_tratado %>% 
  filter(ano == 2013 & pop_estimada > 100000 & pop_estimada <= 300000) %>%
  pull(id_municipio)
ids_300k <- painel_tratado %>% 
  filter(ano == 2013 & pop_estimada > 300000) %>% 
  pull(id_municipio)

# transformando em pdata.frame
#painel geral
paineldados_ne <- pdata.frame(
  painel_tratado, 
  index = c("id_municipio", "ano"))
### até 50k
df_filtro_1 <- pdata.frame(
  painel_tratado %>% filter(id_municipio %in% ids_50k), 
  index = c("id_municipio","ano"))
### de 50k a 100k
df_filtro_2 <- pdata.frame(
  painel_tratado %>% filter(id_municipio %in% ids_50k_100k), 
  index = c("id_municipio","ano"))
### 100k a 300k
df_filtro_3 <- pdata.frame(
  painel_tratado %>% filter(id_municipio %in% ids_100k_300k), 
  index = c("id_municipio","ano"))
### 300k+
df_filtro_4 <- pdata.frame(
  painel_tratado %>% filter(id_municipio %in% ids_300k),
  index = c("id_municipio", "ano"))


pdim(paineldados_ne)
pdim(df_filtro_1) #1613 municipios
pdim(df_filtro_2) #120
pdim(df_filtro_3) #
pdim(df_filtro_4) #

### num de municipios por estado em cada dataframe ####
as.data.frame(paineldados_ne) %>%
  distinct(id_municipio, UF) %>%
  count(UF)

as.data.frame(df_filtro_1) %>%
  distinct(id_municipio, UF) %>%
  count(UF)

as.data.frame(df_filtro_2) %>%
  distinct(id_municipio, UF) %>%
  count(UF)

as.data.frame(df_filtro_3) %>%
  distinct(id_municipio, UF) %>%
  count(UF)

as.data.frame(df_filtro_4) %>%
  distinct(id_municipio, UF) %>%
  count(UF)


### EXPERIENCIA 1 ####
variaveis <- mortes_100milhab ~ 
  log_pib_real_pc +
  tx_pop_caduni +
  tx_emprego_formal +
  reprv_tx_em +
  aband_tx_em +
  jovens_15_24 |
  UF + ano


mod_pool_geral <- feols(
  variaveis,
  data = as.data.frame(paineldados_ne),
  vcov = ~ id_municipio
)

mod_pool_50k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_1),
  vcov = ~ id_municipio
)

mod_pool_50k_100k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_2),
  vcov = ~ id_municipio
)

mod_pool_100k_300k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_3),
  vcov = ~ id_municipio
)

mod_pool_300k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_4),
  vcov = ~ id_municipio
)

etable(
  "Geral" = mod_pool_geral,
  "Até 50 mil" = mod_pool_50k,
  "50 mil a 100 mil" = mod_pool_50k_100k,
  "100 mil a 300 mil" = mod_pool_100k_300k,
  "Acima de 300 mil" = mod_pool_300k
)




### EXPERIENCIA 2 ####
mod2_pool_geral <- feols(
  variaveis,
  data = as.data.frame(paineldados_ne),
  vcov = ~ UF
)

mod2_pool_50k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_1),
  vcov = ~ UF
)

mod2_pool_50k_100k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_2),
  vcov = ~ UF
)

mod2_pool_100k_300k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_3),
  vcov = ~ UF
)

mod2_pool_300k <- feols(
  variaveis,
  data = as.data.frame(df_filtro_4),
  vcov = ~ UF
)


etable(
  "Geral" = mod2_pool_geral,
  "Até 50 mil" = mod2_pool_50k,
  "50 mil a 100 mil" = mod2_pool_50k_100k,
  "100 mil a 300 mil" = mod2_pool_100k_300k,
  "Acima de 300 mil" = mod2_pool_300k
)

### EXPERIENCIA 3 ####
porte_pop <- painel_tratado %>%
  filter(ano == 2013) %>%
  distinct(id_municipio, .keep_all = TRUE) %>%
  transmute(
    id_municipio,
    pop_2013 = pop_estimada,
    dummy_cidade_media = as.integer(pop_estimada > 100000 & pop_estimada <= 300000),
    dummy_cidade_grande = as.integer(pop_estimada > 300000)
  )

painel_exp3 <- painel_tratado %>%
  left_join(porte_pop, by = "id_municipio")


mod3_pool_dummies <- feols(
  mortes_100milhab ~ 
    log_pib_real_pc +
    tx_pop_caduni +
    tx_emprego_formal +
    reprv_tx_em +
    aband_tx_em +
    jovens_15_24 +
    dummy_cidade_media +
    dummy_cidade_grande |
    UF + ano,
  data = painel_exp3,
  vcov = ~ id_municipio
)

mod1_geral_fe <- feols(
  mortes_100milhab ~ 
    log_pib_real_pc +
    tx_pop_caduni +
    tx_emprego_formal +
    reprv_tx_em +
    aband_tx_em +
    jovens_15_24 |
    UF + ano,
  data = painel_exp3,
  vcov = ~ id_municipio
)

etable(
  "Modelo geral com FE de UF" = mod1_geral_fe,
  "Pooled com dummies de porte" = mod3_pool_dummies
)
#### VISUALIZANDO OS RESULTADOS ####
#EXP1
tabela_exp1 <- etable(
  "Geral" = mod_pool_geral,
  "Até 50 mil" = mod_pool_50k,
  "50 mil a 100 mil" = mod_pool_50k_100k,
  "100 mil a 300 mil" = mod_pool_100k_300k,
  "Acima de 300 mil" = mod_pool_300k, 
  tex = FALSE)


#EXP2
tabela_exp2 <- etable(
  "Geral" = mod2_pool_geral,
  "Até 50 mil" = mod2_pool_50k,
  "50 mil a 100 mil" = mod2_pool_50k_100k,
  "100 mil a 300 mil" = mod2_pool_100k_300k,
  "Acima de 300 mil" = mod2_pool_300k, 
  tex = FALSE)

#EXP3
tabela_exp3 <- etable(
  "Modelo geral com FE de UF" = mod1_geral_fe,
  "Pooled com dummies de porte" = mod3_pool_dummies, 
  tex = FALSE)

print(tabela_exp1)
print(tabela_exp2)
print(tabela_exp3)

write.csv(
  tabela_exp1,
  "tabela_exp1.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  tabela_exp2,
  "tabela_exp2.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)
write.csv(
  tabela_exp3,
  "tabela_exp3.csv",
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


#### DIGNÓSTICOS ESTATÍSTICOS COM O MODELO FE GERAL ####

bptest(mod1_geral_fe)#HETEROCEDASTICIDADE
pbgtest(mod1_geral_fe)#autocorrelacao

modelo_vif <- lm(
  mortes_100milhab ~ 
    log_pib_real_pc +
    tx_pop_caduni +
    tx_emprego_formal +
    reprv_tx_em +
    aband_tx_em +
    jovens_15_24 +
    factor(UF) +
    factor(ano),
  data = painel_exp3
)

vif(modelo_vif) #multicolinearidade

#### CHECK UP ####
library(jsonlite)
library(stringi)
library(stringr)


municipios_ibge <- fromJSON(
  "https://servicodados.ibge.gov.br/api/v1/localidades/municipios",
  flatten = TRUE
)

ibge_mun_check <- municipios_ibge %>%
  transmute(
    id_municipio = substr(as.character(id), 1, 6),
    municipio_oficial = nome,
    UF_oficial = as.character(microrregiao.mesorregiao.UF.id),
    sigla_uf = microrregiao.mesorregiao.UF.sigla
  )

limpar_nome <- function(x) {
  x %>%
    stri_trans_general("Latin-ASCII") %>%
    str_to_upper() %>%
    str_squish()
}

check_municipios <- painel_tratado %>%
  distinct(id_municipio, municipio, UF) %>%
  mutate(
    id_municipio = as.character(id_municipio),
    UF = as.character(UF),
    municipio_base_limpo = limpar_nome(municipio)
  ) %>%
  left_join(
    ibge_mun_check %>%
      mutate(
        id_municipio = as.character(id_municipio),
        municipio_oficial_limpo = limpar_nome(municipio_oficial)
      ),
    by = "id_municipio"
  ) %>%
  mutate(
    nome_confere = municipio_base_limpo == municipio_oficial_limpo,
    UF_codigo = substr(id_municipio, 1, 2),
    UF_confere = UF == UF_codigo
  )

check_municipios %>%
  filter(is.na(municipio_oficial)) %>%
  select(id_municipio, municipio, UF)
check_municipios %>%
  filter(nome_confere == FALSE) %>%
  select(
    id_municipio,
    UF,
    municipio_base = municipio,
    municipio_oficial
  ) %>%
  arrange(UF, id_municipio)
check_municipios %>%
  filter(UF_confere == FALSE) %>%
  select(id_municipio, municipio, UF, UF_codigo, municipio_oficial)
