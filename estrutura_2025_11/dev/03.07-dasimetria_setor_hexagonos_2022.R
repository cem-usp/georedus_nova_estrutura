# Faz a alocação dos dados do setor censitário para hexágonos urbanos

library('tidyverse')
library('sf')
library('arrow')

setwd('C:/Users/taina.bittencourt.FNP/georedus/dados/')

# Abrir dados organizados do censo por setor censitário
dados <- read_csv('02_UNIVERSO/2022/censo2022.csv')

# Abrir correspondência entre setores e hexágonos urbanos
setor_hex <- read_parquet('00_TMP_APAGAR/cnefe_setor_hexagono_urbanos_agrupados_2022.parquet') %>%
  mutate(CD_SETOR = readr::parse_number(CD_SETOR))

# Identificar diferenças entre as bases
length(unique(dados$cd_setor))
length(unique(setor_hex$CD_SETOR))

# Separar as variáveis de média e de valores absolutos
vars_med <- colnames(dados) %>% str_subset("med")
vars_abs <- colnames(dados) %>% discard( . %in% c(vars_med,"cd_setor")) 

# Unir as bases pelos setores censitários
hex <- setor_hex %>%
  group_by(CD_SETOR) %>%
  mutate(den_setor = sum(dom_urbanos_validos,na.rm=T)) %>%
  ungroup() %>%
  group_by(h3_address) %>%
  mutate(den_hex = sum(dom_urbanos_validos,na.rm=T)) %>%
  ungroup() %>%
  mutate(CD_SETOR = as.numeric(CD_SETOR)) %>%
  left_join(dados,by = c('CD_SETOR' = 'cd_setor')) %>%
  mutate_at(vars_med,~(p=.*dom_urbanos_validos/den_hex)) %>%
  mutate_at(vars_abs,~(p=.*dom_urbanos_validos/den_setor)) %>%
  group_by(h3_address) %>%
  summarise_at(c(vars_med,vars_abs),~(p=sum(.,na.rm=T)))

hex %>% write_csv("02_UNIVERSO/2022/censo2022_hex.csv")
