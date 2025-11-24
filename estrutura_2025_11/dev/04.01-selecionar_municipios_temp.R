##---------------------## 
# Bibliotecas necessárias
##---------------------## 

library('tidyverse')
library('readxl')
library('sf')
library('geobr')

##--------------------##
# Definir diretório base
##--------------------##



##----------------------------------------------------------------------##
# Para selecionar as Regiões Metropolitanas (RMs) fazer download de bases 
#
# 1: Regiões administrativas pelo IBGE
# https://geoftp.ibge.gov.br/organizacao_do_territorio/estrutura_territorial/municipios_por_regioes_metropolitanas/Situacao_2020a2029/
# Arquivo: Composicao_RM_2023.xls
#
# 2: Arranjos polpulacionais da Regic (IBGE)
# https://geoftp.ibge.gov.br/organizacao_do_territorio/divisao_regional/regioes_de_influencia_das_cidades/Regioes_de_influencia_das_cidades_2018_Resultados_definitivos/base_tabular/
# Arquivo: REGIC2018_Arranjos_Populacionais_v2.xlsx
# 
# Foram escolhidas as 21 maiores regiões metropolitanas e as capitais, totalizando 
# 29 recortes espaciais
# 
# A seleção de municípios se dá pela soma dos municípios considerados administrativamente 
# e dos municípios da Regic
##----------------------------------------------------------------------##

##-------------------------------##
# Selecionar regiões metropolitanas
##-------------------------------##

# Regiões Administrativas

# Ler arquivo de regiões administrativas
rm_admin <- readxl::read_xls("Inputs/Composicao_RM_2023.xls")

# Listar códigos referentes aos municípios com regiões metropolitanas listadas
# conforme definido
rm_admin_lista <- c(
  "002" = "manaus",
  "006" = "belem", 
  "012" = "sudoeste_maranhense",
  "011" = "sao_luis", 
  "014" = "fortaleza", 
  "017" = "natal", 
  "018" = "joao_pessoa",
  "030" = "recife", 
  "032" = "maceio",
  "042" = "salvador", 
  "045" = "belo_horizonte", 
  "047" = "vitoria", 
  "048" = "rio_de_janeiro", 
  "049" = "sao_paulo",
  "050" = "santos", 
  "051" = "campinas", 
  "055" = "curitiba", 
  "063" = "florianopolis", 
  "074" = "porto_alegre", 
  "077" = "goiania", 
  "078" = "brasilia",
  "008" = "macapa",
  "076" = "cuiaba",
  "013" = "teresina",
  "001" = "porto_velho",
  "041" = "aracaju",
  "009" = "palmas")

# Substituir código de centratidade metropolitana por nome utilizável
# nas etapas seguintes
map_admin <- function(cod) {
  return(rm_admin_lista[cod])
}

# Aplicar função, selecionar municípios pertencentes à listagem,
# selecionar variável para busca da geometria dos municípios na base do IBGE
rm_admin <- rm_admin %>%
  mutate(RM_NOME = sapply(COD_RECMETROPOL, map_admin)) %>%
  filter(!is.na(RM_NOME)) %>% 
  select(COD_MUN, RM_NOME) %>% 
  mutate(COD_MUN = as.character(COD_MUN))


# Arranjos populacionais

# Ler arquivo de regiões da Regic (Arranjos Populacionais)
rm_regic <- readxl::read_xlsx("Inputs/REGIC2018_Arranjos_Populacionais_v2.xlsx")

# Transformar variável 'Cógigo do AP' em string
rm_regic <- rm_regic %>% mutate(`Código do AP` = as.character(`Código do AP`))

# Listar códigos referentes às regiões metropolitanas listadas
rm_regic_lista <- c(
  "4314902" = "porto_alegre",
  "4205407" = "florianopolis",
  "4106902" = "curitiba",
  "3550308" = "sao_paulo",
  "3548500" = "santos",
  "3509502" = "campinas",
  "3304557" = "rio_de_janeiro",
  "3205309" = "vitoria",
  "3106200" = "belo_horizonte",
  "5208707" = "goiania",
  "5300108" = "brasilia",
  "2927408" = "salvador",
  "2704302" = "maceio",
  "2611606" = "recife",
  "2507507" = "joao_pessoa",
  "2211001" = "teresina",
  "2408102" = "natal",
  "2304400" = "fortaleza",
  "2111300" = "sao_luis",
  "1501402" = "belem",
  "1600303" = "macapa",
  "5103403" = "cuiaba",
  "2211001" = "teresina",
  "1100205" = "porto_velho",
  "2800308" = "aracaju"
)

# Substituir código de centralidade metropolitana por nome utilizável
# nas etapas seguintes
map_regic <- function(cod) {
  return(rm_regic_lista[cod])
}

# Aplicar função de mapeamento, selecionar municípios pertencentes à listagem,
# selecionar variável para busca da geometria dos municípios na base do IBGE
rm_regic <- rm_regic %>%
  rename(COD_MUN = `Código do AP`) %>%
  mutate(RM_NOME = sapply(COD_MUN, map_regic)) %>%
  filter(!is.na(RM_NOME)) %>%
  select(COD_MUN, RM_NOME)  

# Adicionar capitais não listadas em ambas as bases
faltantes <- data.frame(
  COD_MUN = c("1200401", "5002704", "1400100"),
  RM_NOME = c("rio_branco", "campo_grande", "boa_vista"),
  stringsAsFactors = FALSE
)

# Juntar dataframes e tornar registros únicos
rm <- bind_rows(rm_admin, rm_regic, faltantes) %>% distinct() %>%
  mutate(COD_MUN = as.numeric(COD_MUN))


#------------------------------------------------------------#
# Busca as geometrias dos municípios pelo pacote geobr do IBGE
#------------------------------------------------------------#

# Listar códigos 'COD_MUN'
lista_rm <- rm %>% pull(COD_MUN)

# Abrir lista para geometrias dos municípios
geom_rm_lista <- list()

# Buscar geomtrias listadas pelo IBGE
for (cod in lista_rm) {
  geom <- read_municipality(code_muni = cod, year = 2010) %>%
    st_transform(4326) %>%
    st_make_valid()
  geom_rm_lista[[cod]] <- geom
}

# Unir uma lista de geometrias em um único objeto
geom_rm <- do.call(rbind, geom_rm_lista)

# Unir os municípios de RMs com as geometrias 
# através do código de município
geom_rm <- geom_rm %>%
  left_join(rm, by = c("code_muni" = "COD_MUN"))

# Agrupar pelo nome da RM (município central) e somar as geometrias
# para formar a geometria total da RM
geom_rm <- geom_rm %>%
  select(code_muni, RM_NOME, geom)
  
##--------------------------##
# Gerar .csv com os resultados
##--------------------------##

st_write(geom_rm, "geom_mun_rm.gpkg")


