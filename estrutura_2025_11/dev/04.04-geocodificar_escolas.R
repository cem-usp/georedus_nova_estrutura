# -------------------------------------------------------------------------------- #
# Geocodificar escolas atraves da opcao prioritaria do catalogo das escolas, 
# sendo os registros faltantes preenchidos pela geocodificacao do pacote geocodebr,
# desenvolvido pelo Ipea
# -------------------------------------------------------------------------------- #

# Bibliotecas necessarias
library(dplyr)
library(readr)
library(sf)
#remotes::install_github("ipeaGIT/geocodebr")
library(geocodebr)
#devtools::install_github("ipeaGIT/geobr", subdir = "r-package")
library(geobr)

# Ler arquivo elaborado na etapa 04.03
escolas_endereco <- read.csv('escolas_indicadores.csv') %>%
  select("id_escola",
         "sg_uf", 
         "no_municipio", 
         "ds_endereco", 
         "nu_endereco",
         "id_cep",
         "no_bairro"
  ) %>%
  mutate(id_escola = as.character(id_escola))


# ----------------------------------------------------------------------- #
# As geometrias referentes às escolas estão presentes
# no Catálogo das Escolas, disponível em
# https://anonymousdata.inep.gov.br/analytics/saw.dll?Portal&PortalPath=%2Fshared%2FCenso%20da%20Educação%20Básica%2F_portal%2FCatálogo%20de%20Escolas
# sendo necessário, no site em questão, NAO selecionar qualquer variável e 
# exportar a tabela resultante
# ----------------------------------------------------------------------- # 

escolas_catalogo <- read_delim(
  "escolas_catalogo.csv",
  delim = ",",
  locale = locale(decimal_mark = ",", grouping_mark = ".", encoding = "latin1")
) %>%
  rename(id_escola = `Código INEP`) %>%
  rename(lat = Latitude) %>%
  rename(lon = Longitude) %>%
  mutate(id_escola = as.character(id_escola)) %>%
  select(id_escola, lat, lon)

# Transformar formatos inválidos de Latitude e Longitude em em NA 
escolas_catalogo$lat[!is.na(escolas_catalogo$lat) & !grepl("^-?\\d+\\.\\d+$", escolas_catalogo$lat)] <- NA
escolas_catalogo$lon[!is.na(escolas_catalogo$lon) & !grepl("^-?\\d+\\.\\d+$", escolas_catalogo$lon)] <- NA

escolas_geocod_catalogo <- escolas_endereco %>% left_join(escolas_catalogo, by = 'id_escola')

# Vericar de NAs presentes na tabela para as variáveis lat e lon
perc_long_lat <- mean(is.na(escolas_geocod_catalogo$lat) | is.na(escolas_geocod_catalogo$lon)) * 100
print(perc_long_lat)

# ------------------------------------------- #
# Geometrias das escolas a partir do pacote
# "geobr" do IBGE
# ------------------------------------------- #

escolas_geobr <- read_schools(year = 2023) %>%
  rename(id_escola = code_school) %>%
  mutate(id_escola = as.character(id_escola)) %>%
  mutate(
    lon = st_coordinates(geom)[, 1],
    lat = st_coordinates(geom)[, 2]
  ) %>%
  st_drop_geometry()

escolas_geocod_geobr <- escolas_endereco %>%
  left_join(escolas_geobr, by = "id_escola")

# Vericar de NAs presentes na tabela para as variáveis lat e lon
perc_long_lat <- mean(is.na(escolas_geocod_geobr$lat) | is.na(escolas_geocod_geobr$lon)) * 100
print(perc_long_lat)

# --------------------------------------- #
# Somar as geometrias de ambas as formas de 
# referenciamento anteriormente trabalhadas
# --------------------------------------- #

escolas_catalogo <- escolas_catalogo %>% select(id_escola, lat, lon)
escolas_geobr <- escolas_geobr %>% select(id_escola, lat, lon) %>%
  rename(lat_geobr = lat, lon_geobr = lon)

escolas_geocod <- escolas_endereco %>% left_join(
  escolas_catalogo, by = "id_escola")

escolas_geocod <- escolas_geocod %>%
  left_join(escolas_geobr, by = "id_escola") %>%
  mutate(
    lat = as.numeric(lat),
    lon = as.numeric(lon),
    lat = ifelse(is.na(lat), lat_geobr, lat),
    lon = ifelse(is.na(lon), lon_geobr, lon)
  ) %>%
  select(-lat_geobr, -lon_geobr)
  
# Vericar de NAs presentes na tabela para as variáveis lat e lon
perc_long_lat <- mean(is.na(escolas_geocod$lat) | is.na(escolas_geocod$lon)) * 100
print(perc_long_lat)

# ----------------------------------------------------------------------- #
# O restante das geometrias são geocodificadas a partir do pacote geocodebr
# ----------------------------------------------------------------------- #

escolas_c_geo <- escolas_geocod %>% filter(!is.na(escolas_geocod$lat) & !is.na(escolas_geocod$lon))
escolas_s_geo <- escolas_geocod %>%
  filter(is.na(lat) | is.na(lon)) %>%
  select(-lat, -lon)

#str(escolas_s_geo)

campos <- geocodebr::definir_campos(
  estado = "sg_uf",
  municipio = "no_municipio",
  logradouro = "ds_endereco",
  numero = "nu_endereco",
  cep = "id_cep",
  localidade = "no_bairro"
)

escolas_s_geo <- geocodebr::geocode(
  enderecos = escolas_s_geo,
  campos_endereco = campos,
  resultado_completo = TRUE,
  resultado_sf = FALSE,
  verboso = TRUE,
  cache = TRUE,
  n_cores = 1
)


colunas_p_excluir <- c("tipo_resultado", 
                       "precisao", 
                       "endereco_encontrado", 
                       "numero_encontrado", 
                       "cep_encontrado", 
                       "localidade_encontrada", 
                       "municipio_encontrado", 
                       "estado_encontrado", 
                       "sg_uf", 
                       "no_municipio",
                       "ds_endereco", 
                       "nu_endereco",
                       "id_cep",
                       "no_bairro")

escolas_s_geo <- escolas_s_geo[, !(names(escolas_s_geo) %in% colunas_p_excluir)]
escolas_c_geo <- escolas_c_geo[, !(names(escolas_c_geo) %in% colunas_p_excluir)]

escolas_s_geo["modo_geocode"] <- "geocodebr"
escolas_c_geo["modo_geocode"] <- "catalogo"

escolas <- rbind(escolas_s_geo, escolas_c_geo)


# ---------------------------- #
# Escrever arquivo final (.gpkg)
# ---------------------------- #

escolas_sf <- st_as_sf(escolas, coords = c("lon", "lat"), crs = 4674)

st_write(escolas_sf, "escolas_RMs_geom.gpkg", append = FALSE)
