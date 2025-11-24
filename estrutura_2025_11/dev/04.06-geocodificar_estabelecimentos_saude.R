# -------------------------------------------------------------------------------- #

# -------------------------------------------------------------------------------- #


# --------------------- #
# Bibliotecas necessarias
# --------------------- #
library(dplyr)
library(readr)
library(sf)
#remotes::install_github("ipeaGIT/geocodebr")
library(geocodebr)
library(stringr)

# ---------------------------------- #
# Ler arquivo elaborado na etapa 04.05
# ---------------------------------- #
estab_saude_endereco <- read.csv('estabelecimentos_saude_indicadores_loc_RMs.csv') %>%
  select("id_cnes",
         "str_uf", 
         "id_municipio_gestor",
         "str_municipio", 
         "str_logradouro", 
         "str_endereco",
         "id_cep",
         "str_bairro",
         "num_lat",
         "num_long"
  ) %>%
  mutate(id_cnes = as.character(id_cnes),
         num_lat = as.numeric(num_lat),
         num_long = as.numeric(num_long))

# ----------------------------------------------------------- #
# Verificar NAs presentes na tabela para as variaveis lat e lon
# ----------------------------------------------------------- #

perc_long_lat <- mean(is.na(estab_saude_endereco$num_lat) | is.na(estab_saude_endereco$num_long)) * 100
print(perc_long_lat)

co_cnes_com_na <- estab_saude_endereco %>%
  filter(is.na(num_lat) | is.na(num_long)) %>%
  pull(id_cnes)

estab_saude_s_NA <- estab_saude_endereco %>%
  filter(!id_cnes %in% co_cnes_com_na)  

# ---------------------------------------- #
# Verificar latitudes e longitudes repetidas
# ---------------------------------------- #

co_cnes_latlon_repetidas <- estab_saude_endereco %>%
  group_by(num_lat, num_long) %>%
  filter(n() > 1) %>%
  pull(id_cnes)

# ----------------------------------------------------------------- #
# Verificar se geometrias estao contidas nos respectivos municipios
# ----------------------------------------------------------------- #

municipios <- st_read("BR_Municipios_2023/BR_Municipios_2023.shp") %>% 
  select(CD_MUN, geometry) %>%
  mutate (CD_MUN = str_sub(CD_MUN, 1, -2)) 

municipios <- st_transform(municipios, crs = 4326)

estab_saude_sf <- estab_saude_s_NA %>%
  st_as_sf(coords = c("num_long", "num_lat"), crs = 4326)

checar_intersecoes <- function(i) {
  municipio_correspondente <- municipios$CD_MUN == estab_saude_sf$id_municipio_gestor[i]
  
  if (any(municipio_correspondente)) {
    intersecao <- st_intersects(estab_saude_sf[i,], municipios[municipio_correspondente,], sparse = FALSE)
    return(!any(intersecao))
  } else {
    return(FALSE)
  }
}

co_cnes_sem_inters <- estab_saude_sf$id_cnes[sapply(1:nrow(estab_saude_sf), checar_intersecoes)]

# ----------------------------------------------- #
# Filtrar CO_CNES que se encaixem nos casos de
# NA nas variaveis latitude ou longitude, repeticao 
# ou que estejam fora do respectivo municipio 
# ----------------------------------------------- #

estab_saude_p_geocod <- estab_saude_endereco %>%
  filter(id_cnes %in% c(co_cnes_com_na, co_cnes_latlon_repetidas, co_cnes_sem_inters)) %>% 
  select("id_cnes",
         "str_uf", 
         "id_municipio_gestor",
         "str_municipio", 
         "str_logradouro", 
         "str_endereco",
         "id_cep",
         "str_bairro")

# ------------------------------------------- #
# Geocodificar casos de irregularidade ou falta
# ------------------------------------------- #

campos <- geocodebr::definir_campos(
  estado = "str_uf",
  municipio = "str_municipio",
  logradouro = "str_logradouro",
  numero = "str_endereco",
  cep = "id_cep",
  localidade = "str_bairro"
)

estab_saude_p_geocod <- geocodebr::geocode(
  enderecos = estab_saude_p_geocod,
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
                       "str_uf",
                       "id_municipio_gestor",
                       "str_municipio",
                       "str_logradouro", 
                       "str_endereco",
                       "id_cep",
                       "str_bairro")

estab_saude_p_geocod <- estab_saude_p_geocod[, !(names(estab_saude_p_geocod) %in% colunas_p_excluir)]

estab_saude_c_geocod <- estab_saude_endereco %>%
  filter(!id_cnes %in% c(co_cnes_com_na, co_cnes_latlon_repetidas, co_cnes_sem_inters))

estab_saude_c_geocod <- estab_saude_c_geocod[, !(names(estab_saude_c_geocod) %in% colunas_p_excluir)] %>%
  rename(lat = num_lat, lon = num_long)


estab_saude_p_geocod["modo_geocode"] <- "geocodebr"
estab_saude_c_geocod["modo_geocode"] <- "cnes"

estab_saude <- rbind(estab_saude_p_geocod, estab_saude_c_geocod)

# ---------------------------- #
# Escrever arquivo final (.gpkg)
# ---------------------------- #

estab_saude <- st_as_sf(estab_saude, coords = c("lon", "lat"), crs = 4674)

st_write(estab_saude, "estabelecimentos_saude_RMs_geom.gpkg", append = FALSE)

# Ler arquivo elaborado na etapa 04.05
estab_saude_indicadores <- read.csv('estabelecimentos_saude_indicadores_loc_RMs.csv') %>%
  select(-any_of(c("num_lat", "num_long")))

write.csv(estab_saude_indicadores, 'estabelecimentos_saude_indicadores_RMs.csv')
