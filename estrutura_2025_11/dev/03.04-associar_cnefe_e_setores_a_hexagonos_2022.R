# Associa as linhas do CNEFE de domicílios particulares e coletivos aos ids dos
# hexágonos h3 à resolução 9 gerados anteriormente.

library('tidyverse')
library('tidylog')
library('sf')
library('arrow')

# Definir ano do Censo IBGE
ano <- '2022'

# Pasta de dados finalizados por etapa
pasta_dados     <- '/home/livre/Desktop/Base_GtsRegionais/GitLab/georedus/Dados'
pasta_cnefe_pub <- sprintf('%s/01_CNEFE_GEO/%s', pasta_dados, ano)

# Estrutura de pastas temporárias
pasta_tmp           <- sprintf("%s/00_TMP_APAGAR/03_TMP_CNEFE_INT", pasta_dados)
pasta_tmp_cnefe_hex <- sprintf("%s/05_CNEFE_HEX_%s", pasta_tmp, ano)
pasta_tmp_cnefe_ids <- sprintf("%s/00_CNEFE_IDS", pasta_tmp_cnefe_hex)
dir.create(pasta_tmp_cnefe_ids, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------------------------
# Puxar IDs dos domicílios do CNEFE e suas cooredenadas latlon
# ------------------------------------------------------------------------------

cnefe_files <- list.files(pasta_cnefe_pub, pattern = '\\.parquet$', recursive = FALSE, full.names = TRUE)

# # Checar se IDs são únicos
# cnefe_files <- open_dataset(cnefe_files)
# glimpse(cnefe_files) # 111,061,826 rows x 21 columns
# # ... não são. Vamos usar um id_geral criado para ser único
# ids <- cnefe_files %>% select(ID) %>% collect()
# nrow(distinct(ids)) # 106.775.867

# repeated_ids <- cnefe_files %>% select(ID) %>% group_by(ID) %>% tally() %>% filter(n > 1) %>% collect()
# repeated_ids %>% filter(n > 5) # 16360870
# id_rep_6 <- cnefe_files %>% filter(ID == 16360870) %>% collect()


# Juntar todos os ID_GERAL do CNEFE e seus latlon em um arquivo só
for (c_file in cnefe_files) {
  # c_file <- cnefe_files[1]
  print(c_file)

  uf <- str_extract(c_file, sprintf('[0-9]{2}_CNEFE_%s.parquet', ano)) %>% str_sub(1, 2)
  out_file <- sprintf('%s/%s_cnefe_ids_domicilios.gpkg', pasta_tmp_cnefe_ids, uf)

  # Somente ID_GERAL e latlon de domicílios - demais infos podem ser acessadas depois
  cnefe_uf <- open_dataset(c_file)
  # cnefe_uf <- cnefe_uf %>% select(id_geral, lat, lon) %>% collect()
  cnefe_uf <-
    cnefe_uf %>%
    filter(COD_ESPECIE %in% c('1', '2')) %>%
    select(id_geral, lat, lon) %>%
    collect()

  cnefe_uf <- cnefe_uf %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326)

  if (file.exists(out_file)) {
    st_write(cnefe_uf, out_file, driver = 'GPKG', append = TRUE)
  } else {
    st_write(cnefe_uf, out_file, driver = 'GPKG', append = FALSE)
  }

}


# ------------------------------------------------------------------------------
# Associar Setores Censitários aos IDs dos hexágonos
# ------------------------------------------------------------------------------

# Este passo é melhor ser feito no QGIS - abrir vários QGIS ao mesmo tempo (5)
# para agilizar
#
# 1. Abrir as camadas (a) cnefe_ids_domicilios.gpkg e (b) 11_setores_censitarios.gpkg
# no QGIS
#
# 2. Menu > Vector > Geoprocessing Tools > Intersection:
#         - Input layer: areasesetoresurbanos_hex
#         - Overlay layer: 11_Malha_Preliminar_2022 (atualizar conforme a UF)
#         - Input fields to keep: h3_address
#         - Overlay fields to keep: CD_SETOR
#
# 3. Exportar como CSV: 11_intersect_hex_setor.csv para pasta 01_HEX_SETOR,
# dentro de "pasta_tmp_cnefe_hex"



# ------------------------------------------------------------------------------
# Associar IDs CNEFE domicílios aos IDs dos hexágonos
# ------------------------------------------------------------------------------

# Este passo é melhor ser feito no QGIS - abrir vários QGIS ao mesmo tempo (5)
# para agilizar
#
# 1. Abrir as camadas (a) cnefe_ids_domicilios.gpkg e (b) areasesetoresurbanos_hex
# no QGIS
#
# 2. Menu > Vector > Geoprocessing Tools > Intersection:
#         - Input layer: 11_cnefe_ids_domicilios (atualizar conforme a UF)
#         - Overlay layer: areasesetoresurbanos_hex
#         - Input fields to keep: id_geral
#         - Overlay fields to keep: h3_address
#
# 3. Exportar como CSV: 11_intersect_hex_cnefe.csv para pasta 02_HEX_CNEFE,
# dentro de "pasta_tmp_cnefe_hex"
