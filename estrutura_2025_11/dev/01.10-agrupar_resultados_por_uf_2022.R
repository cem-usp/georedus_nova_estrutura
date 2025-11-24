library('tidyverse')
library('tidylog')
library('readxl')
library('sf')
library('arrow')


# Definir ano do Censo IBGE
ano <- '2022'

# Estrutura de pastas e arquivos
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros/%s', pasta_base, ano)
pasta_cnefe   <- sprintf('%s/CNEFE/CENSO_%s', pasta_base, ano)
pasta_cfac_uf <- sprintf('%s/04_CNEFE_FACES_UF', pasta_cnefe)
# pasta_c_faces <- sprintf('%s/03_CNEFE_FACES', pasta_cnefe)
pasta_c_faces   <- '/media/livre/SSD120GB/CENSO_2022/03_CNEFE_FACES'
# pasta_cfac_uf <- sprintf('%s/01_CNEFE_FACES_UF/%s', pasta_dados, ano)
dir.create(pasta_cfac_uf, recursive = TRUE, showWarnings = FALSE)

# Pasta de dados finalizados por etapa
pasta_dados     <- '/home/livre/Desktop/Base_GtsRegionais/GitLab/georedus/Dados'
pasta_cnefe_pub <- sprintf('%s/01_CNEFE_GEO/%s', pasta_dados, ano)


# Abrir listagem de municípios para relação de UFs
ufs <- sprintf('%s/faces_logradouros/2010/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_base)
ufs <- read_excel(ufs, col_types = 'text')
ufs <- ufs %>% mutate(COD_UF = str_sub(Município, 1, 2)) %>% select(COD_UF, SIGLA_UF = UF, COD_MUN = Município) %>% distinct()



# ------------------------------------------------------------------------------
# Agrupar shapefiles de resultados por estado
# ------------------------------------------------------------------------------

munics <- ufs %>% select(COD_MUN) %>% distinct()
# munics <- munics %>% filter(!str_starts(COD_MUN, '35') & !str_starts(COD_MUN, '[1-2]'))

detach("package:tidylog")
for (munic in munics$COD_MUN) {
  # munic <- munics$COD_MUN[1]
  print(munic)

  # Juntar todos os municípios do estado em um único sf
  cod_uf <- str_sub(munic, 1, 2)
  pasta_cnefe_geo <- sprintf('%s/%s/%s', pasta_c_faces, cod_uf, munic)
  cnefe_set <- list.files(pasta_cnefe_geo, full.names = TRUE, recursive = FALSE)
  cnefe_set <- map_df(cnefe_set, read_sf, int64_as_string = TRUE)

  cnefe_set <- cnefe_set %>% mutate(COD_ESPECIE = as.numeric(COD_ESPECIE),
                                    NUM_QUADRA  = as.numeric(NUM_QUADRA),
                                    NUM_FACE    = as.numeric(NUM_FACE),
                                    lat         = st_coordinates(geom)[,2],
                                    lon         = st_coordinates(geom)[,1])

  # Colunas ID e CD_GEO criadas no script anterior não são mais necessárias
  cnefe_set <- cnefe_set %>% select(-COD_MUN, -COD_SETOR) %>% st_drop_geometry()

  # Gravar resultados
  cnefe_file <- sprintf('%s/%s_CNEFE.csv', pasta_cfac_uf, cod_uf)
  if (file.exists(cnefe_file)) {
    write_delim(cnefe_set, cnefe_file, delim = ';', append = TRUE)
  } else {
    write_delim(cnefe_set, cnefe_file, delim = ';', append = FALSE)
  }

  rm(cod_uf, pasta_cnefe_geo, cnefe_set, cnefe_file)

}


# ------------------------------------------------------------------------------
# Transformar arquivos resultantes em .parquet, criando ID único para cada linha
# ------------------------------------------------------------------------------

# Arquivos CNEFE completos por UF
arqs <- list.files(pasta_cfac_uf, full.names = TRUE, recursive = FALSE)

for (arq in arqs) {
  # arq <- arqs[1]

  base_name <- str_extract(arq, '[0-9]{2}_CNEFE\\.csv$')
  out_name  <- base_name %>% str_replace('\\.csv', sprintf('_%s.parquet', ano))
  print(out_name)

  arq_uf <- read_delim(arq, delim = ';', col_types = 'ciccciccciciicdcdd')
  # arq_uf %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326) %>% mapview(cex = 1)

  # Coluna de ID não é única para cada linha, embora talvez seja única para
  # cada localização (se há mais de um local na mesma localização, o ID repete) -
  # vamos criar um id único por linha
  arq_uf <- arq_uf %>% mutate(id_geral = str_c(str_sub(CD_GEO, 1, 2),
                                               sprintf('%09d', row_number())),
                              .before = 1)

  out_file <- sprintf('%s/%s', pasta_cnefe_pub, out_name)
  write_parquet(arq_uf, out_file)

  rm(base_name, out_name, arq_uf, out_file)
  gc(T)

}
