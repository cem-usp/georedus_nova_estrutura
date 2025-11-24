# Baixa e descompacta arquivos de faces de logradouros do Censo 2022 do IBGE
# para, em seguida, juntar os shapefiles das cidades em um arquivo único
# https://www.ibge.gov.br/geociencias/organizacao-do-territorio/malhas-territoriais/28971-base-de-faces-de-logradouros-do-brasil.html?edicao=40273&t=downloads

library('tidyverse')
library('tidylog')
library('readxl')
library('sf')
library('mapview')

# Estrutura de pastas e arquivos
ano <- '2022'
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros', pasta_base)
pasta_zips    <- sprintf('%s/%s/00_ZIPS', pasta_faces, ano)
pasta_shps    <- sprintf('%s/%s/01_SHPS', pasta_faces, ano)
pasta_gpkg    <- sprintf('%s/%s/02_GPKG', pasta_faces, ano)
dir.create(pasta_zips, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_shps, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_gpkg, recursive = TRUE, showWarnings = FALSE)

# Por serem arquivos grandes, o limite padrão de 60 segundos precisa aumentar
# getOption("timeout")
options(timeout = 1000)


# ano <- '2010'
# pasta_base    <- '/Volumes/Macintosh HD/Users/renataeflavio/Downloads/georedus/Dados'
# pasta_faces   <- sprintf('%s/faces_logradouros/%s', pasta_base, ano)
# pasta_gpkg    <- sprintf('%s/02_GPKG', pasta_faces)
# pasta_zips    <- sprintf('%s/00_ZIPS/%s', pasta_faces, uf)
# pasta_shps    <- sprintf('%s/01_SHPS/%s', pasta_faces, uf)
# pasta_gpkg.   <- sprintf('%s/02_GPKG', pasta_faces)
# pasta_setores <- sprintf('%s/setores_censitarios', pasta_base)
# pasta_set_zips <- sprintf('%s/%s/00_ZIPS', pasta_setores, ano)
# pasta_set_shps <- sprintf('%s/%s/01_SHPS', pasta_setores, ano)
# pasta_set_gpkg <- sprintf('%s/%s/02_GPKG', pasta_setores, ano)
# pasta_set_cent_gpkg <- sprintf('%s/CENTROIDES', pasta_set_gpkg)
# dir.create(pasta_zips, recursive = TRUE, showWarnings = FALSE)
# dir.create(pasta_shps, recursive = TRUE, showWarnings = FALSE)
# dir.create(pasta_gpkg, recursive = TRUE, showWarnings = FALSE)
# dir.create(pasta_set_zips, recursive = TRUE, showWarnings = FALSE)
# dir.create(pasta_set_shps, recursive = TRUE, showWarnings = FALSE)
# dir.create(pasta_set_cent_gpkg, recursive = TRUE, showWarnings = FALSE)



# Listagem de municípios
arqs   <- sprintf('%s/2010/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces)
arqs   <- read_excel(arqs, col_types = 'text') %>% mutate(COD_UF = str_sub(Município, 1, 2), .before = 1)
munics <- arqs %>% select(COD_MUN = Município) %>% distinct()
ufs    <- arqs %>% select(COD_UF, SIGLA_UF = UF) %>% distinct() %>% arrange(COD_UF)

# ------------------------------------------------------------------------------
# Baixar e descompactar arquivos CENSO 2022 - Faces de Logradouros
# ------------------------------------------------------------------------------

# Puxar arquivos .zip do site do IBGE - versão 2022
base_url <- 'https://geoftp.ibge.gov.br/recortes_para_fins_estatisticos/malha_de_setores_censitarios/censo_2022/base_de_faces_de_logradouros_versao_2022_censo_demografico/shp'

# Puxar as bases de dados
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[4]

  # Puxar arquivos .gpkg do site do IBGE - versão preliminar 2022
  sigla_uf <- ufs %>% filter(COD_UF == cod_uf) %>% select(SIGLA_UF) %>% distinct()
  print(sprintf('%s - %s', cod_uf, sigla_uf))

  # Baixar somente se arquivo ainda não existir na pasta
  zip_file <- sprintf('%s/%s_faces_de_logradouros_2022_shp.zip', pasta_zips, cod_uf)

  if (!file.exists(zip_file)) {
    url <- sprintf('%s/%s_faces_de_logradouros_2022_shp.zip', base_url, sigla_uf)

    # Puxar tamanho do arquivo de download
    response <- httr::HEAD(url)
    download_size <- httr::headers(response)[["Content-Length"]]

    # Baixar arquivo
    result <- try({ download.file(url, zip_file)} , silent = FALSE)

    # Comparar tamanhos previsto x efetivamente baixado - se forem diferentes,
    # registrar em um arquivo de log
    if (file.size(zip_file) != download_size) {
      download_error <- data.frame(erro_download = cod_uf, tipo = 'faces de logradouro (zip)')
      out_file <- sprintf('%s/%s/erros_download_arquivos.csv', pasta_faces, ano)
      if (file.exists(out_file)) {
        write_delim(download_error, out_file, delim = ';', append = TRUE)
      } else {
        write_delim(download_error, out_file, delim = ';', append = FALSE)
      }
      # Remover arquivo com erro
      file.remove(zip_file)
      next
    }

  }

  # Se arquivo ainda não tiver sido descompactado, descompactar
  out_folder <- sprintf('%s/%s', pasta_shps, cod_uf)

  # Tentar descompactar com unzip() vai dar erro devido ao uso de encodings
  # inválidos dentro dos arquivos do IBGE. O 7z consegue fazer isso no linux.
  # Em outros sistemas, deve ser possível fazer isso com o pacote 'archive':
  # https://github.com/r-lib/archive
  if (Sys.info()['sysname'] == 'Windows') {
    unzip(zipfile = zip_file, exdir = out_folder)
  } else if (version$os == 'linux-gnu') {
    unzip_string <- sprintf('/usr/bin/7z e -y -o%s %s', out_folder, zip_file)
    system(unzip_string)
  } else if (version$os == 'darwin17.0') {
    unzip_string <- sprintf('/Volumes/Macintosh\\ HD/Users/renataeflavio/Downloads/programas/7z2301-mac/7zz e -y -o%s %s',
                            str_replace(out_folder, ' ', '\\\\ '),
                            str_replace(zip_file, ' ', '\\\\ '))
    system(unzip_string)
  }
  
}

# # Checar se todos os arquivos foram baixados e descompactados
# for (cod_muni in arqs$Arquivo) {
#   # cod_muni <- arqs$Arquivo[1]
#
#   # Criar pasta para guardar dados
#   uf    <- arqs %>% filter(Arquivo == cod_muni) %>% select(UF) %>% pull()
#   pasta_zips <- sprintf('%s/%s/00_ZIPS/%s', pasta_faces, ano, uf)
#   pasta_shps <- sprintf('%s/%s/01_SHPS/%s', pasta_faces, ano, uf)
#   # print(sprintf('%s - %s', uf, cod_muni))
#
#   # Se arquivo .zip não estiver na pasta, avisar:
#   zip_file <- sprintf('%s/%s.zip', pasta_zips, cod_muni)
#   if (!file.exists(zip_file)) {
#     print(sprintf('Arquivo ZIP faltante: %s - %s', uf, cod_muni))
#
#   }
#
#   # Se arquivo shp ainda não tiver sido descompactado, avisar
#   shp_file <- sprintf('%s/%s_face.shp', pasta_shps, cod_muni)
#   if (!file.exists(shp_file)) {
#     print(sprintf('Arquivo SHP faltante: %s - %s', uf, cod_muni))
#
#   }
#
# }


# ------------------------------------------------------------------------------
# Transformar shapes de municípios em .gpkg
# ------------------------------------------------------------------------------

# Juntar shapefile por cidade em arquivo .gpkg
detach("package:tidylog")
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[1]
  # print(cod_uf)

  out_folder2   <- sprintf('%s/%s', pasta_gpkg, cod_uf)
  if (!dir.exists(out_folder2)) { dir.create(out_folder2, showWarnings = FALSE) }

  # Em 2022, cada arquivo já é de um município
  shapes_folder <- sprintf('%s/%s', pasta_shps, cod_uf)
  arqs <- list.files(shapes_folder, pattern = '.shp$', recursive = FALSE, full.names = TRUE)

  for (arq in arqs) {
    # arq <- arqs[1]
    cod_muni <- str_replace(arq, paste0(shapes_folder, '/'), '') %>% str_extract('[0-9]{7}')
    print(cod_muni)

    # Rodar se arquivo já não estiver sido convertido em .gpkg
    out_gpkg <- sprintf('%s/%s_v%s.gpkg', out_folder2, cod_muni, ano)
    if (!file.exists(out_gpkg)) {
      arq_face <- read_sf(arq, int64_as_string = TRUE)
      arq_face <- st_make_valid(arq_face)
      st_write(arq_face, out_gpkg, driver = 'GPKG', append = FALSE)
    }
  }
}


