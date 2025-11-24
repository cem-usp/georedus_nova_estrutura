# Baixa e descompacta arquivos de faces de logradouros do Censo 2010 do IBGE
# para, em seguida, juntar os shapefiles das cidades em um arquivo único

# Para rodar este script, precisa baixar o arquivo com os códigos por cod_município em:
# https://www.ibge.gov.br/geociencias/organizacao-do-territorio/malhas-territoriais/28971-base-de-faces-de-logradouros-do-brasil.html?edicao=29001
# De 2010: composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls
#
library('tidyverse')
library('tidylog')
library('readxl')
library('sf')
library('mapview')

# Estrutura de pastas e arquivos
ano <- '2010'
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
arqs <- sprintf('%s/%s/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces, ano)
arqs <- read_excel(arqs, col_types = 'text')
# arqs %>% select(Arquivo)

# arqs %>% group_by(UF) %>% tally() %>% mutate(perc = round(n/sum(n)*100, 1)) %>% arrange(-n)
# arqs %>% filter(UF == 'GO')

# ------------------------------------------------------------------------------
# Baixar e descompactar arquivos CENSO 2010 - Faces de Logradouros
# ------------------------------------------------------------------------------

# São Paulo
# arqs <- arqs %>% filter(Município == '3550308')
# arqs <- arqs %>% filter(str_starts(Município, '35'))
# arqs <- arqs %>% filter(str_starts(Município, '31'))

# Puxar arquivos .zip do site do IBGE - versão 2010
base_url <- 'https://geoftp.ibge.gov.br/recortes_para_fins_estatisticos/malha_de_setores_censitarios/censo_2010/base_de_faces_de_logradouros_versao_2010'

# Puxar as bases de dados
for (cod_muni in arqs$Arquivo) {
  # cod_muni <- arqs$Arquivo[1]
  # cod_muni <- '35503085200'

  # Criar pasta para guardar dados
  cod_uf <- str_sub(cod_muni, 1, 2)
  uf    <- arqs %>% filter(Arquivo == cod_muni) %>% select(UF) %>% pull()
  munic <- arqs %>% filter(Arquivo == cod_muni) %>% select(`Nome Município`) %>% pull()
  print(sprintf('%s - %s - %s', uf, cod_muni, munic))

  # Baixar somente se arquivo ainda não existir na pasta
  out_folder1 <- sprintf('%s/%s', pasta_zips, cod_uf)
  if (!dir.exists(out_folder1)) { dir.create(out_folder1, showWarnings = FALSE) }
  zip_file <- sprintf('%s/%s.zip', out_folder1, cod_muni)

  if (!file.exists(zip_file)) {
    url <- sprintf('%s/%s/%s.zip', base_url, uf, cod_muni)

    # Puxar tamanho do arquivo de download
    response <- httr::HEAD(url)
    download_size <- httr::headers(response)[["Content-Length"]]

    # Baixar arquivo
    result <- try({ download.file(url, zip_file)} , silent = FALSE)

    # Comparar tamanhos previsto x efetivamente baixado - se forem diferentes,
    # registrar em um arquivo de log
    if (file.size(zip_file) != download_size) {
      download_error <- data.frame(erro_download = cod_muni)
      out_file <- sprintf('%s/%s/log_download_arquivos.csv', pasta_faces, ano)
      if (file.exists(out_file)) {
        write_delim(download_error, out_file, delim = ';', append = TRUE)
      } else {
        write_delim(download_error, out_file, delim = ';', append = FALSE)
      }
    }


  }

  # Se arquivo ainda não tiver sido descompactado, descompactar
  out_folder2 <- sprintf('%s/%s', pasta_shps, cod_uf)
  if (!dir.exists(out_folder2)) { dir.create(out_folder2, showWarnings = FALSE) }
  shp_file <- sprintf('%s/%s_face.shp', out_folder2, cod_muni)
  if (!file.exists(shp_file)) {
    # Tentar descompactar com unzip() vai dar erro devido ao uso de encodings
    # inválidos dentro dos arquivos do IBGE. O 7z consegue fazer isso no linux.
    # Em outros sistemas, deve ser possível fazer isso com o pacote 'archive':
    # https://github.com/r-lib/archive
    if (version$os == 'linux-gnu') {
      unzip_string <- sprintf('/usr/bin/7z x -o%s -y %s', out_folder2, zip_file)
    } else if (version$os == 'darwin17.0') {
      unzip_string <- sprintf('/Volumes/Macintosh\\ HD/Users/renataeflavio/Downloads/programas/7z2301-mac/7zz x -o%s -y %s', str_replace(out_folder2, ' ', '\\\\ '), str_replace(zip_file, ' ', '\\\\ '))
    }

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
# Juntar shapes por municípios - Faces de Logradouros (versão arquivos 2010)
# ------------------------------------------------------------------------------

# Pegar códigos de municípios
munics <- arqs %>% select(COD_MUN = Município) %>% distinct()

# Juntar shapefile por cidade em arquivo .gpkg
detach("package:tidylog")
for (cod_muni in munics$COD_MUN) {
  # cod_muni <- munics$COD_MUN[1]
  # cod_muni <- '3550308' # SP
  # cod_muni <- '1500800'
  # print(cod_muni)

  # Definir arquivos relativos ao cod_município
  cod_uf <- str_sub(cod_muni, 1, 2)
  cods_munic <- arqs %>% filter(Município == cod_muni)
  uf         <- cods_munic %>% select(UF) %>% distinct() %>% pull()
  munic <- arqs %>% filter(Município == cod_muni) %>% select(`Nome Município`) %>% distinct() %>% pull()
  # pasta_shps <- sprintf('%s/01_SHPS/%s', pasta_faces, uf)

  print(sprintf('%s - %s - %s', cod_muni, uf, munic))

  # Rodar somente se .gpkg ainda não existir
  out_folder3 <- sprintf('%s/%s', pasta_gpkg, cod_uf)
  if (!dir.exists(out_folder3)) { dir.create(out_folder3, showWarnings = FALSE) }
  out_gpkg <- sprintf('%s/%s_v%s.gpkg', out_folder3, cod_muni, ano)
  if (!file.exists(out_gpkg)) {

    # Abrir arquivos de face de logradouro e juntar em um dataframe sf único
    out_folder2 <- sprintf('%s/%s', pasta_shps, cod_uf)
    pattern_f <- sprintf('%s...._face\\.shp$', cod_muni)
    arqs_face <- list.files(out_folder2, pattern = pattern_f, full.names = TRUE)

    # Se não há faces de quadra registrar em log e pular
    if (identical(arqs_face, character(0))) {
      erro_face <- data.frame(erro_face = cod_muni)
      out_file2 <- sprintf('%s/log_munics_sem_face_logradouro.csv', pasta_gpkg)
      if (file.exists(out_file2)) {
        write_delim(erro_face, out_file2, delim = ';', append = TRUE)
      } else {
        write_delim(erro_face, out_file2, delim = ';', append = FALSE)
      }
      next
    }

    # Se há, abri-las e continuar
    arqs_face <- map_df(arqs_face, read_sf, int64_as_string = TRUE)

    # Abrir arquivos de setor censitário e juntar em um dataframe sf único
    pattern_set <- sprintf('%s...._setor\\.shp$', cod_muni)
    arqs_set <- list.files(out_folder2, pattern = pattern_set, full.names = TRUE)
    arqs_set <- map_df(arqs_set, read_sf, int64_as_string = TRUE)

    # Precisamos somente do id e da classificação urbano/rural
    arqs_set <- arqs_set %>% select(CD_SETOR = CD_GEOCODI, TIPO)

    # Fazer um join espacial para pegar esses dois atributos dos shapes de setor
    arqs_face <- st_make_valid(arqs_face)
    arqs_set  <- st_make_valid(arqs_set)

    # O passo abaixo é para criar o código de setor censitário CD_SETOR_JOINED
    # nas faces de logradouro que não o possuem - só vai ser utilizado ser for
    # fazer aproximação do ponto do viário considerando as faces de logradouro
    # dentro de um mesmo setor censitário.
    # TODO: Largest = TRUE para pegar atributos da área de sobreposição dominante - o
    # problema é que leva uma eternidade para rodar... =/
    # arqs_joined <- st_join(arqs_face, arqs_set, largest = TRUE) %>% filter(!st_is_empty(.))
    # Para ver um dos erros que usar como largest = FALSE causa, ver em Marsilac, SP,
    # uma linha extensa que sai do setor 355030852000021 e recebe o CD_SETOR_JOINED
    # de 355030852000021 quando, na verdade, deveria ser do setor 355030852000007
    arqs_joined <- st_join(arqs_face, arqs_set, largest = FALSE) %>% filter(!st_is_empty(.))

    # CD_SETOR_JOINED é o código de setor original, caso exista, ou o do shape de
    # setores censitários
    arqs_joined <-
      arqs_joined %>%
      mutate(CD_SETOR_JOINED = ifelse(is.na(CD_SETOR.x), CD_SETOR.y, CD_SETOR.x)) %>%
      relocate(c(TIPO, CD_SETOR_JOINED), .before = 'geometry') %>%
      rename(CD_SETOR = CD_SETOR.x) %>%
      select(-CD_SETOR.y)

    # Garantir que o resultado é uma multiline em vez de um conjunto de geometries
    if (st_geometry_type(arqs_joined, by_geometry = FALSE) != 'MULTILINESTRING') {
      arqs_joined <- arqs_joined %>% st_cast('MULTILINESTRING')
    }

    # Gravar resultados
    # mapview(arqs_joined)
    st_write(arqs_joined, out_gpkg, driver = 'GPKG', append = FALSE)

  }

}



