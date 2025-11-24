# Baixa e descompacta arquivos de setores censitários do IBGE para o ano de 2010

# Para rodar este script, precisa baixar o arquivo com os códigos por cod_município em:
# https://www.ibge.gov.br/geociencias/organizacao-do-territorio/malhas-territoriais/28971-base-de-faces-de-logradouros-do-brasil.html?edicao=29001
# De 2010: composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls


library('tidyverse')
library('tidylog')
library('readxl')
library('data.table')
library('sf')
library('mapview')

# Estrutura de pastas e arquivos
ano <- '2010'
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros', pasta_base)
pasta_setores <- sprintf('%s/setores_censitarios', pasta_base)
pasta_set_zips <- sprintf('%s/%s/00_ZIPS', pasta_setores, ano)
pasta_set_shps <- sprintf('%s/%s/01_SHPS', pasta_setores, ano)
pasta_set_gpkg <- sprintf('%s/%s/02_GPKG', pasta_setores, ano)
pasta_set_cent_gpkg <- sprintf('%s/CENTROIDES', pasta_set_gpkg)
dir.create(pasta_set_zips, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_set_shps, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_set_cent_gpkg, recursive = TRUE, showWarnings = FALSE)

# Por serem arquivos grandes, o limite padrão de 60 segundos precisa aumentar
# getOption("timeout")
options(timeout = 1000)


# Listagem de municípios
arqs <- sprintf('%s/%s/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces, ano)
arqs <- read_excel(arqs, col_types = 'text')
# arqs %>% select(Arquivo)

# Estados para baixar as faces de logradouros
ufs <- arqs %>% select(UF) %>% distinct() %>% arrange(UF)

# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------

# Retornar centróide caso dentro do polígono ou st_point_on_surface() caso contrário
# https://stackoverflow.com/questions/52522872/r-sf-package-centroid-within-polygon
centroide_no_poligono <- function(poly) {

  # Checar se centróide está dentro do polígono
  centroid <- poly %>% st_centroid()
  in_poly  <- st_within(centroid, poly, sparse = FALSE)[[1]]

  # Se estiver, retorná-lo
  if (in_poly) {
    return(centroid)
  } else {
    # Se não, calcular um point on surface e retorná-lo
    centroid_in_poly <- st_point_on_surface(poly)
    return(centroid_in_poly)
  }

}


# ------------------------------------------------------------------------------
# Baixar e descompactar arquivos CENSO 2010 - Setores censitários
# ------------------------------------------------------------------------------

# Puxar arquivos .zip do site do IBGE - versão 2010
base_url <- 'https://geoftp.ibge.gov.br/organizacao_do_territorio/malhas_territoriais/malhas_de_setores_censitarios__divisoes_intramunicipais/censo_2010/setores_censitarios_shp'

# Puxar as bases de dados
for (uf in ufs$UF) {
  # uf <- ufs$UF[9]
  print(uf)

  # Baixar somente se arquivo ainda não existir na pasta
  zip_file <- sprintf('%s/%s_setores_censitarios.zip', pasta_set_zips, tolower(uf))

  if (!file.exists(zip_file)) {
    url <- sprintf('%s/%s/%s_setores_censitarios.zip', base_url, tolower(uf), tolower(uf))

    # Goiás tem um espaço na URL
    if (uf == 'GO') {
      url <- sprintf('%s/%s/%s_setores _censitarios.zip', base_url, tolower(uf), tolower(uf))
      url <- url %>% str_replace(' ', '%20')
    }

    # Puxar tamanho do arquivo de download
    response <- httr::HEAD(url)
    download_size <- httr::headers(response)[["Content-Length"]]

    result <- try({ download.file(url, zip_file)} , silent = FALSE)

    # Comparar tamanhos previsto x efetivamente baixado
    # TODO: Criar arquivo de log para registrar arquivos de tamanhos diferentes
    if (file.size(zip_file) != download_size) {
      print('ATENÇÃO')
    }

  }

  # Descompactar todos os arquivos
  # Tentar descompactar com unzip() vai dar erro devido ao uso de encodings
  # inválidos dentro dos arquivos do IBGE. O 7z consegue fazer isso no linux.
  # Em outros sistemas, deve ser possível fazer isso com o pacote 'archive':
  # https://github.com/r-lib/archive
  if (version$os == 'linux-gnu') {
    unzip_string <- sprintf('/usr/bin/7z x -o%s -y %s', pasta_set_shps, zip_file)
  } else if (version$os == 'darwin17.0') {
    unzip_string <- sprintf('/Volumes/Macintosh\\ HD/Users/renataeflavio/Downloads/programas/7z2301-mac/7zz x -o%s -y %s', str_replace(pasta_set_shps, ' ', '\\\\ '), str_replace(zip_file, ' ', '\\\\ '))
  }

  system(unzip_string)

}


# ------------------------------------------------------------------------------
# Transformar SHPs em GPKGs municípios e gerar centróides - Setores Censitários
# ------------------------------------------------------------------------------

for (uf in ufs$UF) {
  # uf <- ufs$UF[21]
  print(uf)

  # Puxar código da UF
  cod_uf <- arqs %>% filter(UF == uf) %>% mutate(UFCOD = str_sub(Município, 1, 2))
  cod_uf <- cod_uf %>% select(UFCOD) %>% distinct() %>% pull()

  # Rodar somente se .gpkg ainda não existir
  out_gpkg <- sprintf('%s/%s_setores_censitarios.gpkg', pasta_set_gpkg, cod_uf)
  if (!file.exists(out_gpkg)) {

    # Abrir arquivos de setores censitários
    pattern_f <- sprintf('^%sSEE250GC_SIR.shp$', cod_uf)
    arqs_set  <- list.files(pasta_set_shps, pattern = pattern_f, full.names = TRUE)
    arqs_set  <- read_sf(arqs_set, int64_as_string = TRUE)
    # head(arqs_set)

    # Gravar sf
    st_write(arqs_set, out_gpkg, driver = 'GPKG', delete_dsn = TRUE)

  }

}


# ------------------------------------------------------------------------------
# Gerar centróides dos Setores Censitários (Demora 3h20 para rodar)
# ------------------------------------------------------------------------------

detach("package:tidylog")
start_run <- Sys.time()
for (uf in ufs$UF) {
  # uf <- ufs$UF[21]
  print(uf)

  # Puxar código da UF
  cod_uf <- arqs %>% filter(UF == uf) %>% mutate(UFCOD = str_sub(Município, 1, 2))
  cod_uf <- cod_uf %>% select(UFCOD) %>% distinct() %>% pull()

  # Definir arquivo de saída por estado
  out_csv <- sprintf('%s/%s_centroides_setores.csv', pasta_set_cent_gpkg, cod_uf)

  # Abrir setores censitários
  setores <- sprintf('%s/%s_setores_censitarios.gpkg', pasta_set_gpkg, cod_uf)
  setores <- read_sf(setores, int64_as_string = TRUE)
  setores <- setores %>% select(CD_GEOCODI) %>% arrange(CD_GEOCODI)
  setores <- setores %>% st_make_valid()
  # head(setores)

  # Vai ter que ser um a um, para a função centroide_no_poligono() reconhecer
  # que o ponto está mesmo dentro do setor censitário
  for (setor in setores$CD_GEOCODI) {
    # setor <- '355030852000021'
    # print(setor)

    # Calcular centróide ou st_point_on_surface para setores côncavos
    centroides_set <- centroide_no_poligono(setores[setores$CD_GEOCODI == setor,])

    # Transformar coordenadas em colunas
    centroides_set <- centroides_set %>% mutate(lat = st_coordinates(geom)[,2],
                                                lon = st_coordinates(geom)[,1])
    centroides_set <- centroides_set %>% st_drop_geometry()

    # Gravar resultados
    if (file.exists(out_csv)) {
      fwrite(centroides_set, out_csv, sep = ';', append = TRUE)
    } else {
      fwrite(centroides_set, out_csv, sep = ';', append = FALSE)
    }

    rm(centroides_set)
  }

  rm(cod_uf, out_csv, setores)
}

# Quanto tempo demorou para rodar?
(end_run <- Sys.time() - start_run)