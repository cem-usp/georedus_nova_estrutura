# Baixa e descompacta arquivos de setores censitários do IBGE
# https://www.ibge.gov.br/geociencias/organizacao-do-territorio/malhas-territoriais/26565-malhas-de-setores-censitarios-divisoes-intramunicipais.html?edicao=39501&t=downloads
#
# # Para rodar este script, precisa baixar o arquivo com os códigos por cod_município em:
# https://www.ibge.gov.br/geociencias/organizacao-do-territorio/malhas-territoriais/28971-base-de-faces-de-logradouros-do-brasil.html?edicao=29001
# De 2010: composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls

library('tidyverse')
library('tidylog')
library('readxl')
library('data.table')
library('sf')
library('mapview')

# Estrutura de pastas e arquivos
ano <- '2022'
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros', pasta_base)
# pasta_faces   <- sprintf('%s/faces_logradouros', pasta_base)
pasta_setores <- sprintf('%s/setores_censitarios', pasta_base)
pasta_set_gpkg <- sprintf('%s/%s/02_GPKG', pasta_setores, ano)
pasta_set_cent_gpkg <- sprintf('%s/CENTROIDES', pasta_set_gpkg)
dir.create(pasta_set_cent_gpkg, recursive = TRUE, showWarnings = FALSE)

# Por serem arquivos grandes, o limite padrão de 60 segundos precisa aumentar
# getOption("timeout")
options(timeout = 1000)


# Listagem de municípios
arqs <- sprintf('%s/2010/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces)
arqs <- read_excel(arqs, col_types = 'text') %>% mutate(COD_UF = str_sub(Município, 1, 2), .before = 1)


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

# Estados para baixar os setores censitários
ufs <- arqs %>% select(COD_UF) %>% distinct() %>% arrange(COD_UF)


base_url <- 'https://geoftp.ibge.gov.br/organizacao_do_territorio/malhas_territoriais/malhas_de_setores_censitarios__divisoes_intramunicipais/censo_2022_preliminar/setores/gpkg/UF'

# Puxar as bases de dados
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[4]
  print(cod_uf)

  # Puxar arquivos .gpkg do site do IBGE - versão preliminar 2022
  sigla_uf <- arqs %>% filter(COD_UF == cod_uf) %>% select(SIGLA_UF = UF) %>% distinct()
  
  # Baixar somente se arquivo ainda não existir na pasta - para manter o padrão
  # de 2010, o nome do arquivo vai levar o cod_uf em vez da sigla_uf original
  gpkg_file <- sprintf('%s/%s_Malha_Preliminar_2022.gpkg', pasta_set_gpkg, cod_uf)

  if (!file.exists(gpkg_file)) {
    url <- sprintf('%s/%s/%s_Malha_Preliminar_2022.gpkg', base_url, sigla_uf, sigla_uf)

    # Puxar tamanho do arquivo de download
    response <- httr::HEAD(url)
    download_size <- as.numeric(httr::headers(response)[["Content-Length"]])

    result <- try({ download.file(url, gpkg_file, mode = "wb")} , silent = FALSE)

    # Comparar tamanhos previsto x efetivamente baixado - se forem diferentes,
    # registrar em um arquivo de log
    if (file.size(gpkg_file) != download_size) {
      download_error <- data.frame(erro_download = cod_uf, tipo = 'setor censitário (gkpg)')
      out_file <- sprintf('%s/%s/erros_download_arquivos.csv', pasta_setores, ano)
      if (file.exists(out_file)) {
        write_delim(download_error, out_file, delim = ';', append = TRUE)
      } else {
        write_delim(download_error, out_file, delim = ';', append = FALSE)
      }
      # Remover arquivo com erro
      file.remove(gpkg_file)
    }

  }
  

}


# ------------------------------------------------------------------------------
# Gerar centróides dos Setores Censitários (Demora 3h20 para rodar)
# ------------------------------------------------------------------------------

# Estados para baixar os setores censitários
# ufs <- munics %>% mutate(COD_UF = str_sub(COD_MUN, 1, 2)) %>% select(COD_UF) %>% distinct() %>% arrange(COD_UF)
# ufs <- ufs %>% slice(17:18)

detach("package:tidylog")
start_run <- Sys.time()
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[1]
  print(cod_uf)

  # Definir arquivo de saída por estado
  out_csv <- sprintf('%s/%s_centroides_setores.csv', pasta_set_cent_gpkg, cod_uf)

  # Abrir setores censitários
  setores <- sprintf('%s/%s_Malha_Preliminar_2022.gpkg', pasta_set_gpkg, cod_uf)
  setores <- read_sf(setores, int64_as_string = TRUE)
  setores <- setores %>% select(CD_SETOR) %>% arrange(CD_SETOR)
  setores <- setores %>% st_make_valid()
  # head(setores)

  # Vai ter que ser um a um, para a função centroide_no_poligono() reconhecer
  # que o ponto está mesmo dentro do setor censitário
  for (setor in setores$CD_SETOR) {
    # setor <- '355030852000021'
    # print(setor)

    # Calcular centróide ou st_point_on_surface para setores côncavos
    centroides_set <- centroide_no_poligono(setores[setores$CD_SETOR == setor,])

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


# Garantir que não há linhas repetidas
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[1]
  print(cod_uf)

  # Definir arquivo de saída por estado
  out_csv <- sprintf('%s/%s_centroides_setores.csv', pasta_set_cent_gpkg, cod_uf)
  this <- read_delim(out_csv, delim = ';', col_types = cols(.default = "c"))
  this <- this %>% distinct()

  write_delim(this, out_csv, delim = ';')
}
