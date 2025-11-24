# Baixa e descompacta todos os arquivos de resultado do universo do CENSO 2022
# https://www.ibge.gov.br/estatisticas/sociais/populacao/22827-censo-demografico-2022.html?edicao=41852&t=resultados

library('tidyverse')
library('tidylog')


# Estrutura de pastas e arquivos
ano <- '2022'
pasta_base     <- './dados_brutos/Base_GtsRegionais/Arquivos_CENSO'
pasta_univ     <- sprintf('%s/resultados_universo/%s', pasta_base, ano)
pasta_uni_zips <- sprintf('%s/00_ZIPS', pasta_univ)
pasta_uni_arqs <- sprintf('%s/01_ARQS', pasta_univ)
dir.create(pasta_uni_zips, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_uni_arqs, recursive = TRUE, showWarnings = FALSE)

# Por serem arquivos grandes, o limite padrão de 60 segundos precisa aumentar
# getOption("timeout")
options(timeout = 1000)


# ------------------------------------------------------------------------------
# Baixar e descompactar arquivos CENSO 2022
# ------------------------------------------------------------------------------

# !!!
# Em abril de 2025, foram incluídos dados de entorno dos domicílios, 
# https://ftp.ibge.gov.br/Censos/Censo_Demografico_2022/Agregados_por_Setores_Censitarios_Caracteristicas_urbanisticas_do_entorno_dos_domicilios/Agregados_por_Setor_csv/
# Porém, dada a digitação do nome do arquivo com acentuação, optamos por ora pelo dowload
# manual do arquivo .csv por domicílio. Incluir na pasta o .zip

# Puxar arquivos .zip do site do IBGE - versão 2022
# base_url <- 'https://ftp.ibge.gov.br/Censos/Censo_Demografico_2022/Agregados_por_Setores_Censitarios/Agregados_por_Setor_xlsx/'
# Arquivos em .csv são um pouco maiores, mas mais fáceis de abrir depois
base_url <- 'https://ftp.ibge.gov.br/Censos/Censo_Demografico_2022/Agregados_por_Setores_Censitarios/Agregados_por_Setor_csv/'

arqs <- c(
  'Agregados_por_setores_alfabetizacao_BR.zip',
  'Agregados_por_setores_basico_BR_20250417.zip',
  'Agregados_por_setores_caracteristicas_domicilio1_BR.zip',
  'Agregados_por_setores_caracteristicas_domicilio2_BR_20250417.zip',
  'Agregados_por_setores_caracteristicas_domicilio3_BR_20250417.zip',
  'Agregados_por_setores_cor_ou_raca_BR.zip',
  'Agregados_por_setores_demografia_BR.zip',
  'Agregados_por_setores_domicilios_indigenas_BR.zip',
  'Agregados_por_setores_domicilios_quilombolas_BR.zip',
  'Agregados_por_setores_obitos_BR.zip',
  'Agregados_por_setores_parentesco_BR.zip',
  'Agregados_por_setores_pessoas_indigenas_BR.zip',
  'Agregados_por_setores_pessoas_quilombolas_BR.zip'
  )

for (arq in arqs) {
  # arq <- arqs[12]
  print(arq)

  # Baixar somente se arquivo ainda não existir na pasta
  zip_file <- sprintf('%s/%s', pasta_uni_zips, arq)

  if (!file.exists(zip_file)) {
    url <- sprintf('%s/%s', base_url, arq)

    # Puxar tamanho do arquivo de download
    response <- httr::HEAD(url)
    download_size <- httr::headers(response)[["Content-Length"]]

    result <- try({ download.file(url, zip_file)} , silent = FALSE)

    # Comparar tamanhos previsto x efetivamente baixado - se forem diferentes,
    # registrar em um arquivo de log
    if (file.size(zip_file) != download_size) {
      download_error <- data.frame(erro_download = uf, tipo = 'universo (zip)')
      out_file <- sprintf('%s/erros_download_arquivos.csv', pasta_univ)
      if (file.exists(out_file)) {
        write_delim(download_error, out_file, delim = ';', append = TRUE)
      } else {
        write_delim(download_error, out_file, delim = ';', append = FALSE)
      }
      # Remover arquivo com erro
      file.remove(zip_file)
    }
  }
  
  # Adotando solução mais simplificada de unzip por ora.
  # Abaixo solução de descompactação levando em consideração
  # características de sistema operacional.
  # Unzip foi diretamente testado em macos (Sequoia 15.5) e
  # windows, funcionou corretamente.
  unzip(zipfile = zip_file, exdir = pasta_uni_arqs)
 
  # # Descompactar todos os arquivos
  # # Tentar descompactar com unzip() vai dar erro devido ao uso de encodings
  # # inválidos dentro dos arquivos do IBGE. O 7z consegue fazer isso no linux.
  # # Em outros sistemas, deve ser possível fazer isso com o pacote 'archive':
  # # https://github.com/r-lib/archive
  # if (Sys.info()['sysname'] == 'Windows') {
  #   unzip(zipfile = zip_file, exdir = pasta_uni_arqs)
  # } else if (version$os == 'linux-gnu') {
  #   unzip_string <- sprintf('/usr/bin/7z x -o%s -y %s', pasta_uni_arqs, zip_file)
  #   system(unzip_string)
  # } else if (version$os == 'darwin17.0') {
  #   unzip_string <- sprintf('/Volumes/Macintosh\\ HD/Users/renataeflavio/Downloads/programas/7z2301-mac/7zz x -o%s -y %s',
  #                           str_replace(pasta_uni_arqs, ' ', '\\\\ '),
  #                           str_replace(zip_file, ' ', '\\\\ '))
  #   system(unzip_string)
  # }
  # 
  # system(unzip_string)
}


