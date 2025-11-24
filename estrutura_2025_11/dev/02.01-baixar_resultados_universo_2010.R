# Baixa e descompacta todos os arquivos de resultado do universo do CENSO 2010

library('tidyverse')
library('tidylog')


# Estrutura de pastas e arquivos
ano <- '2010'
pasta_base     <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_univ     <- sprintf('%s/resultados_universo/%s', pasta_base, ano)
pasta_uni_zips <- sprintf('%s/00_ZIPS', pasta_univ)
pasta_uni_arqs <- sprintf('%s/01_ARQS', pasta_univ)
dir.create(pasta_uni_zips, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_uni_arqs, recursive = TRUE, showWarnings = FALSE)

# Por serem arquivos grandes, o limite padrão de 60 segundos precisa aumentar
# getOption("timeout")
options(timeout = 1000)

# Listagem de todas as UFs
ufs <- c('AC', 'AL', 'AM', 'AP', 'BA', 'CE', 'DF', 'ES', 'GO', 'MA', 'MG',
         'MS', 'MT', 'PA', 'PB', 'PE', 'PI', 'PR', 'RJ', 'RN', 'RO', 'RR',
         'RS', 'SC', 'SE', 'TO', 'SP_Capital', 'SP_Exceto_Capital')


# ------------------------------------------------------------------------------
# Baixar e descompactar arquivos CENSO 2010
# ------------------------------------------------------------------------------

# Puxar arquivos .zip do site do IBGE - versão 2010
base_url <- 'https://ftp.ibge.gov.br/Censos/Censo_Demografico_2010/Resultados_do_Universo/Agregados_por_Setores_Censitarios'

# Puxar as bases de dados - exceto SP
for (uf in ufs) {
  # uf <- ufs[1]
  print(uf)

  # Baixar somente se arquivo ainda não existir na pasta
  zip_file <- sprintf('%s/%s_20231030.zip', pasta_uni_zips, uf)

  if (!file.exists(zip_file)) {
    url <- sprintf('%s/%s_20231030.zip', base_url, uf)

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

  # Descompactar todos os arquivos
  # Tentar descompactar com unzip() vai dar erro devido ao uso de encodings
  # inválidos dentro dos arquivos do IBGE. O 7z consegue fazer isso no linux.
  # Em outros sistemas, deve ser possível fazer isso com o pacote 'archive':
  # https://github.com/r-lib/archive
  if (version$os == 'linux-gnu') {
    unzip_string <- sprintf('/usr/bin/7z x -o%s -y %s', pasta_uni_arqs, zip_file)
  } else if (version$os == 'darwin17.0') {
    unzip_string <- sprintf('/Volumes/Macintosh\\ HD/Users/renataeflavio/Downloads/programas/7z2301-mac/7zz x -o%s -y %s', str_replace(pasta_uni_arqs, ' ', '\\\\ '), str_replace(zip_file, ' ', '\\\\ '))
  }

  system(unzip_string)

}
