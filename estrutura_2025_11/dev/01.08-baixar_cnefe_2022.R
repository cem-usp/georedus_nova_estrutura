# Baixa arquivos do CNEFE do Censo 2022 em arquivo único por estado, descompacta
# e reduz o TXT original pegando somente as colunas de interesse e, finalmente,
# filtra somente os municípios selecionados

# Link dos arquivos do CNEFE no IBGE
# https://www.ibge.gov.br/estatisticas/sociais/populacao/38734-cadastro-nacional-de-enderecos-para-fins-estatisticos.html?edicao=38735&t=downloads


library('tidyverse')
library('tidylog')
library('readxl')

# Definir ano do Censo IBGE
ano <- '2022'

# Estrutura de pastas e arquivos
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros', pasta_base)
pasta_cnefe   <- sprintf('%s/CNEFE/CENSO_%s', pasta_base, ano)
pasta_c_zips  <- sprintf('%s/00_ZIPS', pasta_cnefe)
pasta_c_csvs  <- sprintf('%s/01_CSVS', pasta_cnefe)
pasta_c_csv_s <- sprintf('%s/02_CSVS_SHORT', pasta_cnefe)
dir.create(pasta_c_zips, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_c_csvs, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_c_csv_s, recursive = TRUE, showWarnings = FALSE)

# Por serem arquivos grandes, o limite padrão de 60 segundos precisa aumentar
# getOption("timeout")
options(timeout = 1000)


# Listagem de municípios
arqs   <- sprintf('%s/2010/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces)
arqs   <- read_excel(arqs, col_types = 'text') %>% mutate(COD_UF = str_sub(Município, 1, 2), .before = 1)
ufs    <- arqs %>% select(COD_UF, SIGLA_UF = UF) %>% distinct() %>% arrange(COD_UF)

# munics <-
#   arqs %>%
#   select(COD_MUN = Município, NOME_MUN = `Nome Município`) %>%
#   mutate(NOME_MUN = toupper(NOME_MUN)) %>%
#   distinct() %>%
#   arrange(COD_MUN)


# ------------------------------------------------------------------------------
# Baixar arquivos CNEFE por UF
# ------------------------------------------------------------------------------

# Puxar arquivos .zip do site do IBGE
base_url <- 'https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2022/Arquivos_CNEFE/CSV/UF'

# Puxar as bases de dados
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[4]
  uf <- ufs %>% filter(COD_UF == cod_uf) %>% select(SIGLA_UF) %>% pull()
  print(sprintf('%s - %s', cod_uf, uf))

  # Baixar somente se arquivo ainda não existir na pasta
  zip_file <- sprintf('%s/%s_%s.zip', pasta_c_zips, cod_uf, uf)

  if (!file.exists(zip_file)) {
    url <- sprintf('%s/%s_%s.zip', base_url, cod_uf, uf)

    # Puxar tamanho do arquivo de download
    response <- httr::HEAD(url)
    download_size <- httr::headers(response)[["Content-Length"]]

    result <- try({ download.file(url, zip_file)} , silent = FALSE)

    # Comparar tamanhos previsto x efetivamente baixado - se forem diferentes,
    # registrar em um arquivo de log
    if (file.size(zip_file) != download_size) {
      download_error <- data.frame(erro_download = cod_uf, tipo = 'cnefe (zip)')
      out_file <- sprintf('%s/erros_download_arquivos.csv', pasta_cnefe)
      if (file.exists(out_file)) {
        write_delim(download_error, out_file, delim = ';', append = TRUE)
      } else {
        write_delim(download_error, out_file, delim = ';', append = FALSE)
      }
      # Remover arquivo com erro
      file.remove(zip_file)
    }

  }


  # Se arquivo ainda não tiver sido descompactado, descompactar
  csv_file <- sprintf('%s/%s_%s.csv', pasta_c_csvs, cod_uf, uf)
  if (!file.exists(csv_file)) {
    # Tentar descompactar com unzip() vai dar erro devido ao uso de encodings
    # inválidos dentro dos arquivos do IBGE. O 7z consegue fazer isso no linux.
    # Em outros sistemas, deve ser possível fazer isso com o pacote 'archive':
    # https://github.com/r-lib/archive
    if (Sys.info()['sysname'] == 'Windows') {
      unzip(zipfile = zip_file, exdir = pasta_c_csvs)
    } else if (version$os == 'linux-gnu') {
      unzip_string <- sprintf('/usr/bin/7z x -o%s %s', pasta_c_csvs, zip_file)
      system(unzip_string)
    } else if (version$os == 'darwin17.0') {
      unzip_string <- sprintf('/Volumes/Macintosh\\ HD/Users/renataeflavio/Downloads/programas/7z2301-mac/7zz x -o%s %s',
                              str_replace(pasta_c_csvs, ' ', '\\\\ '),
                              str_replace(zip_file, ' ', '\\\\ '))
      system(unzip_string)
    }
}
}

# # Checar se todos os arquivos foram baixados e descompactados
# for (cod_uf in ufs$COD_UF) {
#   # cod_uf <- ufs$COD_UF[2]
#   uf <- ufs %>% filter(COD_UF == cod_uf) %>% select(SIGLA_UF) %>% pull()
#
#   # Se arquivo .zip não estiver na pasta, avisar:
#   zip_file <- sprintf('%s/%s_%s.zip', pasta_c_zips, cod_uf, uf)
#   if (!file.exists(zip_file)) {
#     print(sprintf('Arquivo ZIP faltante: %s - %s', uf, cod_uf))
#
#   }
#
#   # Se arquivo shp ainda não tiver sido descompactado, avisar
#   csv_file <- sprintf('%s/%s.txt', pasta_c_csvs, cod_uf)
#   if (!file.exists(csv_file)) {
#     print(sprintf('Arquivo TXT faltante: %s - %s', uf, cod_uf))
#
#   }
#
# }


# ------------------------------------------------------------------------------
# Filtrar somente CNEFE de municípios de interesse
# ------------------------------------------------------------------------------

# Arquivos resumidos a serem processados
arqs <- data.frame(arqs = list.files(pasta_c_csvs, pattern = '^[0-9]{2}_[A-Z]{2}\\.csv$', full.names = TRUE, recursive = FALSE))

for (arq in arqs$arqs) {
  # arq <- arqs$arqs[1]
  print(arq)

  # Definir arquivo de saída
  out_arq <- str_replace(arq, '\\.csv', '_short.csv') %>% str_replace('01_CSVS', '02_CSVS_SHORT')

  # Rodar somente se arquivo não existir
  if (!file.exists(out_arq)) {
    # Ler arquivo, já separando e renomeando colunas de interesse
    cnefe <- read_delim(arq, delim = ';', col_types = cols(.default = "c"),
                        col_select = c(ID = COD_UNICO_ENDERECO,
                                       # COD_UF,
                                       COD_MUN = COD_MUNICIPIO,
                                       # COD_DISTRITO,
                                       # COD_SUBDISTRITO,
                                       COD_SETOR,
                                       LGR_TIPO    = NOM_TIPO_SEGLOGR,
                                       LGR_TITULO  = NOM_TITULO_SEGLOGR,
                                       LGR_NOME    = NOM_SEGLOGR,
                                       LGR_NUM     = NUM_ENDERECO,
                                       LGR_NUM_MOD = DSC_MODIFICADOR,
                                       LATITUDE,
                                       LONGITUDE,
                                       NV_GEO_COORD,
                                       COD_ESPECIE,
                                       DSC_ESTAB = DSC_ESTABELECIMENTO,
                                       COD_ESTAB = COD_INDICADOR_ESTAB_ENDERECO,
                                       COD_TIPO  = COD_TIPO_ESPECI,
                                       NUM_QUADRA,
                                       NUM_FACE,
                                       CEP))

    # Manter somente municípios de interesse
    # cnefe <- cnefe %>% filter(COD_MUN %in% munics$COD_MUN) %>% select(-COD_MUN)

    # Remover trailing spaces e inserir NA onde valor é espaço vazio ('')
    cnefe <- cnefe %>% mutate(across(everything(), ~ str_trim(.x, side = 'right')),
                              across(everything(), ~ ifelse(. == '', as.character(NA), .)))

    # Gravar resultados
    write_delim(cnefe, out_arq, delim = ';')

    # Limpar ambiente e liberar espaço
    file.remove(arq)
    rm(cnefe)
    gc(T)
  }

}


# ------------------------------------------------------------------------------
# Gerar listagem de setores censitários por município
# ------------------------------------------------------------------------------

# Abrir todos os arquivos de CNEFE por município em um único dataframe
cnefe <- list.files(pasta_c_csv_s, pattern = '\\.csv$', full.names = TRUE, recursive = FALSE)
cnefe <- map_df(cnefe, read_delim, delim = ';', col_select = c('COD_SETOR'), col_types = 'c')
cnefe <- cnefe %>% distinct() %>% arrange(COD_SETOR)
head(cnefe)

# Gravar listagem de setores censitários dos municípios selecionados
out_csv <- sprintf('%s/georedus_setores_censitarios_%s.csv', pasta_base, ano)
write_delim(cnefe, out_csv, delim = ';')



# Quantos municípios temos?
# distinct: removed 440,856 rows (99%), 5,570 rows remaining
setores <- read_delim(out_csv, delim = ';', col_types = cols(.default = "c"))
setores <- setores %>% arrange(COD_SETOR) %>% distinct()
setores %>% mutate(CD_MUN = str_sub(COD_SETOR, 1, 7)) %>% select(CD_MUN) %>% distinct()
