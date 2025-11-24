# Baixa arquivos do CNEFE do Censo 2010 em arquivo único por estado, descompacta
# e reduz o TXT original pegando somente as colunas de interesse e, finalmente,
# filtra somente os municípios selecionados

# Link dos arquivos do CNEFE no IBGE
# https://www.ibge.gov.br/estatisticas/sociais/populacao/38734-cadastro-nacional-de-enderecos-para-fins-estatisticos.html?edicao=38735&t=downloads


library('tidyverse')
library('tidylog')
library('readxl')

# Definir ano do Censo IBGE
ano <- '2010'

# Estrutura de pastas e arquivos
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros', pasta_base)
pasta_cnefe   <- sprintf('%s/CNEFE/CENSO_%s', pasta_base, ano)
pasta_c_zips  <- sprintf('%s/00_ZIPS', pasta_cnefe)
pasta_c_txts  <- sprintf('%s/01_TXTS', pasta_cnefe)
pasta_c_short <- sprintf('%s/02_TXTS_SHORT', pasta_cnefe)
# pasta_c_munic <- sprintf('%s/03_TXTS_MUNIC', pasta_cnefe)
dir.create(pasta_c_zips, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_c_txts, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_c_short, recursive = TRUE, showWarnings = FALSE)
# dir.create(pasta_c_munic, recursive = TRUE, showWarnings = FALSE)

# Por serem arquivos grandes, o limite padrão de 60 segundos precisa aumentar
# getOption("timeout")
options(timeout = 1000)


# ------------------------------------------------------------------------------
# Baixar arquivos CNEFE por UF
# ------------------------------------------------------------------------------

# Listagem de municípios
arqs <- sprintf('%s/%s/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces, ano)
arqs <- read_excel(arqs, col_types = 'text')


# Isolar UFs e códigos de municípios
ufs <-
  arqs %>%
  mutate(COD_UF = str_sub(Município, 1, 2)) %>%
  select(COD_UF, SIGLA_UF = UF) %>%
  distinct() %>%
  arrange(COD_UF)


# Puxar arquivos .zip do site do IBGE
base_url <- 'https://ftp.ibge.gov.br/Cadastro_Nacional_de_Enderecos_para_Fins_Estatisticos/Censo_Demografico_2010'

# Puxar as bases de dados
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[4]
  uf <- ufs %>% filter(COD_UF == cod_uf) %>% select(SIGLA_UF) %>% pull()
  print(sprintf('%s - %s', cod_uf, uf))

  # Baixar somente se arquivo ainda não existir na pasta
  zip_file <- sprintf('%s/%s_%s.zip', pasta_c_zips, cod_uf, uf)

  if (!file.exists(zip_file)) {
    url <- sprintf('%s/%s/%s.zip', base_url, uf, cod_uf)
    result <- try({ download.file(url, zip_file)} , silent = FALSE)

  }

  # Se arquivo ainda não tiver sido descompactado, descompactar
  txt_file <- sprintf('%s/%s.txt', pasta_c_txts, cod_uf)
  if (!file.exists(txt_file)) {
    # Tentar descompactar com unzip() vai dar erro devido ao uso de encodings
    # inválidos dentro dos arquivos do IBGE. O 7z consegue fazer isso no linux.
    # Em outros sistemas, deve ser possível fazer isso com o pacote 'archive':
    # https://github.com/r-lib/archive
    # unzip_string <- sprintf('/usr/bin/7z x -o%s %s', pasta_c_txts, zip_file)
    if (version$os == 'linux-gnu') {
      unzip_string <- sprintf('/usr/bin/7z x -o%s %s', pasta_c_txts, zip_file)
    } else if (version$os == 'darwin17.0') {
      unzip_string <- sprintf('/Volumes/Macintosh\\ HD/Users/renataeflavio/Downloads/programas/7z2301-mac/7zz x -o%s %s', str_replace(pasta_c_txts, ' ', '\\\\ '), str_replace(zip_file, ' ', '\\\\ '))
    }
    system(unzip_string)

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
#   txt_file <- sprintf('%s/%s.txt', pasta_c_txts, cod_uf)
#   if (!file.exists(txt_file)) {
#     print(sprintf('Arquivo TXT faltante: %s - %s', uf, cod_uf))
#
#   }
#
# }


# ------------------------------------------------------------------------------
# Reduzir arquivos TXT do CNEFE para as informações essenciais
# ------------------------------------------------------------------------------

# Em bash:
# IFS=""
# cat 35.txt |
#   while read -r p || [ -n "$p" ]
# do
# echo "${p:0:141}${p:321:30}${p:471:42}${p:544:14}" >> 35_short.txt
# done

# Ler arquivo linha por linha e selecionar somente campos de interesse
# https://stackoverflow.com/questions/12626637/read-a-text-file-in-r-line-by-line
# https://stackoverflow.com/questions/7741575/append-lines-to-a-file
reduzir_txt <- function(in_file, out_file) {
  con = file(in_file, "r")
  while (TRUE) {
    line = readLines(con, n = 1)
    if ( length(line) == 0 ) {
      break
    }
    # print(line)

    # Separar somente infos de interesse
    new_line <- str_c(str_sub(line, 1, 141),   # geocod e logradouro
                      str_sub(line, 322, 351), # latlon
                      str_sub(line, 472, 513), # especie e desc estabelecimento
                      str_sub(line, 545, 558)) # quadra, face, cep

    # Gravar arquivo resumido
    write(new_line, out_file, append = TRUE)
  }

  close(con)
}


# Arquivos a serem processados
arqs <- data.frame(arqs = list.files(pasta_c_txts, full.names = TRUE, recursive = FALSE))

for (arq in arqs$arqs) {
  # arq <- arqs$arqs[2]
  print(arq)

  # Rodar somente se arquivo não existir
  out_arq <- str_replace(arq, '\\.txt', '_short.txt') %>% str_replace('01_TXTS', '02_TXTS_SHORT')
  if (!file.exists(out_arq)) { reduzir_txt(arq, out_arq) }

}



# ------------------------------------------------------------------------------
# Gerar listagem de setores censitários por município
# ------------------------------------------------------------------------------

# Arquivos resumidos a serem processados
arqs <- data.frame(arqs = list.files(pasta_c_short, pattern = '_short\\.txt$', full.names = TRUE, recursive = FALSE))

for (arq in arqs$arqs) {
  # arq <- arqs$arqs[4]
  print(arq)

  # Ler arquivo usando um delimitador dummy
  cnefe <- read_delim(arq, delim = ';', col_names = FALSE, col_types = 'c')

  # Puxar setores censitários do estado
  setores <- cnefe %>% mutate(CD_GEOCODI  = str_sub(X1, 1, 15)) %>% select(-X1) %>% distinct()

  # Definir arquivo de saída
  out_csv <- sprintf('%s/georedus_setores_censitarios_%s.csv', pasta_base, ano)

  # Gravar listagem de setores censitários
  if (file.exists(out_csv)) {
    write_delim(setores, out_csv, delim = ';', append = TRUE)
  } else {
    write_delim(setores, out_csv, delim = ';', append = FALSE)
  }


}


# ------------------------------------------------------------------------------
# Garantir que arquivo de registro de setores censitários tenha entrada única
# ------------------------------------------------------------------------------

out_csv <- sprintf('%s/georedus_setores_censitarios_%s.csv', pasta_base, ano)
setores <- read_delim(out_csv, delim = ';', col_types = cols(.default = "c"))
setores <- setores %>% arrange(CD_GEOCODI) %>% distinct()
write_delim(setores, out_csv, delim = ';')

# Quantos municípios temos?
# distinct: removed 306,680 rows (98%), 5,565 rows remaining
setores %>% mutate(CD_MUN = str_sub(CD_GEOCODI, 1, 7)) %>% select(CD_MUN) %>% distinct()


# # ------------------------------------------------------------------------------
# # Separar CNEFE por municípios e gerar listagem de setores censitários
# # ------------------------------------------------------------------------------
#
# # Arquivos resumidos a serem processados
# arqs <- data.frame(arqs = list.files(pasta_c_short, pattern = '_short\\.txt$', full.names = TRUE, recursive = FALSE))
#
# detach("package:tidylog")
# for (arq in arqs$arqs) {
#   # arq <- arqs$arqs[1]
#   print(arq)
#
#   # Ler arquivo usando um delimitador dummy
#   cnefe <- read_delim(arq, delim = ';', col_names = FALSE, col_types = 'c')
#
#   # Separar string grande de texto em colunas
#   cnefe <-
#     cnefe %>%
#     mutate(COD_MUN     = str_sub(X1, 1, 7), # só para filtrar municípios
#            CD_GEOCODI  = str_sub(X1, 1, 15),
#            SITUACAO    = str_sub(X1, 16, 16), # urbano / rural
#            LGR_TIPO    = str_sub(X1, 17, 36),
#            LGR_TITULO  = str_sub(X1, 37, 66),
#            LGR_NOME    = str_sub(X1, 67, 126),
#            LGR_NUM     = str_sub(X1, 127, 134),
#            LGR_NUM_MOD = str_sub(X1, 135, 141),
#            LATITUDE    = str_sub(X1, 142, 156),
#            LONGITUDE   = str_sub(X1, 157, 171),
#            COD_ESPECIE = str_sub(X1, 172, 173),
#            DSC_ESTAB   = str_sub(X1, 174, 213),
#            NUM_QUADRA  = str_sub(X1, 214, 216),
#            NUM_FACE    = str_sub(X1, 217, 219),
#            CEP         = str_sub(X1, 220, 227),
#            .before = 'X1') %>%
#     select(-X1)
#
#   # Remover trailing spaces e inserir NA onde valor é espaço vazio ('')
#   cnefe <- cnefe %>% mutate(across(everything(), ~ str_trim(.x, side = 'right')),
#                             across(everything(), ~ ifelse(. == '', as.character(NA), .)))
#
#   # Listagem de setores censitários para registro
#   setores <- cnefe %>% select(CD_GEOCODI) %>% distinct()
#
#   # Gravar listagem de setores censitários
#   out_csv <- sprintf('%s/georedus_setores_censitarios_%s.csv', pasta_base, ano)
#   if (file.exists(out_csv)) {
#     write_delim(setores, out_csv, delim = ';', append = TRUE)
#   } else {
#     write_delim(setores, out_csv, delim = ';', append = FALSE)
#   }
#
#
#   # Separar arquivos de CNEFE por município - vamos fazer isso para, no passo
#   # de associação dos endereços do CNEFE com as faces de logradouro, os arquivos
#   # a serem abertos serem pequenos e não comprometerem a RAM. O arquivo de SP,
#   # por exemplo, está com 4GB
#   munics <- cnefe %>% select(COD_MUN) %>% distinct()
#
#   # Criar pasta de saída
#   uf <- str_sub(munics[1,], 1, 2)
#   pasta_shorts <- sprintf('%s/%s', pasta_c_munic, uf)
#   dir.create(pasta_shorts, recursive = TRUE, showWarnings = FALSE)
#
#   # Gravar CNEFE por município
#   for (cod_munic in munics$COD_MUN) {
#     print(cod_munic)
#     cnefe_muni <- cnefe %>% filter(COD_MUN == cod_munic)
#
#     out_muni_file <- sprintf('%s/%s.csv', pasta_shorts, cod_munic)
#     write_delim(cnefe_muni, out_muni_file, delim = ';')
#
#   }
#
# }