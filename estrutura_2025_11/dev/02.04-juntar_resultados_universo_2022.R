# Junta todos os arquivos de resultado do universo do CENSO 2022

library('tidyverse')
library('tidylog')
library('readxl')
library('janitor')
library('arrow')

# Estrutura de pastas e arquivos
ano <- '2022'
pasta_base     <- './dados_brutos/Base_GtsRegionais/Arquivos_CENSO'
pasta_univ     <- sprintf('%s/resultados_universo/%s', pasta_base, ano)
pasta_uni_arqs <- sprintf('%s/01_ARQS', pasta_univ)

# Pasta de dados finalizados por etapa
pasta_dados    <- './dados_tratados/Base_GtsRegionais/Arquivos_CENSO'
pasta_uni_out  <- sprintf('%s/02_UNIVERSO/%s', pasta_dados, ano)
dir.create(pasta_uni_out, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------


# abrir_xlsx_texto <- function(reg_pattern) {
#   # Juntar arquivos xls e ordenar pela primeira coluna (cod_setor)
#   this <- list.files(pasta_uni_arqs,
#                      pattern = reg_pattern,
#                      full.names = TRUE,
#                      recursive = FALSE)
#
#   this <- read_excel(this, col_types = 'text') %>% arrange(.[[1]])
#
#   # Variáveis de resultado VXXX serão todas numéricas
#   this <-
#     this %>%
#     clean_names() %>%
#     rename_at(vars(matches('^v[0-9]{4}$')), toupper) %>%
#     # Strings de números possuem vírgula em vez de ponto no decimal - modificar
#     mutate_at(vars(matches('v[0-9]{3}[0-9]?$')), ~ str_replace(., ',', '.')) %>%
#     # Variáveis de resultado VXXX serão todas numéricas
#     mutate_at(vars(matches('^V[0-9]{4}$')), as.numeric) #%>%
#   # mutate_at(vars(matches('v[0-9]{3}$')), ~ replace_na(., 0))
# }


abrir_csv_texto <- function(reg_pattern) {
  # Juntar arquivos csv e ordenar pela primeira coluna (cod_setor)
  this <- list.files(pasta_uni_arqs,
                     pattern = reg_pattern,
                     full.names = TRUE,
                     recursive = FALSE)

  this <-
    read_delim(this,
               delim = ';',
               col_types = cols(.default = "c"),
               locale = locale(encoding = 'iso_8859-1')) %>%
    arrange(.[[1]])

  this <- this %>%
    clean_names() %>%
    rename_at(vars(matches('^v[0-9]{4}[0-9]?$')), toupper) |>
    rename(cd_setor = any_of("setor"))

  # Arquivo Basico possui variáveis que são double, não só integers
  if (str_detect(reg_pattern, 'basico')) {
    this <-
      this %>%
      mutate_at(vars(matches('V[0-9]{3}[0-9]?$')), ~ str_replace(., ',', '.')) %>%
      mutate(area_km2 = str_replace(area_km2, ',', '.'))

    setores <- this %>% select(cd_setor) %>% distinct()
    out_file <- sprintf('%s/00_setores.csv', pasta_uni_out)
    write_delim(setores, out_file, delim = ';')

  }

  # Variáveis com valor X serão NA
  this <- this %>% mutate(across(everything(), ~ str_replace(., '^[Xx\\.]$', as.character(NA))))

  # Variáveis de resultado VXXX serão todas numéricas
  this <- this %>% mutate_at(vars(matches('^V[0-9]{4}[0-9]?$')), as.numeric)


}


# Agrupa arquivos temático (ex. Entorno01, Entorno02 etc)
juntar_temas <- function(pattern_list, cod_setores) {
  # Dataframe para agregar resultados
  that <- cod_setores

  for (pat in pattern_list) {
    # pat <- pattern_list[1]
    # tmp_df <- abrir_xlsx_texto(pat)
    tmp_df <- abrir_csv_texto(pat)
    that <- that %>% left_join(tmp_df, by = 'cd_setor')
  }

  that <- that %>% select(cd_setor, order(colnames(.)))

  return(that)
}


# ------------------------------------------------------------------------------
# Transformar arquivos XLSX em parquet
# ------------------------------------------------------------------------------

# Basico
basico <- abrir_csv_texto('basico')
basico <- basico %>% mutate(area_km2 = as.double(area_km2))
out_file <- sprintf('%s/01_basico.parquet', pasta_uni_out)
write_parquet(basico, out_file)
rm(basico); gc(T)

# Setores exportados no momento de rodar o Basico, acima
setores <- sprintf('%s/00_setores.csv', pasta_uni_out)
setores <- read_delim(setores, delim = ';', col_types = 'c')

# Domicilios 1, 2, 3
dom <- c(sprintf('domicilio%01d', seq(1, 3)))
dom <- juntar_temas(dom, cod_setores = setores)
out_file <- sprintf('%s/02_domicilio.parquet', pasta_uni_out)
write_parquet(dom, out_file)
rm(dom); gc(T)

# Pessoas
pes <- c('alfabetizacao', 'demografia', 'parentesco', 'cor_ou_raca', 'obitos')
pes <- juntar_temas(pes, cod_setores = setores)
out_file <- sprintf('%s/03_pessoas.parquet', pasta_uni_out)
write_parquet(pes, out_file)
rm(pes); gc(T)

# Indígenas (mantido separado de domicilio, pessoa - arquivos muito pesados)
indig <- c('domicilios_indigenas', 'pessoas_indigenas')
indig <- juntar_temas(indig, cod_setores = setores)
out_file <- sprintf('%s/04_indigenas.parquet', pasta_uni_out)
write_parquet(indig, out_file)
rm(indig); gc(T)

# Quilombolas (mantido separado de domicilio, pessoa - arquivos muito pesados)
quil <- c('domicilios_quilombolas', 'pessoas_quilombolas')
quil <- juntar_temas(quil, cod_setores = setores)
out_file <- sprintf('%s/05_quilombolas.parquet', pasta_uni_out)
write_parquet(quil, out_file)
rm(quil); gc(T)


# # ------------------------------------------------------------------------------
# # Transformar arquivos XLSX em parquet
# # ------------------------------------------------------------------------------
#
# x_files <- list.files(pasta_uni_arqs, full.names = TRUE, recursive = FALSE)
# for (x in x_files) {
#   # x <- x_files[1]
#   out_name <- x %>%
#     # str_extract('Agregados_por_setores_.+.xlsx') %>%
#     str_extract('Agregados_por_setores_.+.csv') %>%
#     str_replace('Agregados_por_setores_', '') %>%
#     str_replace('_BR\\.csv', '')
#   # str_replace('_BR\\.xlsx', '')
#
#   print(out_name)
#
#   out_file <- sprintf('%s/%s.parquet', pasta_uni_out, out_name)
#   if (!file.exists(out_file)) {
#     # this <- read_excel(x, col_types = 'text') %>% arrange(.[[1]])
#     this <- read_delim(x, delim = ';', col_types = cols(.default = "c")) %>% arrange(.[[1]])
#
#     this <- this %>% clean_names() %>% rename_at(vars(matches('^v[0-9]{4}[0-9]?$')), toupper)
#
#     # Variáveis com valor X serão NA
#     this <- this %>% mutate(across(everything(), ~ str_replace(., '^[Xx\\.]$', as.character(NA))))
#
#     # Variáveis de resultado VXXX serão todas numéricas
#     this <- this %>% mutate_at(vars(matches('^V[0-9]{4}[0-9]?$')), as.numeric)
#
#     if (str_detect(out_name, 'basico')) {
#       this <-
#         this %>%
#         # Diversas variáveis do arquivo Basico estão com valor '.' em vez de NA
#         # mutate(across(everything(), ~ str_replace(., '^\\.$', as.character(NA)))) %>%
#         mutate(area_km2 = as.double(area_km2))
#
#       setores <- this %>% select(cd_setor) %>% distinct()
#       out_file <- sprintf('%s/00_setores.csv', pasta_uni_out)
#       write_delim(setores, out_file, delim = ';')
#     }
#
#     write_parquet(this, out_file)
#
#     rm(this)
#     gc(T)
#   }
# }
