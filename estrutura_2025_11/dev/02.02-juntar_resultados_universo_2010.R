# Junta todos os arquivos de resultado do universo do CENSO 2010

library('tidyverse')
library('tidylog')
library('readxl')
library('janitor')
library('arrow')


# Estrutura de pastas e arquivos
ano <- '2010'
pasta_base     <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_univ     <- sprintf('%s/resultados_universo/%s', pasta_base, ano)
pasta_uni_arqs <- sprintf('%s/01_ARQS', pasta_univ)

# Pasta de dados finalizados por etapa
pasta_dados     <- '/home/livre/Desktop/Base_GtsRegionais/GitLab/georedus/Dados'
pasta_uni_out  <- sprintf('%s/02_UNIVERSO/%s', pasta_dados, ano)
dir.create(pasta_uni_out, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------

# Juntar todos os arquivos XLS e adequar nomes das variáveis
juntar_xls <- function(reg_pattern) {
  # reg_pattern <- '^Basico'

  # Definir preposição das variáveis de resultados
  prep <- str_replace(reg_pattern, '\\^', '') %>% str_sub(1, 3) %>% tolower()
  n <- str_extract(reg_pattern, '[0-9]+')
  if (str_detect(reg_pattern, '[Rr]enda')) {
    # Arquivos de renda: V001 -> dom_r_V001
    prep <- str_c(prep, '_r_', sep = '')
  } else if (str_detect(reg_pattern, '[Ee]ntorno') | str_detect(reg_pattern, '[Bb]asico')) {
    # Arquivos de entorno são caso especial pois variáveis são contínuas: V1001 > ent_V1001
    prep <- str_c(prep, '_', sep = '')
  } else if (!is.na(n)) {
    # Arquivos numerados: V001 > dom01_V001
    prep <- str_c(prep, n, '_', sep = '')
  } else {
    prep <- str_c(prep, '_', sep = '')
  }

  # Juntar arquivos xls e ordenar pela primeira coluna (cod_setor)
  this <- data.frame(arqs = list.files(pasta_uni_arqs,
                                       pattern = reg_pattern,
                                       full.names = TRUE,
                                       recursive = TRUE))
  this <- this %>% filter(!str_detect(arqs, '.csv$'))
  # print(sprintf('Número de arquivos para %s: %s', reg_pattern, nrow(this)))

  this <- this$arqs %>% map_df(read_excel, col_types = 'text') %>% arrange(.[[1]])

  # Limpar nomes das variáveis
  this <-
    this %>%
    # Remover espaços, maiúsculas e acentos
    clean_names() %>%
    # Simplificar _do_, _da_ e manter variáveis de resultado em maiúscula
    rename_all(~ str_replace(., '_d[oa]_', '_')) %>%
    # Arquivos do Entorno têm variáveis acima de 1000 - deixar como opcional
    rename_at(vars(matches('^v[0-9]{3}[0-9]?$')), ~ str_c(prep, toupper(.))) %>%
    # Strings de números possuem vírgula em vez de ponto no decimal - modificar
    mutate_at(vars(matches('v[0-9]{3}[0-9]?$')), ~ str_replace(., ',', '.')) %>%
    # Variáveis de resultado VXXX serão todas numéricas
    mutate_at(vars(matches('v[0-9]{3}[0-9]?$')), as.numeric) #%>%
    # mutate_at(vars(matches('v[0-9]{3}$')), ~ replace_na(., 0))


  # Manter variável situacao_setor somente para arquivo Basico
  if (!str_detect(reg_pattern, '[Bb]asico')) {
    this <- this %>% select(-situacao_setor)
  }

  # Para arquivos de entorno, remover variáveis redundantes com arquivo Básico
  if (str_detect(reg_pattern, '[Ee]ntorno')) {
    this <- this %>% select(cod_setor, matches('v[0-9]{3}[0-9]?$'))
  }

  return(this)
  # rm(this, prep, n, reg_pattern)
}


# Agrupa arquivos temático (ex. Entorno01, Entorno02 etc)
juntar_temas <- function(pattern_list, cod_setores) {
  # Dataframe para agregar resultados
  that <- cod_setores

  for (pat in pattern_list) {
    tmp_df <- juntar_xls(pat)
    that <- that %>% left_join(tmp_df, by = 'cod_setor')
  }
  return(that)
}


# ------------------------------------------------------------------------------
# Agrupar arquivos do CENSO por tema
# ------------------------------------------------------------------------------

# Os arquivos XLS são MUITO mais lentos de abrir, mas vamos usá-los em vez dos
# .CSV por questões de encoding e problemas nos headers dos .CSV

# Observação 1: Renomear arquivos de Pessoa e Responsavel para SP (capital e
# não capital), pois os nomes estão em minúscula
# Observação 2: No arquivo Pessoa02_GO.xls , nomearam as variáveis como V01-V99
# em vez de V001-V099. Arrumar manualmente.


# setores <- sprintf('%s/00_setores.csv', pasta_uni_out)
# setores <- read_delim(setores, delim = ';', col_types = 'c')

# Arquivo Basico - 310,120 cod_setor (linhas)
basico <- juntar_xls('^Basico')
out_file <- sprintf('%s/01_basico.parquet', pasta_uni_out)
write_parquet(basico, out_file)

setores <- basico %>% select(cod_setor) %>% distinct()
out_file <- sprintf('%s/00_setores.csv', pasta_uni_out)
write_delim(setores, out_file, delim = ';')


# Domicilios 01, 02, DomicilioRenda (310,120 linhas)
dom <- c(sprintf('^Domicilio%02d', seq(1, 2)), '^DomicilioRenda')
dom <- juntar_temas(dom, cod_setores = setores)
out_file <- sprintf('%s/02_domicilio.parquet', pasta_uni_out)
write_parquet(dom, out_file)


# Pessoa 01 a 05, 11 a 13 (310,114 - 6 linhas a menos no total)
pess <- c(sprintf('^Pessoa%02d', seq(1, 5)), sprintf('^Pessoa%02d', seq(11, 13)))
pess <- juntar_temas(pess, cod_setores = setores)

# Pessoa 06 a 10 (310,114 - 6 linhas a menos no total)
pess2 <- c(sprintf('^Pessoa%02d', seq(6, 10)))
pess2 <- juntar_temas(pess2, cod_setores = setores)

# PessoaRenda (310,120 linhas)
pess3 <- juntar_xls('^PessoaRenda')

# Juntar os dois arquivos e ordenar variáveis
pess <- pess %>% left_join(pess2, by = 'cod_setor') %>% left_join(pess3, by = 'cod_setor')
rm(pess2, pess3); gc(T)
pess <- pess %>% select(cod_setor, order(colnames(.)))
pess <- pess %>% relocate(matches('pes_r_'), .after = last_col())
out_file <- sprintf('%s/03_pessoa.parquet', pasta_uni_out)
write_parquet(pess, out_file)

# # Detectar arquivos com problemas de nomenclatura nas variáveis V - isso só
# # acontece nos arquivos Pessoa
# detach("package:tidylog")
# pess <- c(sprintf('^Pessoa%02d', seq(1, 13)))
# for (p in pess) {
#   # p <- pess[1]
#   print(p)
#   this <- data.frame(arqs = list.files(pasta_uni_arqs,
#                                        pattern = p,
#                                        full.names = TRUE,
#                                        recursive = TRUE))
#   this <- this %>% filter(!str_detect(arqs, '.csv$'))
#
#   this <- this$arqs %>% map_df(read_excel, col_types = 'text')
#   ncol_this <- this %>% select(matches('^V[0-9]{2}$')) %>% ncol()
#   if (ncol_this > 0) { print(lala) }
#   # this %>% select(Cod_setor, matches('^V[0-9]{2}$')) %>% filter(!is.na(V01))
#
# }

# Responsavel 01, 02 (310,114 linhas), ResponsavelRenda (310,120 linhas)
# Arquivos Responsavel01 e 02 têm 6 linhas a menos (no total) do que os demais
resp <- c(sprintf('^Responsavel%02d', seq(1, 2)), '^ResponsavelRenda')
resp <- juntar_temas(resp, cod_setores = setores)
out_file <- sprintf('%s/04_responsavel.parquet', pasta_uni_out)
write_parquet(resp, out_file)


# Entorno 01 a 05 (310,120 linhas)
# Arquivos Entorno05 têm 6 linhas a menos (no total) do que os demais
ent <- c(sprintf('^Entorno%02d', seq(1, 5)))
ent <- juntar_temas(ent, cod_setores = setores)
out_file <- sprintf('%s/05_entorno.parquet', pasta_uni_out)
write_parquet(ent, out_file)
