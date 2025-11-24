# Faz a distribuição proporcional integralizada das variáveis selecionadas dos
# resultados do universo por domicílio do CNEFE em áreas urbanas

library('tidyverse')
library('tidylog')
library('arrow')
library('data.table')
# library('sf')
# library('mapview')

# Definir ano do Censo IBGE
ano <- '2010'

# Estrutura de pastas de dados finalizados por etapa
pasta_dados      <- "/home/livre/Desktop/Base_GtsRegionais/GitLab/georedus/Dados"
pasta_cnefe_pub  <- sprintf('%s/01_CNEFE_GEO/%s', pasta_dados, ano)
# pasta_cnefe_univ <- sprintf('%s/03_CNEFE_UNIVERSO/%s', pasta_dados, ano)

# Estrutura de pastas de dados temporários
pasta_tmp           <- sprintf("%s/00_TMP_APAGAR/03_TMP_CNEFE_INT", pasta_dados)
pasta_tmp_cnefe_ok  <- sprintf("%s/03_CNEFE_URBANOS_%s", pasta_tmp, ano)
pasta_tmp_var_univ  <- sprintf("%s/04_UNIV_SEL_%s", pasta_tmp, ano)
pasta_tmp_var_integ <- sprintf("%s/05_UNIV_INT_%s", pasta_tmp, ano)
dir.create(pasta_tmp_var_integ, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------

# Adaptado do método 'Truncate, replicate, sample' (TRS) de integralização
# http://www.sciencedirect.com/science/article/pii/S0198971513000240
int_trs_index <- function(var_distr, var_receb, col_name = 'int_trs') {
  # var_distr <- 22690; var_receb <- 7862
  # var_distr <- this; var_receb <- doms; col_name = 'boo'

  # Valor distribuído proporcionalmente entre var1 e var2
  val_dist <- var_distr / var_receb
  # Repetir valor proporcional (weights) ao longo de var2
  xval <- rep(val_dist, var_receb)
  # Separar integrais de decimais (ex. 2.89 -> 2 e 0.89)
  xint <- floor(xval)
  xdec <- xval - xint
  # Dados os integrais, qual o déficit a ser povoado?
  def <- round(sum(xdec))
  # Só não haverá déficit em dois casos: (a) var_distr == 0 retorna um dataframe
  # xint com todos os valores iguais a 0; (b) var_distr == var_receb retorna
  # xint com todos os valores iguais a 1
  if (def > 0) {
    # Sortear índices dos pesos a serem aumentados; set.seed para replicabilidade
    # set.seed(1234)
    topup_indices <- sample(seq_along(xval), size = def, prob = xdec, replace = FALSE)
    # Aumentar +1 nos valores sorteados
    xint[topup_indices] <- xint[topup_indices] + 1
  }

  xint <- data.frame(xint = xint) %>% rename(!!col_name := xint)

}

# Distribui as variáveis selecionadas em um dataframe com as linhas dos ids de
# domicílios do CNEFE de forma integralizada
distribuir_variaveis <- function(id_df, result_setor) {
  # id_df <- ids_cnefe; result_setor <- univ_setor

  vars <- result_setor %>% select(-cod_setor) %>% names()
  doms <- nrow(id_df)

  # Counter para variar o set.seed()
  counter <- 1
  for (var in vars) {
    # var <- vars[2]
    # print(var)
    this <- result_setor[[var]]

    # set.seed() para reprodutibilidade
    set.seed(counter)
    id_df <- id_df %>% cbind(int_trs_index(this, doms, var))

    counter <- counter + 1
  }
  return(id_df)
}


# ------------------------------------------------------------------------------
# Juntar variáveis selecionadas do Censo
# ------------------------------------------------------------------------------

pessoas <- list.files(pasta_tmp_var_univ, 'pessoas2010.csv', full.names = TRUE)
pessoas <- read_delim(pessoas, delim = ',', col_types = cols(.default = "c"))
pessoas <- pessoas %>% mutate_at(vars(matches('^pop_')), as.numeric)

domicilios <- list.files(pasta_tmp_var_univ, 'domicilios2010.csv', full.names = TRUE)
domicilios <- read_delim(domicilios, delim = ',', col_types = cols(.default = "c"))
domicilios <- domicilios %>% mutate_at(vars(matches('^dom_')), as.numeric)

servicos <- list.files(pasta_tmp_var_univ, 'servicos2010.csv', full.names = TRUE)
servicos <- read_delim(servicos, delim = ',', col_types = cols(.default = "c"))
servicos <- servicos %>% mutate_at(vars(matches('^ser_')), as.numeric)

entorno <- list.files(pasta_tmp_var_univ, 'entorno2010.csv', full.names = TRUE)
entorno <- read_delim(entorno, delim = ',', col_types = cols(.default = "c"))
entorno <- entorno %>% mutate_at(vars(matches('^ent_')), as.numeric)

universo <-
  pessoas %>%
  left_join(domicilios, by = 'cod_setor') %>%
  left_join(servicos, by = 'cod_setor') %>%
  left_join(entorno, by = 'cod_setor')

# Limpar ambiente
rm(pessoas, domicilios, servicos, entorno)
gc(T)


# ------------------------------------------------------------------------------
# Distribuir variáveis selecionadas do Censo por domicílio CNEFE
# ------------------------------------------------------------------------------

setores <- sprintf('%s/log_coordenadas_geograficas_para_cnefe_%s.csv', pasta_cnefe_pub, ano)
setores <- read_delim(setores, delim = ';', col_select = 'CD_GEOCODI', col_types = cols(.default = "c"))

# Variáveis de controle do loop
last_uf   <- 'dummy'
last_muni <- 'dummy'

detach("package:tidylog")
start <- Sys.time()
for (setor in setores$CD_GEOCODI) {
  # setor <- setores$CD_GEOCODI[1]
  # print(setor)

  uf <- str_sub(setor, 1, 2)

  # Abrir dados CNEFE por estado, já considerando somente municípios de interesse;
  # só abrir se o arquivo cnefe do estado já não estiver aberto
  if (last_uf != uf) {
    print(uf)
    print(Sys.time() - start)
    pattern1  <- sprintf('%s_cnefe_setor_hexagono_urbanos.csv$', uf)
    cnefe_ids <- list.files(pasta_tmp_cnefe_ok, pattern1, full.names = TRUE)
    cnefe_ids <- read_delim(cnefe_ids, delim = ';', col_select = c('id_geral', 'CD_GEOCODI'), col_types = 'ccc')
  }

  # Isolar linhas do CNEFE referentes ao setor censitário
  cnefe_setor <- cnefe_ids %>% filter(CD_GEOCODI == setor)
  ids_cnefe   <- cnefe_setor %>% select(id_geral)

  # Variáveis a serem distribuídas no setor censitário
  univ_setor <- universo %>% filter(cod_setor == setor)

  # Executar distribuição proporcional integralizada
  univ_cnefe <- distribuir_variaveis(ids_cnefe, univ_setor)

  # Gravar resultados
  out_file <- sprintf('%s/%s_resultados_universo_distribuidos_%s.csv', pasta_tmp_var_integ, uf, ano)
  if (file.exists(out_file)) {
    # write_delim(univ_cnefe, out_file, delim = ';', append = TRUE)
    fwrite(univ_cnefe, out_file, sep = ';', append = TRUE)
  } else {
    # write_delim(univ_cnefe, out_file, delim = ';', append = FALSE)
    fwrite(univ_cnefe, out_file, sep = ';', append = FALSE)
  }

  # Atualizar variáveis de controle do loop
  last_uf   <- uf
  last_muni <- cod_munic
}

(end <- Sys.time() - start)

# # Checagem dos números
# lala <- read_delim(out_file, delim = ';', col_types = cols(.default = "c"))
# lala <- lala %>% mutate_at(vars(!matches('^id_geral')), as.numeric)
# lala <- lala %>% left_join(cnefe_ids, by = 'id_geral') %>% relocate(CD_GEOCODI, .after = 1)
# lala %>% select(137) %>% sum()
# universo %>% filter(str_starts(cod_setor, uf)) %>% select(137) %>% sum()
#
# n <- 201
# universo %>% filter(cod_setor == '110001505000001') %>% select(n)
# lala %>% filter(CD_GEOCODI == '110001505000001') %>% select(-id_geral) %>% select(n) %>% sum()