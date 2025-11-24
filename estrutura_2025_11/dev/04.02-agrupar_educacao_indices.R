# -------------------------------------------------------------------------- #
# Para a etapa de qualificacao dos estabelecimentos educacionais, e necessario
# organizar as informaçes sobre os índices e taxas medidoras de ensino
# -------------------------------------------------------------------------- #

# -------------------- #
# Bibliotecas utilizadas
# -------------------- #
library(readxl)
library(dplyr)
library(tidyr)
library(readr)


# --------------------------------------- #
# TAXAS DE ABANDONO E DE REPROVACAO ESCOLAR
# --------------------------------------- #

# Ler o arquivo de taxa de reprovacao e abandono escolar, disponível em
# https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/indicadores-educacionais/taxas-de-rendimento-escolar
# no link referente às "Escolas"

# Ler número de colunas do arquivo
num_colunas <- ncol(read_excel("Inputs/tx_rend_escolas_2023.xlsx", sheet = 1, skip = 8))

tatr <- read_excel("Inputs/tx_rend_escolas_2023.xlsx", sheet = 1, skip = 8, col_types = rep("text", num_colunas)) %>%
  select(-NU_ANO_CENSO, -NO_REGIAO, -SG_UF, -CO_MUNICIPIO, -NO_MUNICIPIO, -NO_ENTIDADE, -NO_CATEGORIA, -NO_DEPENDENCIA)

# Selecionar taxas de abandono e reprovacao para etapas de Fundamental I e II, e Ensino Medio
tatr <- tatr %>%
  select(
    CO_ENTIDADE,
    `3_CAT_FUN_AI`,
    `3_CAT_FUN_AF`,
    `3_CAT_MED`,
    `2_CAT_FUN_AI`,
    `2_CAT_FUN_AF`,
    `2_CAT_MED`
  ) %>%
  # Renomear as variaveis
  rename(
    TA_FUN_AI = `3_CAT_FUN_AI`,
    TA_FUN_AF = `3_CAT_FUN_AF`,
    TA_MED = `3_CAT_MED`,
    TR_FUN_AI = `2_CAT_FUN_AI`,
    TR_FUN_AF = `2_CAT_FUN_AF`,
    TR_MED = `2_CAT_MED`
  ) %>%
  # Substituir "--" da base por NA
  mutate(across(-CO_ENTIDADE, ~ na_if(., "--"))) %>%
  
  
  # Substituir vírgulas por pontos em todas as colunas, exceto 'CO_ENTIDADE'
  mutate(across(-CO_ENTIDADE, ~ gsub(",", ".", .))) %>%
  # Tornar as variáveis numéricas
  mutate(across(-CO_ENTIDADE, ~ round(as.numeric(.), 2))) %>%
  filter(!is.na(CO_ENTIDADE)) %>%
  # Padronizar dividindo por 100
  mutate(across(-CO_ENTIDADE, ~ . / 100))

# Gerar arquivo para as etapas seguintes
write_csv(tatr, "taxas_reprovacao_abandono.csv")

# ------------------------ #
# TAXA DISTORCAO IDADE-SERIE
# ------------------------ #

# Ler o arquivo de taxa de distorcao idade-serie, disponível em
# https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/indicadores-educacionais/taxas-de-distorcao-idade-serie
# no link referente às "Escolas"
num_colunas <- ncol(read_excel("Inputs/TDI_ESCOLAS_2023.xlsx", sheet = 1, skip = 8))

tdi <- read_excel("Inputs/TDI_ESCOLAS_2023.xlsx", sheet = 1, skip = 8, col_types = rep("text", num_colunas)) %>%
  select(-NU_ANO_CENSO, -NO_REGIAO, -SG_UF, -CO_MUNICIPIO, -NO_MUNICIPIO, -NO_ENTIDADE, -NO_CATEGORIA, -NO_DEPENDENCIA)

# Selecionar taxa distorcao idade-serie para etapas de Fundamental I e II, e Ensino Medio
tdi <- tdi %>%
  select(
    CO_ENTIDADE,
    FUN_AI_CAT_0,
    FUN_AF_CAT_0,
    MED_CAT_0
  ) %>%
  # Renomear as variaveis
  rename(
    TDI_FUN_AI = FUN_AI_CAT_0,
    TDI_FUN_AF = FUN_AF_CAT_0,
    TDI_MED = MED_CAT_0
  ) %>%
  # Substituir "--" da base por NA
  mutate(across(-CO_ENTIDADE, ~ na_if(., "--"))) %>%
  # Substituir vírgulas por pontos em todas as colunas, exceto 'CO_ENTIDADE'
  mutate(across(-CO_ENTIDADE, ~ gsub(",", ".", .))) %>%
  # Tornar as variáveis numéricas
  mutate(across(-CO_ENTIDADE, ~ round(as.numeric(.), 2))) %>%
  filter(!is.na(CO_ENTIDADE))  %>%
  # Padronizar dividindo por 100
  mutate(across(-CO_ENTIDADE, ~ . / 100))

# Gerar arquivo para as etapas seguintes
write_csv(tdi, "taxa_dist_idserie.csv")

# -------------------------------------- #
# INDICADOR DE NIVEL SOCIOECONOMICO (INSE)
# -------------------------------------- #

# Ler o arquivo do INSE, disponível em
# https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/indicadores-educacionais/nivel-socioeconomico
# no link da aba 2021 referente às "Escolas"

num_colunas <- ncol(read_excel("Inputs/Indicador_INSE_por_Escola.xlsx", sheet = 1, skip = 9))

inse <- read_excel('Inputs/Indicador_INSE_por_Escola.xlsx', sheet = 1, skip = 9, col_types = rep("text", num_colunas)) %>%
  # Selecionar, renomear e classificar variaveis de INSE em valor absoluto 
  # (mais interessante para calculos do que as categorias "Medio-Baixo" etc.)
  select(COD_ESCOLA, `INSE - VALOR ABSOLUTO`) %>%
  rename(CO_ENTIDADE = COD_ESCOLA,
         INSE = `INSE - VALOR ABSOLUTO`) %>%
  # Substituir vírgulas por pontos em todas as colunas, exceto 'CO_ENTIDADE'
  mutate(across(-CO_ENTIDADE, ~ gsub(",", ".", .))) %>%
  # Tornar as variáveis numéricas exceto CO_ENTIDADE
  mutate(across(-CO_ENTIDADE, ~ round(as.numeric(.), 2))) %>%
  filter(!is.na(CO_ENTIDADE)) %>%
  # Padronizar dividindo por 100
  mutate(across(-CO_ENTIDADE, ~ . / 100))

# Gerar arquivo para as etapas seguintes
write_csv(inse, "inse.csv")

# --------------------------------------------------- #
# INDICE DE DESENVOLVIMENTO DA EDUCACAO BASICA (IDEB) E 
# SISTEMA DE AVALIACAO DA EDUCACAO BASICA (SAEB)
# --------------------------------------------------- #
# Resolucao em 13/03/2025:
# Retirar o SAEB dos indicadores
# --------------------------------------------------- #
# Arquivos disponíveis em:
# https://www.gov.br/inep/pt-br/areas-de-atuacao/pesquisas-estatisticas-e-indicadores/ideb/resultados
num_colunas <- ncol(read_excel("Inputs/divulgacao_anos_iniciais_escolas_2023.xlsx", sheet = 1, skip = 9))

# Ler arquivo de IDEB e SAEB para a etapa de Fundamental - Anos Iniciais
ideb_fund_ai <- read_excel('Inputs/divulgacao_anos_iniciais_escolas_2023.xlsx', sheet = 1, skip = 9, col_types = rep("text", num_colunas)) %>%
  # Selecionar as colunas ID_ESCOLA, VL_OBSERVADO_2023 e VL_NOTA_MEDIA_2023
  select(ID_ESCOLA, 
         `VL_OBSERVADO_2023`#,  
         #`VL_NOTA_MEDIA_2023`   
  ) %>%
  # Renomear as colunas selecionadas
  rename(CO_ENTIDADE = ID_ESCOLA,    
         IDEB_FUND_AI = `VL_OBSERVADO_2023`) %>%  
         #SAEB_FUND_AI = `VL_NOTA_MEDIA_2023`) %>%  
  # Substituir valores inválidos ou ausentes ("-") por NA
  mutate(across(-CO_ENTIDADE, ~ na_if(., "-"))) %>%
  # Substituir vírgulas por pontos em todas as colunas, exceto 'CO_ENTIDADE'
  mutate(across(-CO_ENTIDADE, ~ gsub(",", ".", .))) %>%
  # Tornar as variáveis numéricas
  mutate(across(-CO_ENTIDADE, ~ round(as.numeric(.), 2))) %>%
  filter(!is.na(CO_ENTIDADE)) %>%
  # Padronizar dividindo por 100
  mutate(across(-CO_ENTIDADE, ~ . / 100))

# Escrever o arquivo com os dados de IDEB e SAEB para Fundamental - Anos Iniciais
write_csv(ideb_fund_ai, "ideb_fund_ai.csv")


num_colunas <- ncol(read_excel("Inputs/divulgacao_anos_finais_escolas_2023.xlsx", sheet = 1, skip = 9))

# Ler arquivo de IDEB e SAEB para a etapa de Fundamental - Anos Iniciais
ideb_fund_af <- read_excel('Inputs/divulgacao_anos_finais_escolas_2023.xlsx', sheet = 1, skip = 9, col_types = rep("text", num_colunas)) %>%
  # Selecionar as colunas ID_ESCOLA, VL_OBSERVADO_2023 e VL_NOTA_MEDIA_2023
  select(ID_ESCOLA, 
         `VL_OBSERVADO_2023`#,  
         #`VL_NOTA_MEDIA_2023`  
  ) %>%
  # Renomear as colunas selecionadas 
  rename(CO_ENTIDADE = ID_ESCOLA,    
         IDEB_FUND_AF = `VL_OBSERVADO_2023`) %>%  
         #SAEB_FUND_AF = `VL_NOTA_MEDIA_2023`)  
  # Substituir valores inválidos ou ausentes ("-") por NA
  mutate(across(-CO_ENTIDADE, ~ na_if(., "-"))) %>%
  # Substituir vírgulas por pontos em todas as colunas, exceto 'CO_ENTIDADE'
  mutate(across(-CO_ENTIDADE, ~ gsub(",", ".", .))) %>%
  # Tornar as variáveis numéricas
  mutate(across(-CO_ENTIDADE, ~ round(as.numeric(.), 2))) %>%
  filter(!is.na(CO_ENTIDADE)) %>%
  # Padronizar dividindo por 100
  mutate(across(-CO_ENTIDADE, ~ . / 100))

# Escrever o arquivo com os dados de IDEB e SAEB para Fundamental - Anos Finais
write_csv(ideb_fund_af, "ideb_fund_af.csv")

num_colunas <- ncol(read_excel("Inputs/divulgacao_ensino_medio_escolas_2023.xlsx", sheet = 1, skip = 9))

# Ler arquivo de IDEB e SAEB para a etapa de Ensino Medio
ideb_med <- read_excel('Inputs/divulgacao_ensino_medio_escolas_2023.xlsx', sheet = 1, skip = 9, col_types = rep("text", num_colunas)) %>%
  # Selecionar as colunas ID_ESCOLA, VL_OBSERVADO_2023 e VL_NOTA_MEDIA_2023
  select(ID_ESCOLA, 
         `VL_OBSERVADO_2023`#,  
         #`VL_NOTA_MEDIA_2023`
  ) %>%
  # Renomear as colunas selecionadas
  rename(CO_ENTIDADE = ID_ESCOLA,    
         IDEB_MED = `VL_OBSERVADO_2023`) %>%  
         #SAEB_MED = `VL_NOTA_MEDIA_2023`) %>%  
  # Substituir valores inválidos ou ausentes ("-") por NA
  mutate(across(-CO_ENTIDADE, ~ na_if(., "-"))) %>%
  # Substituir vírgulas por pontos em todas as colunas, exceto 'CO_ENTIDADE'
  mutate(across(-CO_ENTIDADE, ~ gsub(",", ".", .))) %>%
  # Tornar as variáveis numéricas
  mutate(across(-CO_ENTIDADE, ~ round(as.numeric(.), 2))) %>%
  filter(!is.na(CO_ENTIDADE)) %>%
  # Padronizar dividindo por 100
  mutate(across(-CO_ENTIDADE, ~ . / 100))

# Escrever o arquivo com os dados de IDEB e SAEB para Ensino Medio
write_csv(ideb_med, "ideb_med.csv")

# ----------------------------------------------------------------------------- #
