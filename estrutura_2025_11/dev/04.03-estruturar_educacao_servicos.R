##################################################################################################
### Resolucao do dia 25 de novembro de 2024 - Reuniao sobre indicadores

# * As variaveis Agua de Rede Publica, Esgoto de Rede Publica, Internet, Nutricionista e 
#   Psicologo/Assistente Social sao mantidas para todas as etapas.
# * As variaveis Energia de Rede Publica, Coleta de Lixo, Banheiro e Profissionais da Saude 
#   estao presentes na maioria das escolas, podendo ser retiradas.
# * Educacao infantil deve ser separada entre Creche e Pre-Escola para fim de analise de matriculas.
# * Variaveis de Creche e de Pre-Escola sao as mesmas.
# * Variaveis de Parque Infantil e Banheiro Infantil devem ser aplicadas para a etapa de 
#   Educacao Infantil.
# * Sala de Leitura e uma variavel aplicada para as etapas de Educacao Infantil e de Fundamental I.
# * A variavel Biblioteca e aplicada para as etapas de Fundamental II e Ensino Medio.
# * A variavel "Na escola" e um caso raro e nao representa uma qualidade especificamente relevante.
# * As variaveis Quadra Esportiva (coberta ou descoberta), Patio (coberto ou descoberto) e 
#   Laboratorio de Informatica se aplicam as etapas de Fundamental e Ensino Medio.
# * A variavel Laboratorio de Ciencias se aplica ao Ensino Medio.
# * Para mediacao de alimentacao em quaisquer etapas, usar a variavel Refeitatorio.
# * Os indicadores SAEB, IDEB e INSE devem ser mantidos apesar do baixo numero de registros.
# * Os indicadores de Taxa de Abandono, Taxa de Reprovacao e Taxa Distorcao Idade-Serie se mantem.

### Bibliotecas necessarias
library(dplyr)
library(readr)

### Delimitar ano de referencia
ano = "2022"

## Ler arquivo referente aos municipios de regioes metropolitanas selecionadas

# Procedimento de recorte a partir das RMs foi retirado em 24/04/2025 

#rm <- read_delim('rm_listagem.csv', delim = ",", locale = locale(
#  decimal_mark = ",", 
#  grouping_mark = ".", 
#  encoding = "latin1")
#) %>%
#  mutate(COD_MUN = as.character(COD_MUN))

## Ler arquivo do censo escolar disponivel em:
## https://www.gov.br/inep/pt-br/acesso-a-informacao/dados-abertos/microdados/censo-escolar
censo_escolar_indicadores <- read_delim(
  paste0('Inputs/escolas/', ano, '/microdados_ed_basica_', ano, '.csv'),
  delim = ";",
  locale = locale(decimal_mark = ",", grouping_mark = ".", encoding = "latin1")
) %>%
  ### Selecionar vari??veis utilizadas
  select(
    SG_UF,
    NO_MUNICIPIO,
    CO_MUNICIPIO,
    CO_CEP,
    DS_ENDERECO,
    NU_ENDERECO,
    NO_BAIRRO,
    NO_ENTIDADE,
    CO_ENTIDADE,
    TP_DEPENDENCIA,
    TP_SITUACAO_FUNCIONAMENTO,
    QT_MAT_BAS,
    QT_DOC_BAS,
    QT_TUR_BAS,
    IN_INF_CRE,
    QT_MAT_INF_CRE,
    QT_DOC_INF_CRE,
    QT_TUR_INF_CRE,
    IN_INF_PRE,
    QT_MAT_INF_PRE,
    QT_DOC_INF_PRE,
    QT_TUR_INF_PRE,
    IN_FUND_AI,
    QT_MAT_FUND_AI,
    QT_DOC_FUND_AI,
    QT_TUR_FUND_AI,
    IN_FUND_AF,
    QT_MAT_FUND_AF,
    QT_DOC_FUND_AF,
    QT_TUR_FUND_AF,
    IN_MED,
    QT_MAT_MED,
    QT_DOC_MED,
    QT_TUR_MED,
    IN_AGUA_REDE_PUBLICA,
    #IN_ENERGIA_REDE_PUBLICA,
    IN_ESGOTO_REDE_PUBLICA,
    #IN_LIXO_SERVICO_COLETA,
    #IN_BANHEIRO,
    IN_BANHEIRO_EI,
    IN_BIBLIOTECA,
    IN_BIBLIOTECA_SALA_LEITURA,
    IN_PARQUE_INFANTIL,
    IN_PATIO_COBERTO,
    IN_PATIO_DESCOBERTO,
    IN_QUADRA_ESPORTES,
    IN_LABORATORIO_INFORMATICA,
    IN_LABORATORIO_CIENCIAS,
    IN_REFEITORIO,
    IN_ALIMENTACAO,
    IN_INTERNET,
    #IN_PROF_SAUDE,
    IN_PROF_NUTRICIONISTA,
    IN_PROF_PSICOLOGO,
    IN_PROF_ASSIST_SOCIAL
  )

# -------------------------- #
# Corrigir tipos das variáveis
# -------------------------- #

# Definir variáveis de caracteres
variaveis_char <- c("SG_UF", 
                    "NO_MUNICIPIO", 
                    "CO_MUNICIPIO", 
                    "CO_CEP", 
                    "DS_ENDERECO", 
                    "NO_BAIRRO", 
                    "CO_ENTIDADE")

# Definir variáveis fatoriais
variaveis_fator <- c("IN_INF_CRE",
                     "IN_INF_PRE",
                     "IN_FUND_AI",
                     "IN_FUND_AF",
                     "IN_MED",
                     "IN_AGUA_REDE_PUBLICA", 
                     "IN_ESGOTO_REDE_PUBLICA", 
                     "IN_BANHEIRO_EI", 
                     "IN_BIBLIOTECA", 
                     "IN_BIBLIOTECA_SALA_LEITURA", 
                     "IN_PARQUE_INFANTIL", 
                     "IN_QUADRA_ESPORTES", 
                     "IN_LABORATORIO_INFORMATICA",
                     "IN_LABORATORIO_CIENCIAS",
                     "IN_REFEITORIO", 
                     "IN_ALIMENTACAO", 
                     "IN_INTERNET",
                     "IN_PROF_ASSIST_SOCIAL", 
                     "IN_PROF_PSICOLOGO", 
                     "IN_PATIO_COBERTO",
                     "IN_PATIO_DESCOBERTO")


# Definir variáveis inteiras
variaveis_int <- c("NU_ENDERECO",
                   "QT_MAT_BAS",
                   "QT_DOC_BAS",
                   "QT_TUR_BAS",
                   "QT_MAT_INF_CRE", 
                   "QT_DOC_INF_CRE", 
                   "QT_TUR_INF_CRE", 
                   "QT_MAT_INF_PRE",
                   "QT_DOC_INF_PRE", 
                   "QT_TUR_INF_PRE", 
                   "QT_MAT_FUND_AI", 
                   "QT_DOC_FUND_AI", 
                   "QT_TUR_FUND_AI", 
                   "QT_MAT_FUND_AF", 
                   "QT_DOC_FUND_AF", 
                   "QT_TUR_FUND_AF", 
                   "QT_MAT_MED", 
                   "QT_DOC_MED",
                   "QT_TUR_MED")


# Ajustar as variáveis character
censo_escolar_indicadores[variaveis_char] <- lapply(censo_escolar_indicadores[variaveis_char], as.character)

# Ajustar as variáveis fatoriais
censo_escolar_indicadores[variaveis_fator] <- lapply(censo_escolar_indicadores[variaveis_fator], function(x) as.factor(x == 1))

# Ajustar as variáveis integer
censo_escolar_indicadores[variaveis_int] <- lapply(censo_escolar_indicadores[variaveis_int], as.integer)

censo_escolar_indicadores <- censo_escolar_indicadores %>%
  ### Filtrar municipios selecionados das RMs
  #filter(CO_MUNICIPIO %in% rm$COD_MUN) %>%
  ### Filtrar estabelecimentos publicos
  filter(TP_DEPENDENCIA != 4) %>%
  ### Filtrar estabelecimentos ativos
  filter(TP_SITUACAO_FUNCIONAMENTO == 1) %>%
  ### Filtrar qualquer uma das variaveis QT_MAT_*  maior que 0
  filter(
    rowSums(select(., starts_with("QT_MAT")) > 0) > 0
  ) %>%
  ### Adiocionar coluna de ano referencia
  mutate(
    ANO = ano) 


### Substituir registros invalidos por NA
censo_escolar_indicadores[censo_escolar_indicadores == 88888] <- NA

### Traduzir valores das variaveis

censo_escolar_indicadores$TP_SITUACAO_FUNCIONAMENTO <- "Ativa"

censo_escolar_indicadores <- censo_escolar_indicadores %>%
  mutate(TP_DEPENDENCIA = recode(TP_DEPENDENCIA,
                                 `1` = "Federal",
                                 `2` = "Estadual",
                                 `3` = "Municipal",
                                 `4` = "Privada"))

######################################################################################################

### Transformar variaveis em uma unica variavel
censo_escolar_indicadores <- censo_escolar_indicadores %>%
  mutate(
    ### Psicologo ou assitente social
    IN_PSICOLOGO_ASSIST_SOCIAL = ifelse(
      IN_PROF_PSICOLOGO == '1' | IN_PROF_ASSIST_SOCIAL == '1', 
      '1', 
      '0'
    ),
    ### Patio coberto ou descoberto
    IN_PATIO = ifelse(
      IN_PATIO_DESCOBERTO == '1' | IN_PATIO_COBERTO == '1', 
      '1', 
      '0'
    )
  )

### Excluir antigas variaveis
censo_escolar_indicadores <- censo_escolar_indicadores %>% 
  select(
    -IN_PATIO_COBERTO,
    -IN_PATIO_DESCOBERTO,
    -IN_PROF_NUTRICIONISTA,
    -IN_PROF_PSICOLOGO
  )

######################################################################################################
## Ler arquivos de indicadores e taxas sobre educacao 
## (arquivos gerados na etapa 04.02)

### SAEB e IDEB

#### Fundamental I (anos iniciais)
ideb_fund_ai <- read_delim("ideb_fund_ai.csv") %>%
  mutate(CO_ENTIDADE = as.character(CO_ENTIDADE)) %>%
  mutate_at(vars(-CO_ENTIDADE), as.numeric)

#### Fundamental II (anos finais)
ideb_fund_af <- read_delim("ideb_fund_af.csv") %>%
  mutate(CO_ENTIDADE = as.character(CO_ENTIDADE)) %>%
  mutate_at(vars(-CO_ENTIDADE), as.numeric)

#### Ensino Medio
ideb_med <- read_delim("ideb_med.csv") %>%
  mutate(CO_ENTIDADE = as.character(CO_ENTIDADE)) %>%
  mutate_at(vars(-CO_ENTIDADE), as.numeric)

### Inse
inse <- read_delim("inse.csv", delim = ",") %>%
  mutate(CO_ENTIDADE = as.character(CO_ENTIDADE)) %>%
  mutate_at(vars(-CO_ENTIDADE), as.numeric)

### Taxas de Abandono e Reprovacao
tatr <- read_delim("taxas_reprovacao_abandono.csv") %>%
  mutate(CO_ENTIDADE = as.character(CO_ENTIDADE)) %>%
  mutate_at(vars(-CO_ENTIDADE), as.numeric)

### Taxa Distorcao Idade-Serie
tdi <- read_delim("taxa_dist_idserie.csv") %>%
  mutate(CO_ENTIDADE = as.character(CO_ENTIDADE)) %>%
  mutate_at(vars(-CO_ENTIDADE), as.numeric)


## Unir censo e indicadores/taxas
censo_escolar_indicadores <- censo_escolar_indicadores %>%
  left_join(ideb_fund_ai, by = "CO_ENTIDADE") %>%
  left_join(ideb_fund_af, by = "CO_ENTIDADE") %>%
  left_join(ideb_med, by = "CO_ENTIDADE") %>%
  left_join(inse, by = "CO_ENTIDADE") %>%
  left_join(tatr, by = "CO_ENTIDADE") %>%
  left_join(tdi, by = "CO_ENTIDADE")




# Definir variáveis numéricas
variaveis_num <- c("IDEB_FUND_AI", 
                   #"SAEB_FUND_AI", 
                   "IDEB_FUND_AF", 
                   #"SAEB_FUND_AF",
                   "IDEB_MED", 
                   #"SAEB_MED", 
                   "INSE", 
                   "TA_FUN_AI", 
                   "TA_FUN_AF",
                   "TA_MED", 
                   "TR_FUN_AI", 
                   "TR_FUN_AF", 
                   "TR_MED", 
                   "TDI_FUN_AI", 
                   "TDI_FUN_AF", 
                   "TDI_MED")

# Ajustar as variáveis numéricas
censo_escolar_indicadores[variaveis_num] <- lapply(censo_escolar_indicadores[variaveis_num], as.numeric)

# Ajustar nomes das colunas
colnames(censo_escolar_indicadores) <- colnames(censo_escolar_indicadores) %>%
  gsub("CO_", "ID_", .) %>%  # Substituir prefixo "CO_" por "ID_"
  gsub("NO_ENTIDADE", "NO_ESCOLA", .) %>%  # Corrigir nome da entidade para escola
  gsub("FUN", "FUND", ., ignore.case = TRUE) %>%  # Corrigir "FUN" para "FUND"
  tolower()  # Converter para letras minúsculas

# Modificar nome da variável "id_entidade" para "id_escola"
colnames(censo_escolar_indicadores)[colnames(censo_escolar_indicadores) == "id_entidade"] <- "id_escola"

# ------------------------------ #
# Escrever arquivo de dados (.csv)
# ------------------------------ #

write.csv(censo_escolar_indicadores, file = "escolas_indicadores.csv", row.names = FALSE)


