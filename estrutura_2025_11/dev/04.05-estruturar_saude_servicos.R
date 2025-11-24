pacman::p_load(tidyverse, readxl, read.dbc)

## Ler arquivo referente aos municipios de regioes metropolitanas selecionadas

rm <- read_delim('rm_listagem.csv', delim = ",", locale = locale(
  decimal_mark = ",", 
  grouping_mark = ".", 
  encoding = "latin1")
) %>%
  mutate(COD_MUN = as.character(COD_MUN),
         COD_MUN = str_sub(COD_MUN, 1, -2))


# Arquivos CNES - site ----
estabelecimentos_s <- read_delim(
  "tbEstabelecimento202311.csv",
  delim = ";",
  locale = locale(decimal_mark = ",", grouping_mark = ".", encoding = "latin1"),
  col_types = cols(
    CO_UNIDADE = col_character(),
    CO_CNES = col_character(),
    NIVEL_DEP = col_double(),
    CO_TIPO_ESTABELECIMENTO = col_character(),
    NO_FANTASIA = col_character(),
    NO_RAZAO_SOCIAL = col_character(),
    CO_ESTADO_GESTOR = col_character(),
    CO_MUNICIPIO_GESTOR = col_character(),
    CO_REGIAO_SAUDE = col_character(),
    CO_CEP = col_character(),
    NU_ENDERECO = col_character(),
    NO_LOGRADOURO = col_character(),
    NU_LATITUDE = col_character(),
    NU_LONGITUDE = col_character(),
    CO_MOTIVO_DESAB = col_character()
  )) %>%
  dplyr::select(
    CO_UNIDADE,
    CO_CNES,
    NIVEL_DEP,
    CO_TIPO_ESTABELECIMENTO,
    NO_FANTASIA,
    NO_RAZAO_SOCIAL,
    CO_ESTADO_GESTOR,
    CO_MUNICIPIO_GESTOR,
    CO_REGIAO_SAUDE,
    NO_LOGRADOURO,
    NU_ENDERECO,
    NO_BAIRRO,
    CO_CEP,
    NU_LATITUDE,
    NU_LONGITUDE,
    CO_MOTIVO_DESAB
  ) %>% 
  filter(NIVEL_DEP != 1 & is.na(CO_MOTIVO_DESAB)) %>%
  filter(CO_MUNICIPIO_GESTOR %in% rm$COD_MUN)

  
# Tipo Estabelecimento 

tipo_estab <- read_delim(
  "tbTipoEstabelecimento202311.csv",
  delim = ";", 
  locale = locale(decimal_mark = ",",    
                    grouping_mark = ".", 
                    encoding = "latin1"))
# Junção 
estabelecimentos_s <- estabelecimentos_s %>%
  left_join(tipo_estab)


# Arquivos CNES - DATASUS ----
arqs <- list.files("CNES/")

# Estabelecimentos

arqs_st <- arqs[grep("^ST", arqs)]

estabelecimentos <- lapply(paste0("CNES/",arqs_st), read.dbc)
estabelecimentos <- do.call(rbind, estabelecimentos) 
estabeliecimentos_d <- estabelecimentos %>%
  filter(VINC_SUS ==1) %>%
  mutate(LEITOS_Q = QTLEITP1 + QTLEITP2 + QTLEITP3,
         LEITOS = case_when(LEITHOSP == 1 ~ "Sim",
                            LEITHOSP == 0 ~ "Não",
                            TRUE ~ as.character(LEITHOSP)), # LEITOS HOSPITALARES-CIRPURGICOS, CLÍNICOS E COMPLEMENTARES
         QTINSTUE = QTINST01+ QTINST02+QTINST03+QTINST04+QTINST05+QTINST06+QTINST07+QTINST08+QTINST09+QTINST10+QTINST11+QTINST12+QTINST13+QTINST14,
         INSTUE = case_when(URGEMERG == 1 ~ "Sim",
                            URGEMERG == 0 ~ "Não",
                            T ~ URGEMERG), # INSTALAÇÃO FÍSICA de URGÊNCIA/EMERGÊNCIA 
         QTINSTAA = QTINST15+ QTINST16+QTINST17+QTINST18+QTINST19+QTINST20+QTINST21+QTINST22+QTINST23+QTINST24+QTINST25+QTINST26+QTINST27+QTINST28+QTINST29+QTINST30,
         INSTAA = case_when(ATENDAMB == 1 ~ "Sim",
                            ATENDAMB == 0 ~ "Não",
                            T ~ ATENDAMB), # INSTALAÇÃO FÍSICA de ATENDIMENTO AMBULATORIAL
         QTINSTCC = QTINST31+ QTINST32+QTINST33,
         INSTCC = case_when(CENTRCIR == 1 ~ "Sim",
                            CENTRCIR == 0 ~ "Não",
                            T ~ CENTRCIR), # INSTALAÇÃO FÍSICA de ATENDIMENTO HOSPITALAR - CENTRO CIRÚRGICO
         QTINSTCO = QTINST34+ QTINST35+QTINST36 +QTINST37 ,
         INSTCO = case_when(CENTROBS == 1 ~ "Sim",
                            CENTROBS == 0 ~ "Não",
                            T ~ CENTROBS), # INSTALAÇÃO FÍSICA de ATENDIMENTO HOSPITALAR - CENTRO OBSTÉTRICO
         QTINSTUN = QTLEIT05+ QTLEIT06+QTLEIT07+QTLEIT09+QTLEIT19+QTLEIT20+QTLEIT21+QTLEIT22+QTLEIT23+QTLEIT32+QTLEIT34+QTLEIT38+QTLEIT39+QTLEIT40,
         INSTUN = case_when(CENTRNEO == 1 ~ "Sim",
                            CENTRNEO == 0 ~ "Não",
                            T ~ CENTRNEO), # INSTALAÇÃO FÍSICA de ATENDIMENTO HOSPITALAR - UNIDADE NEONATAL
         INSTAH = case_when(ATENDHOS == 1 ~ "Sim",
                            ATENDHOS == 0 ~ "Não",
                            T ~ ATENDHOS), # INSTALAÇÃO FÍSICA de ATENDIMENTO HOSPITALAR,
         TP_UNID_DESC = case_when(
           TP_UNID == '01' ~ "POSTO DE SAUDE",
           TP_UNID == '02' ~ "CENTRO DE SAUDE/UNIDADE BASICA",
           TP_UNID == '04' ~ "POLICLINICA",
           TP_UNID == '05' ~ "HOSPITAL GERAL",
           TP_UNID == '07' ~ "HOSPITAL ESPECIALIZADO",
           TP_UNID == 15 ~ "UNIDADE MISTA",
           TP_UNID == 20 ~ "PRONTO SOCORRO GERAL",
           TP_UNID == 21 ~ "PRONTO SOCORRO ESPECIALIZADO",
           TP_UNID == 22 ~ "CONSULTORIO ISOLADO",
           TP_UNID == 32 ~ "UNIDADE MOVEL FLUVIAL",
           TP_UNID == 36 ~ "CLINICA/CENTRO DE ESPECIALIDADE",
           TP_UNID == 39 ~ "UNIDADE DE APOIO DIAGNÓSTICO E TERAPIA (SADT ISOLADO)",
           TP_UNID == 40 ~ "UNIDADE MOVEL TERRESTRE",
           TP_UNID == 42 ~ "UNIDADE MOVEL DE NIVEL PRE-HOSPITALAR NA AREA DE URGENCIA",
           TP_UNID == 43 ~ "FARMACIA",
           TP_UNID == 50 ~ "UNIDADE DE VIGILANCIA EM SAUDE",
           TP_UNID == 60 ~ "COOPERATIVA OU EMPRESA DE CESSAO DE TRABALHADORES NA SAUDE",
           TP_UNID == 61 ~ "CENTRO DE PARTO NORMAL - ISOLADO",
           TP_UNID == 62 ~ "HOSPITAL/DIA - ISOLADO",
           TP_UNID == 67 ~ "LABORATORIO CENTRAL DE SAUDE PUBLICA LACEN",
           TP_UNID == 68 ~ "CENTRAL DE GESTAO EM SAUDE",
           TP_UNID == 69 ~ "CENTRO DE ATENCAO HEMOTERAPIA E OU HEMATOLOGICA",
           TP_UNID == 70 ~ "CENTRO DE ATENCAO PSICOSSOCIAL",
           TP_UNID == 71 ~ "CENTRO DE APOIO A SAUDE DA FAMILIA",
           TP_UNID == 72 ~ "UNIDADE DE ATENCAO A SAUDE INDIGENA",
           TP_UNID == 73 ~ "PRONTO ATENDIMENTO",
           TP_UNID == 74 ~ "POLO ACADEMIA DA SAUDE",
           TP_UNID == 75 ~ "TELESSAÚDE",
           TP_UNID == 76 ~ "CENTRAL DE REGULACAO MEDICA DAS URGENCIAS",
           TP_UNID == 77 ~ "SERVIÇO DE ATENCAO DOMICILIAR ISOLADO(HOME CARE)",
           TP_UNID == 78 ~ "UNIDADE DE ATENCAO EM REGIME RESIDENCIAL",
           TP_UNID == 79 ~ "OFICINA ORTOPEDICA",
           TP_UNID == 80 ~ "LABORATORIO DE SAUDE PUBLICA",
           TP_UNID == 81 ~ "CENTRAL DE REGULACAO DO ACESSO",
           TP_UNID == 82 ~ "CENTRAL DE NOTIFICACAO, CAPTACAO E DISTRIB DE ORGAOS ESTADUAL",
           TP_UNID == 83 ~ "POLO DE PREVENCAO DE DOENCAS E AGRAVOS E PROMOCAO DA SAUDE",
           TP_UNID == 84 ~ "CENTRAL DE ABASTECIMENTO",
           TP_UNID == 85 ~ "CENTRO DE IMUNIZACAO",
           T ~ "DESCONHECIDO"),
         CLIENTEL = case_when(CLIENTEL == "01" ~ "Atendimento de demanda espontânea",
                              CLIENTEL == "02" ~ "Atendimento de demanda referenciada",
                              CLIENTEL == "03" ~ "Atendimento de demanda espontânea e referenciada",
                              CLIENTEL == "00" ~ "Fluxo de Clientela não exigido",
                              CLIENTEL == "99" ~ "Fluxo de Clientela não informado"),
         TURNO_AT = case_when(TURNO_AT == "01" ~ "MANHÃ",
                              TURNO_AT == "02" ~ "TARDE",
                              TURNO_AT == "03" ~ "MANHÃ E TARDE",
                              TURNO_AT == "04" ~ "MANHÃ, TARDE E NOITE",
                              TURNO_AT == "05" ~ "INTERMITENTE",
                              TURNO_AT == "06" ~ "24 HORAS",
                              TURNO_AT == "00" ~ "NOITE")
  ) %>%
  dplyr::select(c(CNES, CODUFMUN, COD_CEP, ATIVIDAD, CLIENTEL, TP_UNID_DESC, TURNO_AT, 
                  LEITOS_Q, LEITOS, QTINSTUE, INSTUE, QTINSTAA, INSTAA, QTINSTCC, INSTCC,
                  QTINSTCO, INSTCO, QTINSTUN, INSTUN, INSTAH))


# Profissionais 
profs <- list.files("Profissionais/")
profs <- lapply(paste0("Profissionais/",profs), read_csv)
profs <- do.call(rbind, profs) 

cbo <- read_delim("CBO/CBO2002 - Ocupacao.csv", 
                                      delim = ";", escape_double = FALSE, locale = locale(encoding = "ISO-8859-1"), 
                                      trim_ws = TRUE) %>%
  rename(CBO = CODIGO)

profs <- profs %>%
  left_join(cbo) %>%
  mutate(TITULO = case_when(
          CBO == 223100000000 ~ "Médico",
          CBO == 2231000000000 ~ "Médico",
          T ~ TITULO
          ),
         MEDICO = case_when(
          str_detect(TITULO, "Médico") & !str_detect(TITULO, "Médico veterinário") ~ 1,
          T ~ 0
         ))


profs_sus <- profs %>%
  filter(PROF_SUS == 1) %>%
  group_by(CNES) %>%
  summarise(horas = sum(HORAOUTR, HORAHOSP, HORA_AMB, na.rm = F),
            profs = n(),
            esp = length(unique(CBO)),
            qt_medico = sum(MEDICO))

# Equipes

arqs_eq <- arqs[grep("^EP", arqs)]
equipes <- lapply(paste0("CNES/",arqs_eq), read.dbc)
equipes <- do.call(rbind, equipes) 

equipes_sus <- equipes %>%
  filter(VINC_SUS == 1 & TP_DESAT == 0) %>%
  group_by(CNES) %>%
  summarise(equipes_dif = length(unique(TIPO_EQP)),
            equipes = n())

# Equipamentos  

arqs_eqm <- arqs[grep("^EQ", arqs)]
equipamentos <- lapply(paste0("CNES/",arqs_eqm), read.dbc)
equipamentos <- do.call(rbind, equipamentos) 

equipamentos_sus <- equipamentos %>%
  filter(IND_SUS == 1) %>%
  group_by(CNES) %>%
  summarise(equipamentos = sum(QT_EXIST, na.rm = T),
            equipamentos_dif = length(unique(CODEQUIP)))


# Leitos 

arqs_lt <- arqs[grep("^LT", arqs)]
leitos <- lapply(paste0("CNES/",arqs_lt), read.dbc)
leitos <- do.call(rbind, leitos) 

leitos_sus <- leitos %>%
  group_by(CNES) %>%
  summarise(leitos_sus = sum(QT_SUS, na.rm = T),
            leitos_dif = length(unique(TP_LEITO)))

# Junção bancos

estabelecimentos <- estabeliecimentos_d %>%
  left_join(profs_sus) %>%
  left_join(equipes_sus) %>%
  left_join(leitos_sus) %>%
  left_join(equipamentos_sus)


# Traduzir código dos municípios

co_sg_uf <- c(
  "11" = "RO",
  "12" = "AC",
  "13" = "AM",
  "14" = "RR",
  "15" = "PA",
  "16" = "AP",
  "17" = "TO",
  "21" = "MA",
  "22" = "PI",
  "23" = "CE",
  "24" = "RN",
  "25" = "PB",
  "26" = "PE",
  "27" = "AL",
  "28" = "SE",
  "29" = "BA",
  "31" = "MG",
  "32" = "ES",
  "33" = "RJ",
  "35" = "SP",
  "41" = "PR",
  "42" = "SC",
  "43" = "RS",
  "50" = "MS",
  "51" = "MT",
  "52" = "GO",
  "53" = "DF"
)

# Ler arquivo de correspondências
municpios_ibge <- read_excel('COMPOSICAO_BRASIL_MUNICIPIO_2020.xlsx') %>%
  select(`Código Município Completo`, Nome_Município, UF) %>%
  mutate(
    CO_MUNICIPIO = str_sub(`Código Município Completo`, 1, -2),
    NO_MUNICIPIO = Nome_Município
  ) %>%
  mutate(SG_UF = recode(UF, !!!co_sg_uf)) %>% 
  select(SG_UF, CO_MUNICIPIO, NO_MUNICIPIO)



# Junção Site e DataSUS ----

est <- estabelecimentos_s %>%
  dplyr::select(NO_LOGRADOURO, CO_ESTADO_GESTOR, CO_CEP, NO_BAIRRO, CO_MUNICIPIO_GESTOR, DS_TIPO_ESTABELECIMENTO, NU_ENDERECO, CO_UNIDADE, CO_CNES, NU_LATITUDE, NU_LONGITUDE) %>%
  left_join(estabelecimentos, by = c("CO_CNES" = "CNES")) %>%
  filter(DS_TIPO_ESTABELECIMENTO %in% c("AMBULATORIO", 
                                        "HOSPITAL",
                                        "PRONTO ATENDIMENTO",
                                        "UNIDADE BASICA DE SAUDE"
  )) %>%
  left_join(municpios_ibge, by = c("CO_MUNICIPIO_GESTOR" = "CO_MUNICIPIO"))


write.csv(est, "estabelecimentos_saude_indicadores_loc_RMs.csv", row.names = F)

# # RM
# rms <- read_excel("//192.168.12.2/fnp/2024/4. Executiva/6. Dados e gráficos/Trabalhos Phill/10 - População e RM's/Composicao_RM_2023.xls") |>
#   mutate(CO_MUNICIPIO_GESTOR = str_sub(COD_MUN, 1,-2)) |>
#   dplyr::select(LABEL_CATMETROPOL, CO_MUNICIPIO_GESTOR) |>
#   rename(CODUFMUN = CO_MUNICIPIO_GESTOR)
# 
# rms_est <- est %>%
#   left_join(rms) %>%
#   filter(!is.na(LABEL_CATMETROPOL)) %>%
#   dplyr::select(-LABEL_CATMETROPOL)
# 
# # Análise Dados Válidos
# 
# est_val <- est  %>%
#   group_by(DS_TIPO_ESTABELECIMENTO, CODUFMUN) %>%
#   summarise(
#     CARGA_HOR_SUS_TOTAL = round(sum(!is.na(horas)) / n() * 100, 2),
#     PROFISSIONAIS = round(sum(!is.na(profs)) / n() * 100, 2),
#     ESPECIALIDADES = round(sum(!is.na(esp)) / n() * 100, 2),
#     EQUIPES_DIFF = round((sum(!is.na(equipes_dif))) / n() * 100, 2),
#     EQUIPES = round((sum(!is.na(equipes))) / n() * 100, 2),
#     LEITOS_SUS = round((sum(!is.na(leitos_sus))) / n() * 100, 2),
#     LEITOS_DIF = round((sum(!is.na(leitos_dif))) / n() * 100, 2),
#     EQUIPAMENTOS = round((sum(!is.na(equipamentos))) / n() * 100, 2),
#     EQUIPAMENTOS_DIF = round((sum(!is.na(equipamentos_dif))) / n() * 100, 2),
#   ) %>%
#   ungroup() %>%
#   filter(DS_TIPO_ESTABELECIMENTO %in% c("AMBULATORIO", 
#                                         "HOSPITAL",
#                                         "PRONTO ATENDIMENTO",
#                                         "UNIDADE BASICA DE SAUDE"
#   ))
# 
# gerar_boxplot_estabelecimento <- function(banco, tipo_estabelecimento) {
#   # Filtrar pelo tipo de estabelecimento e transformar os dados
#   dados_filtrados <- banco %>%
#     filter(DS_TIPO_ESTABELECIMENTO == tipo_estabelecimento) %>%
#     pivot_longer(
#       cols = -c(DS_TIPO_ESTABELECIMENTO, CODUFMUN), # Colunas fixas
#       names_to = "variavel", # Nova coluna para variáveis
#       values_to = "perc"    # Nova coluna para valores
#     )
#   
#   # Gerar o boxplot
#   ggplot(dados_filtrados, aes(x = variavel, y = perc, fill = variavel)) +
#     geom_boxplot() +
#     labs(
#       title = paste("Boxplot para", tipo_estabelecimento),
#       x = "Variáveis",
#       y = "Porcentagem de Valores Válidos"
#     ) +
#     theme_minimal() +
#     theme(legend.position = "none")
# }
# 
# gerar_boxplot_estabelecimento(est_val, "AMBULATORIO")
# gerar_boxplot_estabelecimento(est_val, "UNIDADE BASICA DE SAUDE")
# gerar_boxplot_estabelecimento(est_val, "PRONTO ATENDIMENTO")
# gerar_boxplot_estabelecimento(est_val, "HOSPITAL")
# 
# 
# # Análise Respostas Dicotômicas
# 
# est_dt <- est  %>%
#   group_by(DS_TIPO_ESTABELECIMENTO, CODUFMUN) %>%
#   summarise(
#     LEITOS = round(sum(LEITOS == "Sim") / n() * 100, 2),
#     INSTUE = round(sum(INSTUE == "Sim") / n() * 100, 2),
#     INSTAA = round(sum(INSTUE == "Sim") / n() * 100, 2),
#     INSTCC = round(sum(INSTUE == "Sim") / n() * 100, 2),
#     INSTCO = round(sum(INSTUE == "Sim") / n() * 100, 2),
#     INSTUN = round(sum(INSTUE == "Sim") / n() * 100, 2),
#     INSTAH = round(sum(INSTUE == "Sim") / n() * 100, 2),
#   ) %>%
#   ungroup() %>%
#   filter(DS_TIPO_ESTABELECIMENTO %in% c("AMBULATORIO", 
#                                         "HOSPITAL",
#                                         "PRONTO ATENDIMENTO",
#                                         "UNIDADE BASICA DE SAUDE"
#   ))
# 
# '1'
# gerar_boxplot_estabelecimento(est_dt, "AMBULATORIO")
# gerar_boxplot_estabelecimento(est_dt, "UNIDADE BASICA DE SAUDE")
# gerar_boxplot_estabelecimento(est_dt, "PRONTO ATENDIMENTO")
# gerar_boxplot_estabelecimento(est_dt, "HOSPITAL")
# 
