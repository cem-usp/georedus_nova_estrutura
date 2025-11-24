#### Libraries ####

library(tidyverse)
library(knitr)
library(sf)
library(sp)
library(tidyr)
library(geobr)
library(gtable)
#library(rgdal)
#library(rgeos)
library(grid)
library(raster)
library(data.table)
library(spdep)
library(scales)
#library('microdadosBrasil')
library(expss)
library(ineq)
library(DescTools)
library(mipfp)
library(ipfp)
library(questionr)
library(seg)
#library(ggsn)
library(splitstackshape)
library(BAMMtools)
library(fs)
library(readr)
library(matrixStats)
#library(SDMTools)
library(dineq)
library(reldist)
library(OasisR)
library(spatialreg)
library(magrittr)


mutate <- dplyr::mutate
select <- dplyr::select
filter <- dplyr::filter
rename <- dplyr::rename
distinct <- dplyr::distinct
pull <- dplyr::pull
summarize <- dplyr::summarize
nest <- tidyr::nest

setwd("C:/Users/taina.bittencourt/OneDrive - fnp.org.br/Documentos/GeoRedus/Analise")

# Replication codes

states <- c("AC","AL","AM","AP","BA","CE","DF","ES","GO","MA","MG","MS","MT","PA","PB","PE","PI","PR","RJ","RN","RO","RR","RS","SC","SE","SP","TO")
states2 <- c(states[states!="SP"],"SP1","SP2_RM")
states3 <- c(states[states!="SP"],"SP_Exceto_Capital","SP_Capital")

#st_codes <- c("41","33","35","29","23")

#### Education #### 

# Manual download of Catálogo de escolas: https://inepdata.inep.gov.br/analytics/saw.dll?Dashboard

# Manual download IDEB: https://www.gov.br/inep/pt-br/areas-de-atuacao/pesquisas-estatisticas-e-indicadores/ideb/resultados

#  Download of Censo Escolar:
anos <-seq(2010,2022,1)
inep_url <- "https://download.inep.gov.br/dados_abertos/microdados_censo_escolar_"
inep_dir <- "Inputs/INEP_Censo_Escolar/"
cod_inep <- c(paste0(anos,".zip"))

tibble(url = paste0(inep_url,cod_inep),
       destfile = paste0(inep_dir,cod_inep)) %>%
  pmap(download.file)

# Unzip
tibble(zipfile = paste0(inep_dir,cod_inep),
       exdir = substr(inep_dir,1,nchar(inep_dir)-1)) %>%
  pmap(zip::unzip)

# Database

escolas <- read_csv2("Inputs/INEP_Catalogo_Escolas/Análise - Tabela da lista das escolas - Detalhado.csv")
colnames(escolas) <- escolas[1,]
escolas <- escolas[-1,]

censo_escolar <- NULL
for(ano in anos){
  a <- list.files(paste0(inep_dir,"microdados_ed_basica_",ano,"/dados/"),pattern = "csv",full.names = T) %>%
    read_delim(delim = ";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1")) %>%
    mutate_all(as.character)
  censo_escolar <- censo_escolar %>% bind_rows(a)
}

censo_escolar %>%
  filter(ano == 2022) %>%
  group_by(IN_MATERIAL_PED_MULTIMIDIA) %>%
  summarise(n = n()) %>%
  ungroup() %>%
  mutate(pct = n/sum(n))

censo_escolar %>%
  filter(ano == 2022) %>%
  summarise(media = mean(as.numeric(QT_DESKTOP_ALUNO),na.rm = T),
            sd = sd(as.numeric(QT_DESKTOP_ALUNO), na.rm = T))

# Merge Catalogo de escolas + Censo Escolar
equip_educacao <- escolas %>% left_join(censo_escolar,by=c("Código INEP"="CO_ENTIDADE")) %>%
  filter(`Categoria Administrativa` == "Pública") %>%
  filter(TP_SITUACAO_FUNCIONAMENTO == 1) %>%
  mutate(vagas_EI = QT_MAT_INF,
         vagas_EF_AI = QT_MAT_FUND_AI,
         vagas_EF_AF = QT_MAT_FUND_AF,
         vagas_EM = QT_MAT_MED,
         vagas_EJA_FUND = QT_MAT_EJA_FUND,
         vagas_EJA_MED = QT_MAT_EJA_MED) %>%
  mutate(salas_clima_pct = )

#equip_educacao %>% write_csv("escolas_br.csv")
#equip_educacao %>% filter(CO_MUNICIPIO == "3550308") %>% write_csv("escolas_sp.csv")

#### DATASUS #### 

# Manual download of CNES: https://cnes.datasus.gov.br/pages/downloads/arquivosBaseDados.jsp (November each year)
anos <- seq(2018,2023,1)
cnes_dir <- "Inputs/CNES/"
cod_cnes <- c(paste0("BASE_DE_DADOS_CNES_",anos,"11.zip"))

# Unzip
tibble(zipfile = paste0(cnes_dir,cod_cnes),
       exdir = paste0(cnes_dir,anos)) %>%
  pmap(unzip)

# Fix some missing columns
list.files(paste0(cnes_dir,anos),pattern = "tbEstabelecimento",full.names = T)[1] %>%
  read_delim(delim = ";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1")) %>%
  mutate(ST_CONTRATO_FORMALIZADO = NA) %>%
  write_delim(list.files(paste0(cnes_dir,anos),pattern = "tbEstabelecimento",full.names = T)[1],delim = ";")

for(i in 1:3){
  list.files(paste0(cnes_dir,anos),pattern = "tbCargaHorariaSus",full.names = T)[i] %>%
    read_delim(delim = ";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1")) %>%
    mutate(QT_CARGA_HORARIA_OUTROS = NA,
           QT_CARGA_HOR_HOSP_SUS = NA) %>%
    write_delim(list.files(paste0(cnes_dir,anos),pattern = "tbCargaHorariaSus",full.names = T)[i],delim = ";")
}

for(i in 1:3){
  list.files(paste0(cnes_dir,anos),pattern = "rlEstabEquip",full.names = T)[i] %>%
    read_delim(delim = ";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1")) %>%
    mutate(QT_CARGA_HORARIA_OUTROS = NA,
           QT_CARGA_HOR_HOSP_SUS = NA) %>%
    write_delim(list.files(paste0(cnes_dir,anos),pattern = "tbCargaHorariaSus",full.names = T)[i],delim = ";")
}

# Organizar os dadosDatabasetab <- list.files(paste0(cnes_dir,anos[6]),pattern = "tbEstabelecimento",full.names = T) %>%
    read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  mutate(ano_atual = str_sub(`TO_CHAR(DT_ATUALIZACAO,'DD/MM/YYYY')`,-4,-1)) %>%
  mutate(CO_UNIDADE = as.character(CO_UNIDADE)) %>%
  select(ano_base,CO_UNIDADE,CO_TIPO_ESTABELECIMENTO,CO_ESTADO_GESTOR,CO_MUNICIPIO_GESTOR,CO_REGIAO_SAUDE,NU_LATITUDE,NU_LONGITUDE)

estab %>%
  filter(ano_base == 2023) %>%
  group_by(CO_UNIDADE) %>%
  filter(row_number() == max(row_number())) %>%
  ungroup() %>%
  group_by(CO_TIPO_ESTABELECIMENTO) %>%
  summarise(n = n()) %>%
  arrange(desc(n)) 

cbo <- list.files(paste0(cnes_dir,anos),pattern = "tbAtividadeProfissional",full.names = T) %>%
  read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  filter(TP_CBO_SAUDE == "S") %>%
  filter(grepl("MEDICO",DS_ATIVIDADE_PROFISSIONAL)) %>%
  filter(!grepl("MEDICO VETERINARIO|TECNICO|SOCORRISTA|BIOMEDICO",DS_ATIVIDADE_PROFISSIONAL)) %>%
  select(CO_CBO) %>%
  unlist() %>%
  unique()

# Carga horaria SUS
carga_sus <- list.files(paste0(cnes_dir,anos),pattern = "tbCargaHorariaSus",full.names = T) %>%
  read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  filter(CO_CBO %in% cbo) %>%
  filter(TP_SUS_NAO_SUS == "S") %>%
  group_by(ano_base,CO_UNIDADE) %>%
  summarise(QT_CARGA_HORARIA_AMBULATORIAL = sum(QT_CARGA_HORARIA_AMBULATORIAL,na.rm=T)) %>%
  ungroup() %>%
  mutate(medicos40h = QT_CARGA_HORARIA_AMBULATORIAL/40)

equip_saude <- estab %>% left_join(carga_sus,by=c("ano_base","CO_UNIDADE"))

# Professionals
equipe_prof <- list.files(paste0(cnes_dir,anos),pattern = "rlEstabEquipeProf",full.names = T) %>%
  read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  filter(CO_CBO %in% cbo) %>%
  filter(TP_SUS_NAO_SUS == "S") %>%
  group_by(ano_base,CO_UNIDADE) %>%
  summarise(medicos = n()) %>%
  ungroup() %>%
  mutate(CO_UNIDADE = as.character(CO_UNIDADE)) 

equip_saude <- equip_saude %>% left_join(equipe_prof,by=c("ano_base","CO_UNIDADE"))

# Quality
servicos <- list.files(paste0(cnes_dir,anos),pattern = "rlEstabServClass",full.names = T) %>%
  read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  group_by(ano_base,CO_UNIDADE) %>%
  summarise(servicos = n_distinct(CO_SERVICO)) %>%
  ungroup() %>%
  mutate(CO_UNIDADE = as.character(CO_UNIDADE)) 

equipamentos <- list.files(paste0(cnes_dir,anos),pattern = "rlEstabEquipamento",full.names = T) %>%
  read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  group_by(ano_base,CO_UNIDADE) %>%
  summarise(equipamentos = sum(QT_EXISTENTE)) %>%
  ungroup() %>%
  mutate(CO_UNIDADE = as.character(CO_UNIDADE)) 

comissao <- list.files(paste0(cnes_dir,anos),pattern = "rlEstabProfComissao",full.names = T) %>%
    read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
    mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
    mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
    group_by(ano_base,CO_UNIDADE) %>%
    summarise(comissoes = n_distinct(CO_COMISSAO)) %>%
    ungroup() %>%
    mutate(CO_UNIDADE = as.character(CO_UNIDADE))

comissão %>%
  filter(is.na(XXX)) %>%
  summarise(n = n())

profissionais <- list.files(paste0(cnes_dir,anos),pattern = "rlEstabEquipeProf",full.names = T) %>%
  read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  group_by(ano_base,CO_UNIDADE) %>%
  summarise(profissionais = n_distinct(CO_CBO)) %>%
  ungroup() %>%
  mutate(CO_UNIDADE = as.character(CO_UNIDADE)) 

horas <- list.files(paste0(cnes_dir,anos),pattern = "tbEstabHorarioAtend",full.names = T) %>%
  read_delim(delim=";",locale=locale(decimal_mark=",",grouping_mark=".",encoding="latin1"),id="ano_base") %>%
  mutate(ano_base = gsub(cnes_dir,"",ano_base)) %>%
  mutate(ano_base = as.numeric(gsub("\\/.*","",ano_base))) %>%
  mutate(horas = as.numeric(substr(HR_FIM_ATENDIMENTO,1,2))-as.numeric(substr(HR_INICIO_ATENDIMENTO,1,2))) %>%
  group_by(ano_base,CO_UNIDADE) %>%
  summarise(horas_semanais = sum(horas)) %>%
  ungroup() %>%
  mutate(CO_UNIDADE = as.character(CO_UNIDADE)) 

equip_saude <- equip_saude %>%
  left_join(servicos,by=c("ano_base","CO_UNIDADE")) %>%
  left_join(equipamentos,by=c("ano_base","CO_UNIDADE")) %>%
  left_join(comissao,by=c("ano_base","CO_UNIDADE")) %>%
  left_join(profissionais,by=c("ano_base","CO_UNIDADE")) %>%
  left_join(horas,by=c("ano_base","CO_UNIDADE"))

equip_saude %>%
  filter(ano_base == 2023) %>%
  group_by(CO_TIPO_ESTABELECIMENTO) %>%
  summarise(medicos40h = sum(medicos40h,na.rm=T),
            medicos = sum(medicos40h,na.rm=T)) %>%
  print(n=100)

#### CRAS ####




#### SISAN ####



                         