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
#library(ggsn)
library(splitstackshape)
library(BAMMtools)
library(fs)
library(readr)
library(matrixStats)
#library(SDMTools)
library(dineq)
library(reldist)
library(zip)
library(readxl)

mutate <- dplyr::mutate
select <- dplyr::select
filter <- dplyr::filter
rename <- dplyr::rename
distinct <- dplyr::distinct
pull <- dplyr::pull
summarize <- dplyr::summarize
nest <- tidyr::nest

setwd("C:/Users/taina.bittencourt.FNP/OneDrive/Documentos/GeoRedus/Analise")


# Replication codes

states <- c("AC","AL","AM","AP","BA","CE","DF","ES","GO","MA","MG","MS","MT","PA","PB","PE","PI","PR","RJ","RN","RO","RR","RS","SC","SE","SP","TO")
states2 <- c(states[states!="SP"],"SP1","SP2_RM")
states3 <- c(states[states!="SP"],"SP_Exceto_Capital","SP_Capital")

#### Amostra #### 

# Links to access the data from IBGE website and to store it
ibge_url <- "ftp://ftp.ibge.gov.br/Censos/Censo_Demografico_2010/Resultados_Gerais_da_Amostra/Microdados/"
ibge_dir <- "Inputs/Censo_Amostra_2010/"
cod_ibge <- c(paste0(states2,".zip"))

# Download files
tibble(url = paste0(ibge_url,cod_ibge),
       destfile = paste0(ibge_dir,states2,".zip")) %>%
  pmap(download.file)

# Unzip files
tibble(zipfile = paste0(ibge_dir,states2,".zip"),
       exdir = substr(ibge_dir,1,nchar(ibge_dir)-1)) %>%
  pmap(unzip)

# Download documentation file
download.file(url = paste0(ibge_url,"Documentacao.zip"),destfile = "Inputs/Censo_Amostra_Documentacao.zip")

# Move files from census sample - standardize pattern (we downloaded just the metro region of SP)
file.rename(paste0(ibge_dir,"SP1"),paste0(ibge_dir,"SP"))
tibble(from = list.files(paste0(ibge_dir,"SP2-RM"),full.names = T),to  = paste0(ibge_dir,"SP")) %>% pmap(file.copy)
file.remove(list.files(paste0(ibge_dir,"SP2-RM"),full.names = T))
file.remove(paste0(ibge_dir,"SP2-RM"))

#### Universo #### 

# Links to access the data from IBGE website and to store it
ibge_url <- "ftp://ftp.ibge.gov.br/Censos/Censo_Demografico_2010/Resultados_do_Universo/Agregados_por_Setores_Censitarios/"
ibge_dir <- "Inputs/Censo_Universo_2010/"
cod_ibge <- c(paste0(states3,"_20231030.zip"))

# Download files
tibble(url=paste0(ibge_url,cod_ibge),
       destfile=paste0(ibge_dir,states3,".zip")) %>%
  pmap(download.file)

# Unzip files
tibble(zipfile=paste0(ibge_dir,states3,".zip"),
       exdir=substr(ibge_dir,1,nchar(ibge_dir)-1)) %>%
  pmap(zip::unzip)

# Download documentation file
download.file(url = paste0(ibge_url,"Documentacao_Agregado_dos_Setores_20231030.zip"),destfile = "Inputs/Censo_Universo_Documentacao.zip")

# Rename and organize files
file.rename(list.files(ibge_dir,full.names = T,pattern = "Base"),paste0(ibge_dir,states3))

# Rename and organize files for SP capital and state
file.rename(list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T),gsub("pessoa","Pessoa",list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T)))
file.rename(list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T),gsub("sp2","SP",list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T)))
file.rename(list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T),gsub("SP2","SP",list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T)))
file.rename(list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T),gsub("responsavel","Responsavel",list.files(paste0(ibge_dir,"SP_Exceto_Capital/CSV/"),full.names = T)))

file.rename(list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T),gsub("pessoa","Pessoa",list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T)))
file.rename(list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T),gsub("sp1","SP",list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T)))
file.rename(list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T),gsub("SP1","SP",list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T)))
file.rename(list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T),gsub("responsavel","Responsavel",list.files(paste0(ibge_dir,"SP_Capital/CSV/"),full.names = T)))

#### Shapefiles ####

# Links to access the data from IBGE website and to store it
ibge_url <- "ftp://geoftp.ibge.gov.br/organizacao_do_territorio/malhas_territoriais/malhas_de_setores_censitarios__divisoes_intramunicipais/censo_2010/setores_censitarios_shp/"
ibge_dir <- "Inputs/Censo_Shapefiles/"

# Download census tracts shapefiles
tibble(url=paste0(ibge_url,tolower(states),"/",tolower(states),"_setores_censitarios.zip")[-9],
       destfile=paste0(ibge_dir,states,"_setores.zip")[-9]) %>%
  pmap(download.file)
# GO manually downloaded due to inconsistences in the url

# Unzip census tracts shapefiles
tibble(zipfile=paste0(ibge_dir,states,"_setores.zip"),
       exdir=substr(ibge_dir,1,nchar(ibge_dir)-1)) %>%
  pmap(unzip)

# Download municipalities shapefiles
tibble(url=paste0(ibge_url,tolower(states),"/",tolower(states),"_municipios.zip"),
       destfile=paste0(ibge_dir,states,"_mun.zip")) %>%
  pmap(download.file)

# Unzip municipalities shapefiles
tibble(zipfile=paste0(ibge_dir,states,"_mun.zip"),
       exdir=substr(ibge_dir,1,nchar(ibge_dir)-1)) %>%
  pmap(unzip)

#### Database ####

dados <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/CSV/"),pattern = "Basico",full.names = T) %>%
  map_df(~read_csv2(.x,locale=locale(encoding="latin1")) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  select(Cod_setor,Cod_UF,Cod_municipio,Cod_bairro,V001,V003,V005,V009) %>%
  rename_at(c("V001","V003","V005","V009"),~(p=paste0("Basico_",.)))

dados <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/CSV/"),pattern = "Domicilio01",full.names = T) %>%
  map_df(~read_csv2(.x,locale=locale(encoding="latin1")) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  select(-Situacao_setor)
  #select(-c("Setor_Precoleta","Cod_Grandes Regiões","Nome_Grande_Regiao","Cod_UF","Nome_da_UF","Cod_meso","Nome_da_meso", "Cod_micro","Nome_da_micro","Cod_RM","Nome_da_RM","Cod_municipio","Nome_do_municipio","Cod_distrito","Nome_do_distrito","Cod_subdistrito","Nome_do_subdistrito","Cod_bairro","Nome_do_bairro","Situacao_setor"))
colnames(dados) <- c(colnames(dados)[1],paste0("Domicilio01_",colnames(dados)[2:length(dados)]))

aux <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/CSV/"),pattern = "Entorno02",full.names = T) %>%
  map_df(~read_csv2(.x,locale=locale(encoding="latin1")) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  select(-c("Setor_Precoleta","Cod_Grandes Regiões","Nome_Grande_Regiao","Cod_UF","Nome_da_UF","Cod_meso","Nome_da_meso", "Cod_micro","Nome_da_micro","Cod_RM","Nome_da_RM","Cod_municipio","Nome_do_municipio","Cod_distrito","Nome_do_distrito","Cod_subdistrito","Nome_do_subdistrito","Cod_bairro","Nome_do_bairro","Situacao_setor"))
colnames(aux) <- paste0("Entorno02_",colnames(aux))

dados <- dados %>%
  left_join(aux,by=c("Entorno01_Cod_setor"="Entorno02_Cod_setor"))

dados_shp <- list.files("Inputs/Censo_Shapefiles/",pattern = "SEE250GC_SIR.shp",full.names = T) %>%
  map_df(st_read) %>%
  left_join(dados %>% mutate(Cod_setor = as.character(Cod_setor)),by=c("CD_GEOCODI"="Cod_setor"))

dados_shp %>%
  filter(CD_GEOCODM == "3550308") %>%
  mutate(var = Domicilio01_V012/Domicilio01_V002) %>%
  ggplot() +
  geom_sf(aes(fill=var),color=NA) +
  theme_void()

#### GEOREDUS ####

basico <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Basico",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  select(Cod_UF,
         Nome_da_UF,
         Cod_municipio,
         Nome_do_municipio,
         Cod_distrito,
         Nome_do_distrito,
         Cod_distrito,
         Nome_do_distrito,
         Cod_bairro,
         Nome_do_bairro,
         Cod_setor,
         Situacao_setor,
         V003,
         V005,
         V009)
colnames(basico) <- c("Cod_UF",
                      "Nome_da_UF",
                      "Cod_municipio",
                      "Nome_do_municipio",
                      "Cod_distrito",
                      "Nome_do_distrito",
                      "Cod_bairro",
                      "Nome_do_bairro",
                      "Cod_setor",
                      "Situacao_setor",
                      "dom_mor_mor_tot_6",
                      "dom_ren_mor_tot_1",
                      "dom_ren_mor_tot_2") 

# Domicilio01
domicilio01 <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Domicilio01",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(dom_bas_dom_tot_1 = V001,
         dom_bas_dom_tot_2 = V002,
         dom_mor_dom_tot_2 = V005,
         dom_mor_dom_tot_3 = V003 + V004,
         dom_mor_dom_tot_4 = V006 + V007,
         dom_mor_dom_tot_5 = V008,
         dom_mor_dom_tot_6 = V055 + V056 + V057 + V058 + V059,
         ser_agu_dom_tot_1 = V002 - V012,
         ser_ene_dom_tot_1 = V002 - V044,
         ser_esg_dom_tot_1 = V002 - V017,
         ser_lix_dom_tot_1 = V002 - V035) %>%
  select(Cod_setor,
         dom_bas_dom_tot_1,
         dom_bas_dom_tot_2,
         dom_mor_dom_tot_2,
         dom_mor_dom_tot_3,
         dom_mor_dom_tot_4,
         dom_mor_dom_tot_5,
         dom_mor_dom_tot_6,
         ser_agu_dom_tot_1,
         ser_ene_dom_tot_1,
         ser_esg_dom_tot_1,
         ser_lix_dom_tot_1,
         V002) %>%
  mutate_at(c("dom_mor_dom_tot_2",
              "dom_mor_dom_tot_3",
              "dom_mor_dom_tot_4",
              "dom_mor_dom_tot_5",
              "dom_mor_dom_tot_6",
              "ser_agu_dom_tot_1",
              "ser_ene_dom_tot_1",
              "ser_esg_dom_tot_1",
              "ser_lix_dom_tot_1"),funs(pct = ./dom_bas_dom_tot_2))

# Domicilio02
domicilio02 <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Domicilio02",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(dom_bas_mor_tot_2 = V001,
         dom_bas_mor_tot_3 = V002,
         dom_mor_mor_sex_1 = V096,
         dom_mor_mor_tot_2 = V005,
         dom_mor_mor_tot_3 = V003 + V004,
         dom_mor_mor_tot_4 = V006 + V007,
         dom_mor_mor_tot_5 = V008,
         ser_agu_mor_sex_1 = V090 - V100,
         ser_agu_mor_tot_1 = V002 - V012,
         ser_ene_mor_sex_1 = V090 - V127,
         ser_ene_mor_tot_1 = V002 - V039,
         ser_esg_mor_sex_1 = V090 - V105,
         ser_esg_mor_tot_1 = V002 - V017,
         ser_lix_mor_sex_1 = V090 - V118,
         ser_lix_mor_tot_1 = V002 - V030) %>%
  select(Cod_setor,
         dom_bas_mor_tot_2,
         dom_bas_mor_tot_3,
         dom_mor_mor_sex_1,
         dom_mor_mor_tot_2,
         dom_mor_mor_tot_3,
         dom_mor_mor_tot_4,
         dom_mor_mor_tot_5,
         ser_agu_mor_sex_1,
         ser_agu_mor_tot_1,
         ser_ene_mor_sex_1,
         ser_ene_mor_tot_1,
         ser_esg_mor_sex_1,
         ser_esg_mor_tot_1,
         ser_lix_mor_sex_1,
         ser_lix_mor_tot_1,
         V090,V002) %>%
  mutate_at(c("dom_mor_mor_tot_2",
              "dom_mor_mor_tot_3",
              "dom_mor_mor_tot_4",
              "dom_mor_mor_tot_5",
              "ser_agu_mor_tot_1",
              "ser_ene_mor_tot_1",
              "ser_esg_mor_tot_1",
              "ser_lix_mor_tot_1"),funs(pct = ./V002)) %>%
  mutate_at(c("dom_mor_mor_sex_1",
              "ser_agu_mor_sex_1",
              "ser_ene_mor_sex_1",
              "ser_esg_mor_sex_1",
              "ser_lix_mor_sex_1"),funs(pct = ./V090)) %>%
  select(-c(V090,V002))

# DomicilioRenda
domiciliorenda <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "DomicilioRenda",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(dom_bas_dom_tot_3 = V001,
         dom_ren_dom_tot_1 = V005 + V006 + V007 + V014) %>%
  select(Cod_setor,
         dom_bas_dom_tot_3,
         dom_ren_dom_tot_1,
         V001) %>%
  left_join(domicilio01 %>% select(Cod_setor,V002),by="Cod_setor") %>%
  mutate_at(c("dom_bas_dom_tot_3","dom_ren_dom_tot_1"),funs(pct = ./(V001 + V002))) %>%
  select(-c(V001,V002))

domicilio01 <- domicilio01 %>%
  select(-V002)

# Entorno01
entorno01 <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Entorno01",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(ent_arb_dom_tot_1 = V045 + V047 + V049,
         ent_bue_dom_tot_1 = V033 + V035 + V037,
         ent_cal_dom_tot_1 = V021 + V023 + V025,
         ent_cal_dom_tot_2 = V050 + V052 + V054,
         ent_ide_dom_tot_1 = V003 + V005 + V007,
         ent_ilu_dom_tot_1 = V009 + V011 + V013,
         ent_lix_dom_tot_1 = V056 + V058 + V060,
         ent_mei_dom_tot_1 = V027 + V029 + V031,
         ent_pav_dom_tot_1 = V015 + V017 + V019,
         ent_ram_dom_tot_1 = V039 + V041 + V043) %>%
  select(Cod_setor,
         ent_arb_dom_tot_1,
         ent_bue_dom_tot_1,
         ent_cal_dom_tot_1,
         ent_cal_dom_tot_2,
         ent_ide_dom_tot_1,
         ent_ilu_dom_tot_1,
         ent_lix_dom_tot_1,
         ent_mei_dom_tot_1,
         ent_pav_dom_tot_1,
         ent_ram_dom_tot_1,
         V001) %>%
  mutate_at(c("ent_arb_dom_tot_1",
              "ent_bue_dom_tot_1",
              "ent_cal_dom_tot_1",
              "ent_cal_dom_tot_2",
              "ent_ide_dom_tot_1",
              "ent_ilu_dom_tot_1",
              "ent_lix_dom_tot_1",
              "ent_mei_dom_tot_1",
              "ent_pav_dom_tot_1",
              "ent_ram_dom_tot_1"),funs(pct = ./V001)) 

# Entorno02
entorno02 <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Entorno02",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(dom_mor_dom_tot_1 = V204 + V205 + V206 + V208,
         ent_arb_dom_ren_1 = V347 + V349 + V357,
         ent_arb_dom_sex_1 = V413,
         ent_bue_dom_ren_1 = V323 + V325 + V333,
         ent_bue_dom_sex_1 = V405,
         ent_cal_dom_ren_1 = V299 + V301 + V309,
         ent_cal_dom_sex_1 = V397,
         ent_esg_dom_ren_1 = V358 + V360 + V368,
         ent_esg_dom_sex_1 = V416,
         ent_ide_dom_ren_1 = V263 + V265 + V273,
         ent_ide_dom_sex_1 = V385,
         ent_ilu_dom_ren_1 = V275 + V277 + V285,
         ent_ilu_dom_sex_1 = V389,
         ent_lix_dom_ren_1 = V370 + V372 + V380,
         ent_lix_dom_sex_1 = V420,
         ent_mei_dom_ren_1 = V311 + V313 + V321,
         ent_mei_dom_sex_1 = V401,
         ent_pav_dom_ren_1 = V287 + V289 + V297,
         ent_pav_dom_sex_1 = V393,
         ent_ram_dom_ren_1 = V335 + V337 + V345,
         ent_ram_dom_sex_1 = V409) %>%
  mutate(dom_mor_dom_tot_1_pct = dom_mor_dom_tot_1,
         ent_arb_dom_ren_1_pct = ent_arb_dom_ren_1/(V346 + V348 + V356 + V347 + V349 + V357),
         ent_arb_dom_sex_1_pct = ent_arb_dom_sex_1/(V412 + V413),
         ent_bue_dom_ren_1_pct = ent_bue_dom_ren_1/(V322 + V324 + V332 + V323 + V325 + V333),
         ent_bue_dom_sex_1_pct = ent_bue_dom_sex_1/(V404 + V405),
         ent_cal_dom_ren_1_pct = ent_cal_dom_ren_1/(V298 + V300 + V308 + V299 + V301 + V309),
         ent_cal_dom_sex_1_pct = ent_cal_dom_sex_1/(V396 + V397),
         ent_esg_dom_ren_1_pct = ent_esg_dom_ren_1/(V359 + V361 + V369 + V358 + V360 + V368),
         ent_esg_dom_sex_1_pct = ent_esg_dom_sex_1/(V416 + V417),
         ent_ide_dom_ren_1_pct = ent_ide_dom_ren_1/(V262 + V264 + V272 + V263 + V265 + V273),
         ent_ide_dom_sex_1_pct = ent_ide_dom_sex_1/(V384 + V385),
         ent_ilu_dom_ren_1_pct = ent_ilu_dom_ren_1/(V274 + V276 + V284 + V275 + V277 + V285),
         ent_ilu_dom_sex_1_pct = ent_ilu_dom_sex_1/(V388 + V389),
         ent_lix_dom_ren_1_pct = ent_lix_dom_ren_1/(V371 + V373 + V381 + V370 + V372 + V380),
         ent_lix_dom_sex_1_pct = ent_lix_dom_sex_1/(V420 + V421),
         ent_mei_dom_ren_1_pct = ent_mei_dom_ren_1/(V310 + V312 + V320 + V311 + V313 + V321),
         ent_mei_dom_sex_1_pct = ent_mei_dom_sex_1/(V400 + V401),
         ent_pav_dom_ren_1_pct = ent_pav_dom_ren_1/(V286 + V288 + V296 + V287 + V289 + V297),
         ent_pav_dom_sex_1_pct = ent_pav_dom_sex_1/(V392 + V393),
         ent_ram_dom_ren_1_pct = ent_ram_dom_ren_1/(V334 + V336 + V344 + V335 + V337 + V345),
         ent_ram_dom_sex_1_pct = ent_ram_dom_sex_1/(V408 + V409)) %>%
  select(Cod_setor,
         dom_mor_dom_tot_1,
         ent_arb_dom_ren_1,
         ent_arb_dom_sex_1,
         ent_bue_dom_ren_1,
         ent_bue_dom_sex_1,
         ent_cal_dom_ren_1,
         ent_cal_dom_sex_1,
         ent_esg_dom_ren_1,
         ent_esg_dom_sex_1,
         ent_ide_dom_ren_1,
         ent_ide_dom_sex_1,
         ent_ilu_dom_ren_1,
         ent_ilu_dom_sex_1,
         ent_lix_dom_ren_1,
         ent_lix_dom_sex_1,
         ent_mei_dom_ren_1,
         ent_mei_dom_sex_1,
         ent_pav_dom_ren_1,
         ent_pav_dom_sex_1,
         ent_ram_dom_ren_1,
         ent_ram_dom_sex_1,
         dom_mor_dom_tot_1_pct,
         ent_arb_dom_ren_1_pct,
         ent_arb_dom_sex_1_pct,
         ent_bue_dom_ren_1_pct,
         ent_bue_dom_sex_1_pct,
         ent_cal_dom_ren_1_pct,
         ent_cal_dom_sex_1_pct,
         ent_esg_dom_ren_1_pct,
         ent_esg_dom_sex_1_pct,
         ent_ide_dom_ren_1_pct,
         ent_ide_dom_sex_1_pct,
         ent_ilu_dom_ren_1_pct,
         ent_ilu_dom_sex_1_pct,
         ent_lix_dom_ren_1_pct,
         ent_lix_dom_sex_1_pct,
         ent_mei_dom_ren_1_pct,
         ent_mei_dom_sex_1_pct,
         ent_pav_dom_ren_1_pct,
         ent_pav_dom_sex_1_pct,
         ent_ram_dom_ren_1_pct,
         ent_ram_dom_sex_1_pct) %>%
  left_join(entorno01 %>% select(Cod_setor,V001),by="Cod_setor") %>%
  mutate(dom_mor_dom_tot_1_pct = dom_mor_dom_tot_1/V001) %>%
  mutate_all(~(p = replace(., is.nan(.), 0))) %>%
  select(-V001)

entorno01 <- entorno01 %>%
  select(-c(V001))

# Entorno03
entorno03 <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Entorno03",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(ent_arb_mor_tot_1 = V466 + V468 + V470,
         ent_bue_mor_tot_1 = V454 + V456 + V458,
         ent_cal_mor_tot_1 = V442 + V444 + V446,
         ent_esg_mor_tot_1 = V471 + V473 + V475,
         ent_ide_mor_tot_1 = V424 + V426 + V428,
         ent_ilu_mor_tot_1 = V430 + V432 + V434,
         ent_lix_mor_tot_1 = V477 + V479 + V481,
         ent_mei_mor_tot_1 = V448 + V450 + V452,
         ent_pav_mor_tot_1 = V436 + V438 + V440,
         ent_ram_mor_tot_1 = V460 + V462 + V464) %>%
  select(Cod_setor,
         ent_arb_mor_tot_1,
         ent_bue_mor_tot_1,
         ent_cal_mor_tot_1,
         ent_esg_mor_tot_1,
         ent_ide_mor_tot_1,
         ent_ilu_mor_tot_1,
         ent_lix_mor_tot_1,
         ent_mei_mor_tot_1,
         ent_pav_mor_tot_1,
         ent_ram_mor_tot_1,
         V422) %>%
  mutate_at(c("ent_arb_mor_tot_1",
              "ent_bue_mor_tot_1",
              "ent_cal_mor_tot_1",
              "ent_esg_mor_tot_1",
              "ent_ide_mor_tot_1",
              "ent_ilu_mor_tot_1",
              "ent_lix_mor_tot_1",
              "ent_mei_mor_tot_1",
              "ent_pav_mor_tot_1",
              "ent_ram_mor_tot_1"),funs(pct = ./V422)) %>%
  mutate_all(~(p = replace(., is.nan(.), 0))) 

# Entorno04
entorno04 <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Entorno04",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(dom_mor_mor_tot_1 = V625 + V626 + V627 + V628,
         ent_arb_mor_ren_1 = V768 + V770 + V778,
         ent_arb_mor_sex_1 = V834,
         ent_bue_mor_ren_1 = V744 + V746 + V754,
         ent_bue_mor_sex_1 = V826,
         ent_cal_mor_ren_1 = V720 + V722 + V729,
         ent_cal_mor_sex_1 = V818,
         ent_esg_mor_ren_1 = V779 + V781 + V789,
         ent_esg_mor_sex_1 = V837,
         ent_ide_mor_ren_1 = V684 + V686 + V694,
         ent_ide_mor_sex_1 = V806,
         ent_ilu_mor_ren_1 = V696 + V698 + V706,
         ent_ilu_mor_sex_1 = V810,
         ent_lix_mor_ren_1 = V791 + V793 + V801,
         ent_lix_mor_sex_1 = V841,
         ent_mei_mor_cor_1 = V822,
         ent_mei_mor_sex_1 = V732 + V734 + V742,
         ent_pav_mor_ren_1 = V708 + V710 + V718,
         ent_pav_mor_sex_1 = V814,
         ent_ram_mor_ren_1 = V756 + V758 + V766,
         ent_ram_mor_sex_1 = V830) %>%
  mutate(dom_mor_mor_tot_1_pct = dom_mor_mor_tot_1,
         ent_arb_mor_ren_1_pct = ent_arb_mor_ren_1/(V767 + V769 + V777 + V768 + V770 + V778),
         ent_arb_mor_sex_1_pct = ent_arb_mor_sex_1/(V833 + V834),
         ent_bue_mor_ren_1_pct = ent_bue_mor_ren_1/(V743 + V745 + V753 + V744 + V746 + V754),
         ent_bue_mor_sex_1_pct = ent_bue_mor_sex_1/(V825 + V826),
         ent_cal_mor_ren_1_pct = ent_cal_mor_ren_1/(V719 + V721 + V728 + V720 + V722 + V729),
         ent_cal_mor_sex_1_pct = ent_cal_mor_sex_1/(V817 + V818),
         ent_esg_mor_ren_1_pct = ent_esg_mor_ren_1/(V780 + V782 + V790 + V779 + V781 + V789),
         ent_esg_mor_sex_1_pct = ent_esg_mor_sex_1/(V837 + V838),
         ent_ide_mor_ren_1_pct = ent_ide_mor_ren_1/(V683 + V685 + V693 + V684 + V686 + V694),
         ent_ide_mor_sex_1_pct = ent_ide_mor_sex_1/(V805 + V806),
         ent_ilu_mor_ren_1_pct = ent_ilu_mor_ren_1/(V695 + V697 + V705 + V696 + V698 + V706),
         ent_ilu_mor_sex_1_pct = ent_ilu_mor_sex_1/(V809 + V810),
         ent_lix_mor_ren_1_pct = ent_lix_mor_ren_1/(V792 + V794 + V802 + V791 + V793 + V801),
         ent_lix_mor_sex_1_pct = ent_lix_mor_sex_1/(V841 + V842),
         ent_mei_mor_cor_1_pct = ent_mei_mor_cor_1/(V821 + V822),
         ent_mei_mor_sex_1_pct = ent_mei_mor_sex_1/(V731 + V733 + V741 + V732 + V734 + V742),
         ent_pav_mor_ren_1_pct = ent_pav_mor_ren_1/(V707 + V709 + V717 + V708 + V710 + V718),
         ent_pav_mor_sex_1_pct = ent_pav_mor_sex_1/(V813 + V814),
         ent_ram_mor_ren_1_pct = ent_ram_mor_ren_1/(V755 + V757 + V765 + V756 + V758 + V766),
         ent_ram_mor_sex_1_pct = ent_ram_mor_sex_1/(V829 + V830)) %>%
  select(Cod_setor,
         dom_mor_mor_tot_1,
         ent_arb_mor_ren_1,
         ent_arb_mor_sex_1,
         ent_bue_mor_ren_1,
         ent_bue_mor_sex_1,
         ent_cal_mor_ren_1,
         ent_cal_mor_sex_1,
         ent_esg_mor_ren_1,
         ent_esg_mor_sex_1,
         ent_ide_mor_ren_1,
         ent_ide_mor_sex_1,
         ent_ilu_mor_ren_1,
         ent_ilu_mor_sex_1,
         ent_lix_mor_ren_1,
         ent_lix_mor_sex_1,
         ent_mei_mor_cor_1,
         ent_mei_mor_sex_1,
         ent_pav_mor_ren_1,
         ent_pav_mor_sex_1,
         ent_ram_mor_ren_1,
         ent_ram_mor_sex_1,
         dom_mor_mor_tot_1_pct,
         ent_arb_mor_ren_1_pct,
         ent_arb_mor_sex_1_pct,
         ent_bue_mor_ren_1_pct,
         ent_bue_mor_sex_1_pct,
         ent_cal_mor_ren_1_pct,
         ent_cal_mor_sex_1_pct,
         ent_esg_mor_ren_1_pct,
         ent_esg_mor_sex_1_pct,
         ent_ide_mor_ren_1_pct,
         ent_ide_mor_sex_1_pct,
         ent_ilu_mor_ren_1_pct,
         ent_ilu_mor_sex_1_pct,
         ent_lix_mor_ren_1_pct,
         ent_lix_mor_sex_1_pct,
         ent_mei_mor_cor_1_pct,
         ent_mei_mor_sex_1_pct,
         ent_pav_mor_ren_1_pct,
         ent_pav_mor_sex_1_pct,
         ent_ram_mor_ren_1_pct,
         ent_ram_mor_sex_1_pct) %>%
  mutate_all(~(p = replace(., is.nan(.), 0))) %>%
  left_join(entorno03 %>% select(Cod_setor,V422),by="Cod_setor") %>%
  mutate(dom_mor_mor_tot_1_pct = dom_mor_mor_tot_1/V422) %>%
  select(-V422)

entorno03 <- entorno03 %>% select(-V422)

# Entorno05
entorno05 <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Entorno05",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(Cod_setor = as.character(Cod_setor)) %>%
  mutate(ent_arb_mor_cor_1 = V1036 + V1040,
         ent_arb_mor_cor_2 = V1042,
         ent_bue_mor_cor_1 = V1016 + V1020,
         ent_bue_mor_cor_2 = V1022,
         ent_cal_mor_cor_1 = V996 + V1000,
         ent_cal_mor_cor_2 = V1002,
         ent_esg_mor_cor_1 = V1045 + V1049,
         ent_esg_mor_cor_2 = V1051,
         ent_ide_mor_cor_1 = V966 + V970,
         ent_ide_mor_cor_2 = V972,
         ent_ilu_mor_cor_1 = V976 + V980,
         ent_ilu_mor_cor_2 = V982,
         ent_lix_mor_cor_1 = V1055 + V1059,
         ent_lix_mor_cor_2 = V1061,
         ent_mei_mor_cor_2 = V1012,
         ent_mei_mor_ren_1 = V1006 + V1010,
         ent_pav_mor_cor_1 = V986 + V990,
         ent_pav_mor_cor_2 = V992,
         ent_ram_mor_cor_1 = V1022 + V1030,
         ent_ram_mor_cor_2 = V1032) %>%
  mutate(ent_arb_mor_cor_1_pct = ent_arb_mor_cor_1/(V1035 + V1036 + V1039 + V1040),
         ent_arb_mor_cor_2_pct = ent_arb_mor_cor_2/(V1041 + V1042),
         ent_bue_mor_cor_1_pct = ent_bue_mor_cor_1/(V1015 + V1016 + V1019 + V1020),
         ent_bue_mor_cor_2_pct = ent_bue_mor_cor_2/(V1021 + V1022),
         ent_cal_mor_cor_1_pct = ent_cal_mor_cor_1/(V995 + V996 + V999 + V1000),
         ent_cal_mor_cor_2_pct = ent_cal_mor_cor_2/(V1001 + V1002),
         ent_esg_mor_cor_1_pct = ent_esg_mor_cor_1/(V1045 + V1046 + V1049 + V1050),
         ent_esg_mor_cor_2_pct = ent_esg_mor_cor_2/(V1051 + V1052),
         ent_ide_mor_cor_1_pct = ent_ide_mor_cor_1/(V965 + V966 + V969 + V970),
         ent_ide_mor_cor_2_pct = ent_ide_mor_cor_2/(V971 + V972),
         ent_ilu_mor_cor_1_pct = ent_ilu_mor_cor_1/(V975 + V976 + V979 + V980),
         ent_ilu_mor_cor_2_pct = ent_ilu_mor_cor_2/(V981 + V982),
         ent_lix_mor_cor_1_pct = ent_lix_mor_cor_1/(V1055 + V1056 + V1059 + V1060),
         ent_lix_mor_cor_2_pct = ent_lix_mor_cor_2/(V1055 + V1056 + V1059 + V1060),
         ent_mei_mor_cor_2_pct = ent_mei_mor_cor_2/(V1011 + V1012),
         ent_mei_mor_ren_1_pct = ent_mei_mor_ren_1/(V1005 + V1006 + V1009 + V1010),
         ent_pav_mor_cor_1_pct = ent_pav_mor_cor_1/(V985 + V986 + V989 + V990),
         ent_pav_mor_cor_2_pct = ent_pav_mor_cor_2/(V991 + V992),
         ent_ram_mor_cor_1_pct = ent_ram_mor_cor_1/(V1021 + V1022 + V1029 + V1030),
         ent_ram_mor_cor_2_pct = ent_ram_mor_cor_2/(V1031 + V1032)) %>%
  select(Cod_setor,
         ent_arb_mor_cor_1,
         ent_arb_mor_cor_2,
         ent_bue_mor_cor_1,
         ent_bue_mor_cor_2,
         ent_cal_mor_cor_1,
         ent_cal_mor_cor_2,
         ent_esg_mor_cor_1,
         ent_esg_mor_cor_2,
         ent_ide_mor_cor_1,
         ent_ide_mor_cor_2,
         ent_ilu_mor_cor_1,
         ent_ilu_mor_cor_2,
         ent_lix_mor_cor_1,
         ent_lix_mor_cor_2,
         ent_mei_mor_cor_2,
         ent_mei_mor_ren_1,
         ent_pav_mor_cor_1,
         ent_pav_mor_cor_2,
         ent_ram_mor_cor_1,
         ent_ram_mor_cor_2,
         ent_arb_mor_cor_1_pct,
         ent_arb_mor_cor_2_pct,
         ent_bue_mor_cor_1_pct,
         ent_bue_mor_cor_2_pct,
         ent_cal_mor_cor_1_pct,
         ent_cal_mor_cor_2_pct,
         ent_esg_mor_cor_1_pct,
         ent_esg_mor_cor_2_pct,
         ent_ide_mor_cor_1_pct,
         ent_ide_mor_cor_2_pct,
         ent_ilu_mor_cor_1_pct,
         ent_ilu_mor_cor_2_pct,
         ent_lix_mor_cor_1_pct,
         ent_lix_mor_cor_2_pct,
         ent_mei_mor_cor_2_pct,
         ent_mei_mor_ren_1_pct,
         ent_pav_mor_cor_1_pct,
         ent_pav_mor_cor_2_pct,
         ent_ram_mor_cor_1_pct,
         ent_ram_mor_cor_2_pct) %>%
  mutate_all(~(p = replace(., is.nan(.), 0)))

# Pessoa
pessoa <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Pessoa01",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(pop_alf_mor_tot_1 = V007 + V008 + V009 + V010 + V011,
         aux2 = V007 + V008 + V009 + V010 + V011) %>%
  mutate(pop_alf_mor_tot_1_pct = pop_alf_mor_tot_1) %>%
  select(Cod_setor,
         pop_alf_mor_tot_1,
         pop_alf_mor_tot_1_pct,
         aux2) %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Pessoa02",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(pop_alf_mor_sex_1 = V092 + V093 + V094 + V095 + V096) %>%
              mutate(pop_alf_mor_sex_1_pct = pop_alf_mor_sex_1) %>%
              select(Cod_setor,
                     pop_alf_mor_sex_1,
                     pop_alf_mor_sex_1_pct),by="Cod_setor") %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Pessoa03",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(pop_bas_mor_cor_1 = V002,
                     pop_bas_mor_cor_2 = V003,
                     pop_bas_mor_cor_3 = V005,
                     pop_bas_mor_cor_4 = V003 + V005,
                     pop_bas_mor_cor_5 = V004,
                     pop_bas_mor_cor_6 = V006,
                     pop_bas_mor_cor_9 = V078 + V083 + V080 + V085,
                     pop_bas_mor_cor_10 = V081 + V086,
                     pop_bas_mor_cor_sex_1 = V238 + V243 + V240 + V245,
                     pop_bas_mor_cor_sex_2 = V241 + V246,
                     pop_bas_mor_tot_1 = V001,
                     aux3 = V178 + V180) %>%
              select(Cod_setor,
                     pop_bas_mor_cor_1,
                     pop_bas_mor_cor_2,
                     pop_bas_mor_cor_3,
                     pop_bas_mor_cor_4,
                     pop_bas_mor_cor_5,
                     pop_bas_mor_cor_6,
                     pop_bas_mor_cor_9,
                     pop_bas_mor_cor_10,
                     pop_bas_mor_cor_sex_1,
                     pop_bas_mor_cor_sex_2,
                     pop_bas_mor_tot_1,
                     aux3,V181) %>%
              mutate_at(c("pop_bas_mor_cor_1",
                        "pop_bas_mor_cor_2",
                        "pop_bas_mor_cor_3",
                        "pop_bas_mor_cor_4",
                        "pop_bas_mor_cor_5",
                        "pop_bas_mor_cor_6",
                        "pop_bas_mor_cor_9",
                        "pop_bas_mor_cor_10",
                        "pop_bas_mor_cor_sex_1",
                        "pop_bas_mor_cor_sex_2"),funs(pct = ./pop_bas_mor_tot_1)),by="Cod_setor") %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Pessoa04",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(pop_alf_mor_cor_sex_1 = V087 + V089,
                     pop_alf_mor_cor_sex_2 = V090) %>%
              mutate(pop_alf_mor_cor_sex_1_pct = pop_alf_mor_cor_sex_1,
                     pop_alf_mor_cor_sex_2_pct = pop_alf_mor_cor_sex_2) %>%
              select(Cod_setor,
                     pop_alf_mor_cor_sex_1,
                     pop_alf_mor_cor_sex_2,
                     pop_alf_mor_cor_sex_1_pct,
                     pop_alf_mor_cor_sex_2_pct),by="Cod_setor") %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Pessoa12",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(pop_bas_mor_sex_1 = V099 + V100 + V101 + V102 + V103 + V104 + V105 + V106 + V107 + V108 + V109 + V110 + V111 + V112 + V113 + V114 + V115 + V116 + V117 + V118 + V119 + V120 + V121 + V122 + V123 + V124 + V125 + V126 + V127 + V128 + V129 + V130 + V131 + V132 + V133 + V134) %>%
              mutate(pop_bas_mor_sex_1_pct = pop_bas_mor_sex_1) %>%
              select(Cod_setor,
                     pop_bas_mor_sex_1,
                     pop_bas_mor_sex_1_pct),by="Cod_setor") %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Pessoa13",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(pop_bas_mor_cor_7 = V022 + V035 + V036 + V037 + V038 + V039 + V040 + V041 + V042 + V043 + V044 + V045 + V046 + V047 + V048,
                     pop_bas_mor_cor_8 = V049 + V050 + V051 + V052 + V053 + V054 + V055 + V056 + V057 + V058 + V059 + V060 + V061 + V062 + V063 + V064 + V065 + V066 + V067 + V068 + V069 + V070 + V071 + V072 + V073 + V074 + V075 + V076 + V077 + V078 + V079 + V080 + V081 + V082 + V083 + V084 + V085 + V086 + V087 + V088 + V089 + V090 + V091 + V092 + V093 + V094 + V095 + V096 +  V097 + V098,
                     pop_bas_mor_tot_2 = V099 + V100 + V101 + V102 + V103 + V104 + V105 + V106 + V107 + V108 + V109 + V110 + V111 + V112 + V113 + V114 + V115 + V116 + V117 + V118 + V119 + V120 + V121 + V122 + V123 + V124 + V125 + V126 + V127 + V128 + V129 + V130 + V131 + V132 + V133 + V134,
                     aux1 = V044 + V045 + V046 + V047 + V048) %>%
              select(Cod_setor,
                     pop_bas_mor_cor_7,
                     pop_bas_mor_cor_8,
                     pop_bas_mor_tot_2,
                     V001,aux1) %>%
              mutate_at(c("pop_bas_mor_cor_7",
                        "pop_bas_mor_cor_8",
                        "pop_bas_mor_tot_2"),funs(pct = ./V001)) %>%
              select(-V001),by="Cod_setor") %>%
  mutate(pop_alf_mor_tot_1_pct = pop_alf_mor_tot_1/aux1,
         pop_alf_mor_sex_1_pct = pop_alf_mor_sex_1/aux2,
         pop_alf_mor_cor_sex_1_pct = pop_alf_mor_cor_sex_1/aux3,
         pop_alf_mor_cor_sex_2_pct = pop_alf_mor_cor_sex_2/V181) %>%
  select(-c(aux1,aux2,aux3,V181)) %>%
  mutate(Cod_setor = as.character(Cod_setor))

# Renda
renda <- list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "PessoaRenda",full.names = T) %>%
  map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.numeric) %>%
  mutate(dom_ren_mor_sex_1 = V045 + V046 + V054,
         dom_ren_mor_tot_3 = V001 + V002 + V010) %>%
  mutate(dom_ren_mor_sex_1_pct = dom_ren_mor_sex_1/V064,
         dom_ren_mor_tot_3_pct = dom_ren_mor_tot_3/V020) %>%
  select(Cod_setor,
         dom_ren_mor_sex_1,
         dom_ren_mor_tot_3,
         dom_ren_mor_sex_1_pct,
         dom_ren_mor_tot_3_pct) %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Responsavel01",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(dom_bas_mor_sex_1 = V001) %>%
              mutate(dom_bas_mor_sex_1_pct = dom_bas_mor_sex_1) %>%
              select(Cod_setor,
                     dom_bas_mor_sex_1,
                     dom_bas_mor_sex_1_pct,
                     V001),by="Cod_setor")  %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "Responsavel02",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(dom_bas_mor_tot_1 = V001) %>%
              select(Cod_setor,
                     dom_bas_mor_tot_1,
                     V001),by="Cod_setor") %>%
  
  mutate(dom_bas_mor_sex_1_pct = dom_bas_mor_sex_1_pct/V001.y) %>%
  
  full_join(list.files(paste0("Inputs/Censo_Universo_2010/",states3,"/EXCEL/"),pattern = "ResponsavelRenda",full.names = T) %>%
              map_df(~read_excel(.x) %>% mutate_all(as.character)) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.numeric) %>%
              mutate(dom_ren_mor_sex_2 = V045 + V046 + V054,
                     dom_ren_mor_tot_4 = V001 + V002 + V010,
                     dom_ren_mor_tot_5 = V002,
                     dom_ren_mor_tot_6 = V003,
                     dom_ren_mor_tot_7 = V004,
                     dom_ren_mor_tot_8 = V005,
                     dom_ren_mor_tot_9 = V006,
                     dom_ren_mor_tot_10 = V007,
                     dom_ren_mor_tot_11 = V008,
                     dom_ren_mor_tot_12 = V009,
                     dom_ren_mor_tot_13 = V010) %>%
              select(Cod_setor,
                     dom_ren_mor_sex_2,
                     dom_ren_mor_tot_4,
                     dom_ren_mor_tot_5,
                     dom_ren_mor_tot_6,
                     dom_ren_mor_tot_7,
                     dom_ren_mor_tot_8,
                     dom_ren_mor_tot_9,
                     dom_ren_mor_tot_10,
                     dom_ren_mor_tot_11,
                     dom_ren_mor_tot_12,
                     dom_ren_mor_tot_13,
                     V020)  %>%
              mutate(dom_ren_mor_sex_2_pct = dom_ren_mor_sex_2) %>%
              mutate_at(c("dom_ren_mor_tot_4",
                          "dom_ren_mor_tot_5",
                          "dom_ren_mor_tot_6",
                          "dom_ren_mor_tot_7",
                          "dom_ren_mor_tot_8",
                          "dom_ren_mor_tot_9",
                          "dom_ren_mor_tot_10",
                          "dom_ren_mor_tot_11",
                          "dom_ren_mor_tot_12",
                          "dom_ren_mor_tot_13"),funs(pct = ./V020)),by="Cod_setor") %>%
  
  mutate(dom_ren_mor_sex_2_pct = dom_ren_mor_sex_2_pct/V001.x) %>%
  select(-c(V001.x,V001.y)) %>%
  mutate(Cod_setor = as.character(Cod_setor))


base_agregada <- basico %>%
  left_join(domicilio01,by="Cod_setor") %>%
  left_join(domicilio02,by="Cod_setor") %>%
  left_join(domiciliorenda,by="Cod_setor") %>%
  left_join(entorno01,by="Cod_setor") %>%
  left_join(entorno02,by="Cod_setor") %>%
  left_join(entorno03,by="Cod_setor") %>%
  left_join(entorno04,by="Cod_setor") %>%
  left_join(entorno05,by="Cod_setor") %>%
  left_join(pessoa,by="Cod_setor") %>%
  left_join(renda,by="Cod_setor")


caracteristicas_populacao <- base_agregada %>%
  select(Cod_UF,
         Nome_da_UF,
         Cod_municipio,
         Nome_do_municipio,
         Cod_distrito,
         Nome_do_distrito,
         Cod_distrito,
         Nome_do_distrito,
         Cod_bairro,
         Nome_do_bairro,
         Cod_setor,
         Situacao_setor,
         pop_alf_mor_tot_1	,	pop_alf_mor_tot_1_pct	,
         pop_alf_mor_sex_1	,	pop_alf_mor_sex_1_pct	,
         pop_bas_mor_cor_1	,	pop_bas_mor_cor_1_pct	,
         pop_bas_mor_cor_2	,	pop_bas_mor_cor_2_pct	,
         pop_bas_mor_cor_3	,	pop_bas_mor_cor_3_pct	,
         pop_bas_mor_cor_4	,	pop_bas_mor_cor_4_pct	,
         pop_bas_mor_cor_5	,	pop_bas_mor_cor_5_pct	,
         pop_bas_mor_cor_6	,	pop_bas_mor_cor_6_pct	,
         pop_bas_mor_cor_9	,	pop_bas_mor_cor_9_pct	,
         pop_bas_mor_cor_10	,	pop_bas_mor_cor_10_pct	,
         pop_bas_mor_cor_sex_1	,	pop_bas_mor_cor_sex_1_pct	,
         pop_bas_mor_cor_sex_2	,	pop_bas_mor_cor_sex_2_pct	,
         pop_bas_mor_tot_1	,	 	,
         pop_alf_mor_cor_sex_1	,	pop_alf_mor_cor_sex_1_pct	,
         pop_alf_mor_cor_sex_2	,	pop_alf_mor_cor_sex_2_pct	,
         pop_bas_mor_sex_1	,	pop_bas_mor_sex_1_pct	,
         pop_bas_mor_cor_7	,	pop_bas_mor_cor_7_pct	,
         pop_bas_mor_cor_8	,	pop_bas_mor_cor_8_pct	,
         pop_bas_mor_tot_2	,	pop_bas_mor_tot_2_pct)

caracteristicas_populacao %>% write_csv("Outputs/caracteristicas_populacao.csv")

caracteristicas_domicilios <- base_agregada %>%
  select(Cod_UF,
         Nome_da_UF,
         Cod_municipio,
         Nome_do_municipio,
         Cod_distrito,
         Nome_do_distrito,
         Cod_bairro,
         Nome_do_bairro,
         Cod_setor,
         Situacao_setor,
         dom_mor_mor_tot_6	,	 	,
         dom_ren_mor_tot_1	,	 	,
         dom_ren_mor_tot_2	,	 	,
         dom_bas_dom_tot_1	,	 	,
         dom_bas_dom_tot_2	,	 	,
         dom_mor_dom_tot_2	,	dom_mor_dom_tot_2_pct	,
         dom_mor_dom_tot_3	,	dom_mor_dom_tot_3_pct	,
         dom_mor_dom_tot_4	,	dom_mor_dom_tot_4_pct	,
         dom_mor_dom_tot_5	,	dom_mor_dom_tot_5_pct	,
         dom_mor_dom_tot_6	,	dom_mor_dom_tot_6_pct	,
         dom_bas_mor_tot_2	,	 	,
         dom_bas_mor_tot_3	,	 	,
         dom_mor_mor_sex_1	,	dom_mor_mor_sex_1_pct	,
         dom_mor_mor_tot_2	,	dom_mor_mor_tot_2_pct	,
         dom_mor_mor_tot_3	,	dom_mor_mor_tot_3_pct	,
         dom_mor_mor_tot_4	,	dom_mor_mor_tot_4_pct	,
         dom_mor_mor_tot_5	,	dom_mor_mor_tot_5_pct	,
         dom_bas_dom_tot_3	,	dom_bas_dom_tot_3_pct	,
         dom_ren_dom_tot_1	,	dom_ren_dom_tot_1_pct	,
         dom_mor_dom_tot_1	,	dom_mor_dom_tot_1_pct	,
         dom_mor_mor_tot_1	,	dom_mor_mor_tot_1_pct	,
         dom_ren_mor_sex_1	,	dom_ren_mor_sex_1_pct	,
         dom_ren_mor_tot_3	,	dom_ren_mor_tot_3_pct	,
         dom_bas_mor_sex_1	,	dom_bas_mor_sex_1_pct	,
         dom_bas_mor_tot_1	,	 	,
         dom_ren_mor_sex_2	,	dom_ren_mor_sex_2_pct	,
         dom_ren_mor_tot_4	,	dom_ren_mor_tot_4_pct	,
         dom_ren_mor_tot_5	,	dom_ren_mor_tot_5_pct	,
         dom_ren_mor_tot_6	,	dom_ren_mor_tot_6_pct	,
         dom_ren_mor_tot_7	,	dom_ren_mor_tot_7_pct	,
         dom_ren_mor_tot_8	,	dom_ren_mor_tot_8_pct	,
         dom_ren_mor_tot_9	,	dom_ren_mor_tot_9_pct	,
         dom_ren_mor_tot_10	,	dom_ren_mor_tot_10_pct	,
         dom_ren_mor_tot_11	,	dom_ren_mor_tot_11_pct	,
         dom_ren_mor_tot_12	,	dom_ren_mor_tot_12_pct	,
         dom_ren_mor_tot_13	,	dom_ren_mor_tot_13_pct)

caracteristicas_domicilios %>% write_csv("Outputs/caracteristicas_domicilios.csv")

entorno <- base_agregada %>%
  select(Cod_UF,
         Nome_da_UF,
         Cod_municipio,
         Nome_do_municipio,
         Cod_distrito,
         Nome_do_distrito,
         Cod_bairro,
         Nome_do_bairro,
         Cod_setor,
         Situacao_setor,
         ent_arb_dom_tot_1	,	ent_arb_dom_tot_1_pct	,
         ent_bue_dom_tot_1	,	ent_bue_dom_tot_1_pct	,
         ent_cal_dom_tot_1	,	ent_cal_dom_tot_1_pct	,
         ent_cal_dom_tot_2	,	ent_cal_dom_tot_2_pct	,
         ent_ide_dom_tot_1	,	ent_ide_dom_tot_1_pct	,
         ent_ilu_dom_tot_1	,	ent_ilu_dom_tot_1_pct	,
         ent_lix_dom_tot_1	,	ent_lix_dom_tot_1_pct	,
         ent_mei_dom_tot_1	,	ent_mei_dom_tot_1_pct	,
         ent_pav_dom_tot_1	,	ent_pav_dom_tot_1_pct	,
         ent_ram_dom_tot_1	,	ent_ram_dom_tot_1_pct	,
         ent_arb_dom_ren_1	,	ent_arb_dom_ren_1_pct	,
         ent_arb_dom_sex_1	,	ent_arb_dom_sex_1_pct	,
         ent_bue_dom_ren_1	,	ent_bue_dom_ren_1_pct	,
         ent_bue_dom_sex_1	,	ent_bue_dom_sex_1_pct	,
         ent_cal_dom_ren_1	,	ent_cal_dom_ren_1_pct	,
         ent_cal_dom_sex_1	,	ent_cal_dom_sex_1_pct	,
         ent_esg_dom_ren_1	,	ent_esg_dom_ren_1_pct	,
         ent_esg_dom_sex_1	,	ent_esg_dom_sex_1_pct	,
         ent_ide_dom_ren_1	,	ent_ide_dom_ren_1_pct	,
         ent_ide_dom_sex_1	,	ent_ide_dom_sex_1_pct	,
         ent_ilu_dom_ren_1	,	ent_ilu_dom_ren_1_pct	,
         ent_ilu_dom_sex_1	,	ent_ilu_dom_sex_1_pct	,
         ent_lix_dom_ren_1	,	ent_lix_dom_ren_1_pct	,
         ent_lix_dom_sex_1	,	ent_lix_dom_sex_1_pct	,
         ent_mei_dom_ren_1	,	ent_mei_dom_ren_1_pct	,
         ent_mei_dom_sex_1	,	ent_mei_dom_sex_1_pct	,
         ent_pav_dom_ren_1	,	ent_pav_dom_ren_1_pct	,
         ent_pav_dom_sex_1	,	ent_pav_dom_sex_1_pct	,
         ent_ram_dom_ren_1	,	ent_ram_dom_ren_1_pct	,
         ent_ram_dom_sex_1	,	ent_ram_dom_sex_1_pct	,
         ent_arb_mor_tot_1	,	ent_arb_mor_tot_1_pct	,
         ent_bue_mor_tot_1	,	ent_bue_mor_tot_1_pct	,
         ent_cal_mor_tot_1	,	ent_cal_mor_tot_1_pct	,
         ent_esg_mor_tot_1	,	ent_esg_mor_tot_1_pct	,
         ent_ide_mor_tot_1	,	ent_ide_mor_tot_1_pct	,
         ent_ilu_mor_tot_1	,	ent_ilu_mor_tot_1_pct	,
         ent_lix_mor_tot_1	,	ent_lix_mor_tot_1_pct	,
         ent_mei_mor_tot_1	,	ent_mei_mor_tot_1_pct	,
         ent_pav_mor_tot_1	,	ent_pav_mor_tot_1_pct	,
         ent_ram_mor_tot_1	,	ent_ram_mor_tot_1_pct	,
         ent_arb_mor_ren_1	,	ent_arb_mor_ren_1_pct	,
         ent_arb_mor_sex_1	,	ent_arb_mor_sex_1_pct	,
         ent_bue_mor_ren_1	,	ent_bue_mor_ren_1_pct	,
         ent_bue_mor_sex_1	,	ent_bue_mor_sex_1_pct	,
         ent_cal_mor_ren_1	,	ent_cal_mor_ren_1_pct	,
         ent_cal_mor_sex_1	,	ent_cal_mor_sex_1_pct	,
         ent_esg_mor_ren_1	,	ent_esg_mor_ren_1_pct	,
         ent_esg_mor_sex_1	,	ent_esg_mor_sex_1_pct	,
         ent_ide_mor_ren_1	,	ent_ide_mor_ren_1_pct	,
         ent_ide_mor_sex_1	,	ent_ide_mor_sex_1_pct	,
         ent_ilu_mor_ren_1	,	ent_ilu_mor_ren_1_pct	,
         ent_ilu_mor_sex_1	,	ent_ilu_mor_sex_1_pct	,
         ent_lix_mor_ren_1	,	ent_lix_mor_ren_1_pct	,
         ent_lix_mor_sex_1	,	ent_lix_mor_sex_1_pct	,
         ent_mei_mor_cor_1	,	ent_mei_mor_cor_1_pct	,
         ent_mei_mor_sex_1	,	ent_mei_mor_sex_1_pct	,
         ent_pav_mor_ren_1	,	ent_pav_mor_ren_1_pct	,
         ent_pav_mor_sex_1	,	ent_pav_mor_sex_1_pct	,
         ent_ram_mor_ren_1	,	ent_ram_mor_ren_1_pct	,
         ent_ram_mor_sex_1	,	ent_ram_mor_sex_1_pct	,
         ent_arb_mor_cor_1	,	ent_arb_mor_cor_1_pct	,
         ent_arb_mor_cor_2	,	ent_arb_mor_cor_2_pct	,
         ent_bue_mor_cor_1	,	ent_bue_mor_cor_1_pct	,
         ent_bue_mor_cor_2	,	ent_bue_mor_cor_2_pct	,
         ent_cal_mor_cor_1	,	ent_cal_mor_cor_1_pct	,
         ent_cal_mor_cor_2	,	ent_cal_mor_cor_2_pct	,
         ent_esg_mor_cor_1	,	ent_esg_mor_cor_1_pct	,
         ent_esg_mor_cor_2	,	ent_esg_mor_cor_2_pct	,
         ent_ide_mor_cor_1	,	ent_ide_mor_cor_1_pct	,
         ent_ide_mor_cor_2	,	ent_ide_mor_cor_2_pct	,
         ent_ilu_mor_cor_1	,	ent_ilu_mor_cor_1_pct	,
         ent_ilu_mor_cor_2	,	ent_ilu_mor_cor_2_pct	,
         ent_lix_mor_cor_1	,	ent_lix_mor_cor_1_pct	,
         ent_lix_mor_cor_2	,	ent_lix_mor_cor_2_pct	,
         ent_mei_mor_cor_2	,	ent_mei_mor_cor_2_pct	,
         ent_mei_mor_ren_1	,	ent_mei_mor_ren_1_pct	,
         ent_pav_mor_cor_1	,	ent_pav_mor_cor_1_pct	,
         ent_pav_mor_cor_2	,	ent_pav_mor_cor_2_pct	,
         ent_ram_mor_cor_1	,	ent_ram_mor_cor_1_pct	,
         ent_ram_mor_cor_2	,	ent_ram_mor_cor_2_pct)

entorno %>% write_csv("Outputs/entorno.csv")


servicos_urbanos <- base_agregada %>%
  select(Cod_UF,
         Nome_da_UF,
         Cod_municipio,
         Nome_do_municipio,
         Cod_distrito,
         Nome_do_distrito,
         Cod_bairro,
         Nome_do_bairro,
         Cod_setor,
         Situacao_setor,
         ser_agu_dom_tot_1	,	ser_agu_dom_tot_1_pct	,
         ser_ene_dom_tot_1	,	ser_ene_dom_tot_1_pct	,
         ser_esg_dom_tot_1	,	ser_esg_dom_tot_1_pct	,
         ser_lix_dom_tot_1	,	ser_lix_dom_tot_1_pct	,
         ser_agu_mor_sex_1	,	ser_agu_mor_sex_1_pct	,
         ser_agu_mor_tot_1	,	ser_agu_mor_tot_1_pct	,
         ser_ene_mor_sex_1	,	ser_ene_mor_sex_1_pct	,
         ser_ene_mor_tot_1	,	ser_ene_mor_tot_1_pct	,
         ser_esg_mor_sex_1	,	ser_esg_mor_sex_1_pct	,
         ser_esg_mor_tot_1	,	ser_esg_mor_tot_1_pct	,
         ser_lix_mor_sex_1	,	ser_lix_mor_sex_1_pct	,
         ser_lix_mor_tot_1	,	ser_lix_mor_tot_1_pct)


servicos_urbanos %>% write_csv("Outputs/servicos_urbanos.csv")

base_agregada %>% write_csv("Outputs/base_agregada.csv")

rm(basico,domicilio01,domicilio02,domicliorenda,entorno01,entorno02,entorno03,entorno04,entorno05,pessoa,renda)
