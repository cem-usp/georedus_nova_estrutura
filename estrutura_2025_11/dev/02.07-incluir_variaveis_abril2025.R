# Seleciona, calcula e organiza indicadores para a plataforma GeoReDUS

library(tidyverse)
library(arrow)

ano <- '2022'

pasta_base <- "D:/GEOREDUS/temp"
pasta_univ     <- sprintf('%s/resultados_universo/%s', pasta_base, ano)
pasta_uni_arqs <- sprintf('%s/01_ARQS', pasta_univ)

ent_dom <- read_delim(sprintf('%s/Agregados_por_setores_entorno_domicílios_BR.csv', pasta_uni_arqs), 
                    delim = ';')
