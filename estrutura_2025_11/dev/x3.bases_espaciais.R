#### Pacotes ####
library(tidyverse)
library(sf)
library(sp)
library(tidyr)
library(geobr)
#library(rgdal)
#library(rgeos)
library(grid)
library(raster)
library(spdep)
library(expss)
library(ineq)
library(DescTools)
#library(ggsn)
library(splitstackshape)
library(readr)
#library(OasisR)
library(osmdata)
library(osmextract)
library(elevatr)
library(h3jsr)

mutate <- dplyr::mutate
select <- dplyr::select
filter <- dplyr::filter
rename <- dplyr::rename
distinct <- dplyr::distinct
pull <- dplyr::pull
summarize <- dplyr::summarize
nest <- tidyr::nest

setwd("C:/Users/taina.bittencourt.FNP/OneDrive/Documentos/GeoRedus/Analise")

#### Urbanized areas ####

# Manaul download of urbanized areas (2019): https://www.ibge.gov.br/geociencias/cartas-e-mapas/redes-geograficas/15789-areas-urbanizadas.html?=&t=downloads
areas_urbanas <- st_read("Inputs/Urbanizacao/AreasUrbanizadas2019_Brasil/AU_2022_AreasUrbanizadas2019_Brasil.shp") %>%
  st_transform(4326) %>%
  summarize() %>%
  st_make_valid()

# Municipal borders
municipios <- list.files("Inputs/Censo_Shapefiles/",pattern = "MUE250GC_SIR.shp",full.names = T) %>% map_df(st_read) %>%
  st_transform(4326) %>%
  st_make_valid()

areas_urbanas <- st_intersection(municipios,areas_urbanas)
#areas_urbanas %>% st_make_valid() %>% st_write("Processing/_temp/municipios_urbanos.gpkg",delete_layer=T)

#states <- c("AC","AL","AM","AP","BA","CE","DF","ES","GO","MA","MG","MS","MT","PA","PB","PE","PI","PR","RJ","RN","RO","RR","RS","SC","SE","SP","TO")

# Census tracts
setores <- list.files("Inputs/Censo_Shapefiles/",pattern = "SEE250GC_SIR.shp",full.names = T) %>% map_df(st_read) %>%
  st_transform(4326)

#### Hexagonal grid #### 
hex <- 9 (Uber resolution)

for(i in municipios$CD_GEOCODM){
  mun <- municipios %>% filter(CD_GEOCODM == i)
  mun <- polygon_to_cells(mun, res = hex, simple = FALSE)
  mun <- cell_to_polygon(unlist(mun$h3_addresses), simple = FALSE)
  mun <- st_intersection(mun,areas_urbanas %>% filter(CD_GEOCODM == i))
  mun <- mun %>%
    mutate(CD_GEOCODM = i)
  mun %>% st_write(paste0("Outputs/grid",hex,"_",i,".gpkg"),delete_layer = T)
  print(i)
}

#### Spatial distribution (dasymetric mapping) ####
fator <- NULL

for(i in municipios$CD_GEOCODM){
  mun <- st_read(paste0("Outputs/grid",i,".gpkg"))
  set <- setores %>% filter(CD_GEOCODM == i)
  inter <- st_intersection(set,mun) %>%
    mutate(area = as.numeric(st_area(.))) %>%
    st_drop_geometry() %>%
    group_by(CD_GEOCODI) %>%
    mutate(area_setor = sum(area)) %>%
    ungroup() %>%
    mutate(fator = area/area_setor) %>%
    select(CD_GEOCODI,h3_address,fator) %>%
    mutate(CD_GEOCODM = i)
  fator <- bind_rows(fator,inter)
  print(i)
}

fator %>% write_csv("Processing/_temp/fator_setor_hex",hex,".csv")

#### Download OSM e OT #### 
for(i in municipios$CD_GEOCODM){
  
  dir.create(paste0("Processing/",i),showWarnings = F)
  
  mun <- municipios %>% filter(CD_GEOCODM == i)
  box <- mun %>% st_as_sfc()
  oe_get(mun,boundary = box,download_directory = paste0("Processing/",i,"/"))
  list.files(paste0("Processing/",i),pattern = "gpkg",full.names = T) %>%  file.remove()
  writeRaster(get_elev_raster(mun,z=14),paste0("Processing/",i,"/elevation.tiff"))
  
  print(i)
}

#### Travel time matrices ####
dir.create("Processing/Tempos/")
options(java.parameters = "-Xmx20G")
Sys.setenv(JAVA_HOME="C:/Program Files/Java/jdk-11")
mode <- c("WALK")
max_walk_dist <- 100000
max_trip_duration <- 15*60
departure_datetime <- as.POSIXct("19-03-2020 07:00:00",format = "%d-%m-%Y %H:%M:%S")

for(i in municipios$CD_GEOCODM){
  
  r5r_core <- setup_r5(data_path = paste0("Processing/",i),verbose = FALSE)
  
  mun <- st_read(paste0("Outputs/grid",hex,"_",i,".gpkg"))
  
  centroides <- mun %>%
    st_centroid() %>%
    st_coordinates() %>%
    as_tibble() %>%
    cbind(GEO_ID = grid$id) %>%
    select(GEO_ID,X,Y) %>%
    mutate(GEO_ID = as.numeric(GEO_ID)) %>%
    arrange(GEO_ID)
  colnames(centroides) <- c("id","lon","lat")
  
  # calculate a travel time matrix
  ttm <- travel_time_matrix(r5r_core = r5r_core,
                            origins = centroides,
                            destinations = centroides,
                            mode = mode,
                            departure_datetime = departure_datetime,
                            #max_walk_dist = max_walk_dist,
                            max_trip_duration = max_trip_duration,
                            verbose = FALSE)
  
  head(ttm)
  saveRDS(ttm,paste0("Processing/Tempos/ttm_",i,".rds"))
  
  print(i)
}

