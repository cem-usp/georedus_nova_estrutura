#### Libraries ####

library(checkpoint)
library(tidyverse)
library(sf)
library(sp)
library(raster)
library(spdep)
library(spgwr)
library(tidyr)
library(nngeo)
library(lpSolve)
library(geosphere)
library(link2GI)
library(tidygraph)
library(igraph)
library(r5r)

mutate <- dplyr::mutate
select <- dplyr::select
filter <- dplyr::filter
rename <- dplyr::rename
distinct <- dplyr::distinct
pull <- dplyr::pull
summarize <- dplyr::summarize
nest <- tidyr::nest

setwd("C:/Users/taina.bittencourt.FNP/OneDrive/Documentos/GeoRedus/Analise")

# read municipal codes
municipios <- list.files("Inputs/Censo_Shapefiles/",pattern = "MUE250GC_SIR.shp",full.names = T) %>% map_df(st_read) %>%
  st_transform(4326)

# Uber resolution (hexagons)
hex <- 9

# Code of municipality
CD_GEOCODM <- "3550308"
  
# Import census data
universo <- read_csv2(paste0("Inputs/Censo_Universo_2010/",sig_uf,extra,"/CSV/Basico_",sig_uf,".csv"),locale=locale(encoding="latin1")) %>%
  filter(Cod_municipio == cod_mun) %>%
  mutate_all(~na_if(.,"X")) %>%
  mutate_all(as.character) %>%
  mutate_all(as.numeric) %>%
  rename(CD_GEOCODI = "Cod_setor") %>%
  rename(situacao_setor = "Situacao_setor",
         domicilios_pp = "V001",
         populacao_pp = "V002",
         renda_media_pp = "V009") %>%
  select(CD_GEOCODI,situacao_setor,domicilios_pp,populacao_pp,renda_media_pp) %>%
  left_join(read_csv2(paste0("Inputs/Censo_Universo_2010/",sig_uf,extra,"/CSV/Pessoa13_",sig_uf,".csv"),locale=locale(encoding="latin1")) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.character) %>%
              mutate_all(as.numeric) %>%
              rename(CD_GEOCODI = "Cod_setor") %>%
              rename(populacao = "V001") %>%
              mutate(pop_0_5 = V022 + V035 + V036 + V037 + V038 + V039,
                     pop_6_10 = V040 + V041 + V042 + V043 + V044,
                     pop_11_14 = V045 + V046 + V047 + V048,
                     pop_15_17 = V049 + V050 + V051) %>%
              select(CD_GEOCODI,populacao,pop_0_5,pop_6_10,pop_11_14,pop_15_17),by="CD_GEOCODI") %>%
  left_join(read_csv2(paste0("Inputs/Censo_Universo_2010/",sig_uf,extra,"/CSV/PessoaRenda_",sig_uf,".csv"),locale=locale(encoding="latin1")) %>%
              mutate_all(~na_if(.,"X")) %>%
              mutate_all(as.character) %>%
              mutate_all(as.numeric) %>%
              rename(CD_GEOCODI = "Cod_setor") %>%
              rename(pop10_sem_renda = "V010",
                     pop10_renda_meioSM = "V001",
                     pop10_renda_1SM = "V002",
                     pop10_renda_2SM = "V003",
                     pop10_renda_3SM = "V004",
                     pop10_renda_5SM = "V005",
                     pop10_renda_10SM = "V006",
                     pop10_renda_15SM = "V007",
                     pop10_renda_20SM = "V008",
                     pop10_renda_mais20SM = "V009") %>%
              select(CD_GEOCODI,pop10_sem_renda,pop10_renda_meioSM,pop10_renda_1SM,pop10_renda_2SM,pop10_renda_3SM,pop10_renda_5SM,pop10_renda_10SM,pop10_renda_15SM,pop10_renda_20SM,pop10_renda_mais20SM),by="CD_GEOCODI") %>%
  mutate(CD_GEOCODI = as.character(CD_GEOCODI))

# Import hexagonal grid
grid <- st_read(paste0("Outputs/grid",hex,"_",i,".gpkg"))

grid <- grid %>% left_join(universo,by="CD_GEOCODI")

# Prepare the travel time matrix
no_access <- NULL

matrix <- tibble(from_id = rep(unique(origin$id),length(unique(destination$id))),
                 to_id = rep(unique(destination$id),each=length(unique(origin$id)))) %>%
  mutate_at(c("from_id","to_id"),as.numeric) %>%
  left_join(ttm %>%
              mutate_at(c("from_id","to_id"),as.numeric),by=c("from_id","to_id")) %>%
  arrange(from_id,to_id)
matrix[is.na(matrix)] = 100000 

matrix <- matrix %>%
  spread(key="to_id",value="travel_time_p50") %>%
  column_to_rownames("from_id") %>%
  as.matrix() 

# Define origins and destinations
grid <- grid %>%
  mutate(id = as.numeric(id)) %>%
  arrange(id)

destination <- destination %>%
  left_join(hiper %>%
  ungroup() %>%
  filter(capacidade_pessoas > 0) %>%
  select(ID,capacidade_pessoas),by=c("id"="ID"))%>%
  mutate(id = as.numeric(id)) %>%
  arrange(id) 

#### Fix if capacity > demand #### 

pop <- round(grid$pop)
n_pop <- sum(pop)
opp <- round(destination$capacidade)
n_opp <- sum(opp)

if(n_pop >= n_opp){
  
  row.signs <- rep("<=",length(pop))
  row.rhs <- round(grid$pop)
  
  col.signs <- rep(">=",length(opp))
  col.rhs <- round(destination$capacidade_pessoas)
  
} else{
  
  col.signs <- rep(">=",length(pop))
  col.rhs <- round(grid$pop)
  
  row.signs <- rep("<=",length(opp))
  row.rhs <- round(destination$capacidade_pessoas)
  
  matrix <- matrix %>% t()
  
}
  
# OBT
solution <- lp.transport(cost.mat = matrix,
                         direction = "min",
                         row.signs = row.signs,
                         row.rhs = row.rhs,
                         col.signs = col.signs,
                         col.rhs = col.rhs)
solution
solution %>% saveRDS("outputs/solution_sp500_dbscan200.rds")
solution <- readRDS("outputs/solution_sp500_dbscan200.rds")

access <- solution$solution %>%
  as_tibble() 


if(n_pop >= n_opp){
  
  colnames(access) <- destination$id
  
access <- access %>%
  mutate(from_id = origin$id) %>%
  gather(key = "to_id",value = "match",-c(from_id)) %>%
  mutate_at(c("from_id","to_id"),as.numeric) 
  
} else{
  
  colnames(access) <- origin$id
  
access <- access %>%
  mutate(to_id = destination$id) %>%
  gather(key = "from_id",value = "match",-c(to_id)) %>%
  mutate_at(c("from_id","to_id"),as.numeric) 
  
}


sum(access$match)
sum(opp)
sum(pop)

match_opp <- access %>%
  filter(match > 0) %>%
  left_join(grid %>% st_drop_geometry(),by=c("from_id"="id")) %>%
  left_join(hiper,by=c("to_id"="ID")) %>%
  select("from_id","pop","to_id","capacidade_pessoas","match")

aux_desag <- access %>%
  left_join(ttm %>%
  mutate_at(c("from_id","to_id"),as.numeric),by=c("from_id","to_id")) %>%
  ungroup() %>%
  left_join(hiper,by=c("to_id"="ID")) %>%
  filter(match > 0)

access <- access %>%
  left_join(ttm %>%
  mutate_at(c("from_id","to_id"),as.numeric),by=c("from_id","to_id")) %>%
  ungroup() %>%
  group_by(from_id) %>%
  summarise(travel_time=stats::weighted.mean(travel_time_p50,match,na.rm=T),
            match = sum(match,na.rm=T))
access$travel_time[is.nan(access$travel_time)] <- NA

access <- grid %>%
  left_join(access,by=c("id"="from_id")) %>%
  mutate(no_match = round(pop)-match,
         no_match_pct = (round(pop)-match)/pop) %>%
  mutate(travel_time_final = travel_time) %>%
  mutate(travel_time_final = ifelse(no_match > 0.5,5000,travel_time_final))
  
  name_var <- "Tempo até espaços de\ncomercialização de alimentos"
  name_var2 <- "Pessoas sem acesso\na alimentos"
  plot <- PlotMap3(access,access$travel_time,name_var,access$no_match,name_var2)
  plot
  ggsave("sp_alimentos.png",plot,device = "png",path = "outputs/",dpi = 600,width=7,height = 7)


#### maps_functions_sp #### 


cols <- c(rev(brewer.pal(7, "OrRd")))
cols2 <- c(rev(brewer.pal(7,"BuPu")))

# Base theme map
theme_map <- function(...){
  theme(
    axis.line = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_rect(fill = "#f0f0f0", color = NA),
    plot.title = element_blank(),
    plot.subtitle = element_blank(),
    legend.title = element_text(size = 12, color = "#4e4d47",family="Helvetica"),
    legend.text = element_text(size = 10, hjust = 0, color = "#4e4d47",family="Helvetica"),
    legend.background = element_rect(fill = alpha('white', 0.5)),
    #legend.key = element_rect(color = NA, fill = NA),
    legend.key.size = unit(12, "cm"),
    ...)}

# Bivariate maps
PlotMap3 <- function(base,variable,name_var,variable2,name_var2) {
  
  zoom_x <- c(-46.85,-46.35)
  zoom_y <- c(-23.9,-23.4)
  bar_scale <- 7.5
  pos_legend <- c(0.75,0.25)
  
  breaks <- c(0,5,10,15,20,25,30,1000)
  #breaks <- c(0,10,20,30,40,50,60,10000)
  base$breaks <- cut(variable,breaks = breaks,include.lowest = TRUE,labels = breaks[2:8])
  breaks_scale <- levels(base$breaks) %>% as.numeric()
  labels <- c(paste0(breaks[2:7]," min."),"> 30 min.")
  
  breaks2 <- c(0,10,50,100,200,400,600,1000000)
  base$breaks2 <- cut(variable2,breaks = breaks2,include.lowest = TRUE,labels = breaks2[2:8])
  breaks_scale2 <- levels(base$breaks2) %>% as.numeric()
  labels2 <- c(paste0(breaks2[2:7]," pessoas"),"> 600 pessoas")
  
  # Plot map
  map <- ggplot() +
    geom_sf(data = back %>% filter(DN == "0"), mapping = aes(), fill = "#f0f0f0", size = 0.3, color = "white") +
    theme_map() +
    theme(legend.position = pos_legend) + 
    #geom_sf(data = hex,mapping=aes(),fill = "#C5C5C5",color = NA) +
    
    geom_sf(data = base, aes(fill = breaks), color = NA)  +
    scale_fill_manual(
      values = cols,
      breaks = rev(breaks_scale),
      name = name_var,
      drop = FALSE,
      labels = rev(labels),
      na.value = "transparent",
      guide = guide_legend(
        #direction = "vertical",
        keyheight = unit(3, units = "mm"),
        keywidth = unit(7, units = "mm"),
        title.position = 'top',
        #title.hjust = 0.5,
        #label.hjust = 1,
        #nrow = 1,
        #byrow = T,
        reverse = T,
        label.position = "right")) +
    
    new_scale_fill() +
    
    geom_sf(data=base, aes(fill = breaks2,alpha = breaks2),color=NA) +
    
    scale_fill_manual(
      values = cols2,
      breaks = rev(breaks_scale2),
      name = name_var2,
      drop = FALSE,
      labels = rev(labels2),
      na.value = "transparent",
      guide = guide_legend(
        #direction = "vertical",
        keyheight = unit(3, units = "mm"),
        keywidth = unit(7, units = "mm"),
        title.position = 'top',
        #title.hjust = 0.5,
        #label.hjust = 1,
        #nrow = 1,
        #byrow = T,
        reverse = T,
        label.position = "right")) +
    
    scale_alpha_manual(
      values = c(0,0.2,0.4,0.8,0.8,1,1),
      guide='none') +
    
    geom_sf(data = mask %>% filter(DN != 3), mapping = aes(), fill = "white", color = NA) +
    geom_sf(data = mun_city %>% summarise(), mapping = aes(), fill = "transparent", color = "white", size = 0.7) +
    #geom_sf(data = transport, mapping = aes(), color = "#606060", size = 0.5,linetype = "dashed") +
    coord_sf(xlim=zoom_x,ylim=zoom_y) #+
  #ggsn::scalebar(data = mun_city, dist = bar_scale, st.color = "#4e4d47", st.size=2, box.fill = c("#4e4d47","#f0f0f0"), box.color = "#4e4d47", border.size = 0.2, height=0.015, dist_unit = "km", location = "bottomleft", model = 'WGS84',transform = TRUE, anchor = c(x=zoom_x[1], y=zoom_y[1])) +
  #ggsn::north(data = mun_city, location = "topright", scale = 0.1, symbol = 6, anchor = c(x=zoom_x[2], y=zoom_y[2]))
  
  return(map)
}