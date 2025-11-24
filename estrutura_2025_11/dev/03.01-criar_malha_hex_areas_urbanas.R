########################################################################################
# Para gerar a malha hexagonal de áreas urbanizadas à nível Brasil, primeiro 
# unir as geometrias de áreas urbanizadas do IBGE (2019) e os setores censitários
# marcados como urbanos de 2022

########################################################################################
# Bibliotecas utilizadas
library(tidyverse)
library(dplyr)
library(sf)
library(h3jsr)
#library(ggplot2)
library(tibble)

########################################################################################
# Definir diretório de trabalho

########################################################################################
## Criar malha hexagonal para áreas urbanizadas - Brasil 

# Definir caminho do arquivo e diretório de saída

dir_arquivo <- "areasesetoresurbanos/"
dir_outuput <- "Output/"

# Definir resolução do hexágono
hex <- 9 

# Ler o shapefile e corrigir geometrias inválidas
aurb <- st_read(paste0(dir_arquivo, 'areasesetoresurbanos.shp')) %>%
  st_transform(4674)


# Agrupar geometrias por Unidade Federativa
aurb_mun <- aurb %>%
  group_by(CD_MUN) %>%
  summarise(geometry = st_combine(geometry), .groups = 'drop')

aurb_mun <- aurb_mun %>% arrange(desc(CD_MUN))

#######################################################################################
## Gerar malha hexagonal

# Criar lista para armazenar todos os polígonos hexagonais
malha_hex_lista <- list()


for (i in unique(aurb_mun$CD_MUN)) {
  
  message(i)
  
  # Extrair o polígono de cada município
  pol <- aurb_mun %>% filter(CD_MUN == i)
  
  # Converter o polígono original em células hexagonais
  pol_hex <- polygon_to_cells(pol, res = hex, simple = FALSE)
  
  # Extrair os endereços H3 e converter para polígonos
  pol_hex_polygons <- cell_to_polygon(unlist(pol_hex$h3_addresses), simple = FALSE)
  
  # Armazenar o resultado na lista
  malha_hex_lista[[i]] <- pol_hex_polygons
}

# Unir todos os polígonos hexagonais gerados
aurb_hex <- do.call(rbind, malha_hex_lista)

#plot <- ggplot(data = aurb_hex) +
#  geom_sf(fill = "lightblue", color = "darkblue", lwd = 0.2) +
#  labs(title = "Mapa Hexagonal - Áreas Urbanas do Brasil")

# Salvar o mapa
#ggsave("Mapa_Hexagonal_Todas_Areas.png", plot = plot, width = 10, height = 8, dpi = 300)

aurb_hex <- aurb_hex %>%
  rownames_to_column(var = "id_municipio")

aurb_hex$id_municipio <- substr(as.character(aurb_hex$id_municipio), 1, 7)

# Escrever o shapefile de saída
st_write(aurb_hex, paste0(dir_outuput, 'areasesetoresurbanos_hex.shp'), delete_layer = TRUE)

# Escrever o geopackage de saída
st_write(aurb_hex, paste0(dir_outuput, 'areasesetoresurbanos_hex.gpkg'), delete_layer = TRUE)



