library('tidyverse')
library('tidylog')
library('readxl')
library('sf')
library('mapview')
# Para conversão de coordenadas geográficas
library('measurements')

# Definir ano do Censo IBGE
ano <- '2010'

# Estrutura de pastas e arquivos
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros/%s', pasta_base, ano)
pasta_gpkg    <- sprintf('%s/02_GPKG', pasta_faces)
pasta_cnefe   <- sprintf('%s/CNEFE/CENSO_%s', pasta_base, ano)
pasta_c_short <- sprintf('%s/02_TXTS_SHORT', pasta_cnefe)
pasta_c_faces <- sprintf('%s/03_CNEFE_FACES', pasta_cnefe)
pasta_setores <- sprintf('%s/setores_censitarios', pasta_base)
pasta_set_gpkg <- sprintf('%s/%s/02_GPKG', pasta_setores, ano)
pasta_set_cent_gpkg <- sprintf('%s/CENTROIDES', pasta_set_gpkg)
dir.create(pasta_c_faces, recursive = TRUE, showWarnings = FALSE)

# Pasta de dados finalizados por etapa
pasta_dados     <- '/home/livre/Desktop/Base_GtsRegionais/GitLab/georedus/Dados'
pasta_cnefe_pub <- sprintf('%s/01_CNEFE_GEO/%s', pasta_dados, ano)
dir.create(pasta_cnefe_pub, recursive = TRUE, showWarnings = FALSE)

# Definir arquivo de log de saída
out_log_file <- sprintf('%s/log_coordenadas_geograficas_para_cnefe_%s.csv', pasta_cnefe_pub, ano)

# pasta_base    <- '/Volumes/Macintosh HD/Users/renataeflavio/Downloads/georedus/Dados'
# pasta_faces   <- sprintf('%s/faces_logradouros/%s', pasta_base, ano)
# pasta_gpkg    <- sprintf('%s/02_GPKG', pasta_faces)
# pasta_cnefe   <- sprintf('%s/CNEFE/CENSO_%s', pasta_base, ano)
# pasta_c_faces <- sprintf('%s/03_CNEFE_FACES', pasta_cnefe)
# pasta_setores <- sprintf('%s/setores_censitarios', pasta_base)
# pasta_set_gpkg <- sprintf('%s/%s/02_GPKG', pasta_setores, ano)
# pasta_set_cent_gpkg <- sprintf('%s/CENTROIDES', pasta_set_gpkg)
# dir.create(pasta_c_faces, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------

# Converte coordenadas geográficas em graus-minutos-sregundos em WGS84
# https://stackoverflow.com/questions/14404596/converting-geo-coordinates-from-degree-to-decimal
converter_latlon <- function(df) {
  # df <- caso_2
  # df <- cnefe_setor %>% filter(!is.na(LATITUDE))
  df <-
    df %>%
    # Coordenadas de lat lon estão como 23 54 33.4320 S, 46 42 34.6140 O. Para
    # serem compreendidas pelo conv_unit(), o que for Sul e Oeste precisa ser
    # transformado em negativo. Além disso, as letras precisam ser retiradas
    mutate(LAT2 = ifelse(str_detect(LATITUDE, ' S'),
                         str_replace(LATITUDE, '^([0-9 \\.]{12}[0-9]?) S', '-\\1'),
                         LATITUDE),
           LON2 = ifelse(str_detect(LONGITUDE, ' O'),
                         str_replace(LONGITUDE, '^([0-9 \\.]{12}[0-9]?) O', '-\\1'),
                         LONGITUDE)) %>%
    mutate(LAT3 = ifelse(str_detect(LAT2, ' N'),
                         str_replace(LAT2, '^([0-9 \\.]{12}[0-9]?) N', '\\1'),
                         LAT2),
           LON3 = ifelse(str_detect(LON2, ' L'),
                         str_replace(LON2, '^([0-9 \\.]{12}[0-9]?) L', '\\1'),
                         LON2))

  # Converter para WGS84
  df <- df %>% mutate(lat = conv_unit(LAT3, from = 'deg_min_sec', to = 'dec_deg'),
                      lon = conv_unit(LON3, from = 'deg_min_sec', to = 'dec_deg'))

  # Checar resultados
  # df %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326) %>% mapview(cex = 2)

  # Remover colunas temporárias
  df <- df %>% select(-c(LAT2, LON2, LAT3, LON3))
}


# Versão abreviada da função snap_points(), para calcular distância entre os
# pontos mais próximos de dois dataframes; retorna sf
centroid_nearest_feature <- function(df_points, df_points_or_lines) {
  # df_points <- caso_3_tmp
  # df_points_or_lines <- cnefe_matched %>% select(ID)

  # Transformar pontos em sf
  df_points <-
    df_points %>%
    mutate(dummy_id = 'dummy') %>%
    st_as_sf(coords = c('lon', 'lat'), crs = 4326) %>%
    st_transform(crs = st_crs(df_points_or_lines))

  # Detectar coordenadas do segmento de viário ou ponto mais próximo ao ponto.
  # Como todas as linhas se referem ao centróide, vamos fazer isso só para
  # a primeira e propagar os resultados no dataframe
  this <-
    df_points %>%
    head(1) %>%
    # Pegar ponto próximo de df_points_or_lines
    mutate(nearest_point = df_points_or_lines[st_nearest_feature(geometry, df_points_or_lines), ],
           # Pegar as linhas entre cada ponto e seu outro mais próximo
           line_to_point = st_nearest_points(geometry, nearest_point),
           # Pegar o segundo ponto (mais próximo) da linha sf resultante
           closest_point = st_cast(line_to_point, 'POINT')[2],
           # Calcular a distância entre o ponto original e o mais próximo
           distance = st_distance(geometry, closest_point)[, 1], ) %>%
    mutate(distance_origem = as.numeric(distance)) %>%
    select(-distance, -ID) %>%
    st_drop_geometry()

  # Propagar resultados para todos os pontos
  df_points <- left_join(df_points, this, by = 'dummy_id') %>% select(ID, distance_origem)

  return(df_points)

}

# # Associa os pontos de um dataframe ao viário mais próximo (dataframe de linhas
# # em SIRGAS); retorna sf em que o geometry são os pontos realocados
# # https://stackoverflow.com/questions/51292952/snap-a-point-to-the-closest-point-on-a-line-segment-using-sf/51300037#51300037
# snap_points <- function(df_points, df_roads, dist_threshold = 300) {
#   # df_points <- caso_2 %>% head()
#   # df_roads <- faces_set
#   # dist_threshold <- 300
#
#   # Transformar pontos em sf
#   df_points <-
#     df_points %>%
#     st_as_sf(coords = c('lon', 'lat'), crs = 4326) %>%
#     st_transform(crs = st_crs(df_roads))
#   # mapview(df_points, cex = 2)
#
#
#   # Detectar coordenadas do segmento de viário mais próximo ao ponto
#   # df_points <- head(df_points, 5)
#   points <-
#     df_points %>%
#     rowwise() %>%
#     # Pegar linha de viário mais próxima de df_roads
#     mutate(nearest_segment = df_roads[st_nearest_feature(geometry, df_roads), ],
#            # Pegar as linhas entre cada ponto e seu segmento mais próximo
#            line_to_point = st_nearest_points(geometry, nearest_segment),
#            # Pegar o segundo ponto (mais próximo) da linha sf resultante
#            closest_point = st_cast(line_to_point, 'POINT')[2],
#            # Calcular a distância entre o ponto original e o mais próximo
#            distance = st_distance(geometry, closest_point)[, 1], ) %>%
#     mutate(distance_origem = as.numeric(distance)) %>%
#     select(-distance)
#
#
#   # points %>% select(distance) %>% filter(as.numeric(distance) > dist_threshold)
#
#   # Se distância entre pontos foi maior que o limite, manter latlon original
#   points <-
#     points %>%
#     mutate(new_geometry = st_sfc(ifelse(distance_origem <= dist_threshold,
#                                         st_geometry(closest_point),
#                                         geometry), # era: geometry
#                                  crs = st_crs(df_roads))) %>%
#     # Vamos precisar renomear a geometry anterior para poder descartá-la - o
#     # curioso é que isso só pode ser feito como select() e não rename(). Se for
#     # pelo st_drop_geometry(), o sf vai perder o CRS
#     select(names(.),  original_geometry = geometry, geometry = new_geometry) %>%
#     st_set_geometry('geometry') %>%
#     # Remover linhas cmo GEOMETRYCOLLECTION EMPTY
#     filter(!st_is_empty(geometry)) %>%
#     st_cast("POINT") %>%
#     mutate(lat = st_coordinates(geometry)[,2],
#            lon = st_coordinates(geometry)[,1]) %>%
#     # Remover linhas cuja distância é maior do que o limite
#     filter(distance_origem <= dist_threshold) %>%
#     select(-c(nearest_segment, line_to_point, closest_point, original_geometry)) %>%
#     st_drop_geometry()
#
#   # # Remover linhas cuja distância é maior do que o limite
#   # points <-
#   #   points %>%
#   #   filter(as.numeric(distance) <= dist_threshold) %>%
#   #   select(-c(nearest_segment, line_to_point, closest_point, distance, original_geometry))
#
#   # mapview(points %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326), color = 'red') + mapview(df_points, color = 'green') + mapview(df_roads)
#
#   return(points)
#
#   # mapview(points, color = 'red') + mapview(df_points, color = 'green') + mapview(df_roads)
#
# }


# ------------------------------------------------------------------------------
# Associar as coordenadas geográficas a cada linha do CNEFE
# ------------------------------------------------------------------------------

# Observações:
# 3 cidades na Bahia sem arquivo de face de logradouro: '2919207', '2919926', '2930709'
# 1 CD_GEOCODI tem as faces de quadra vazias: '210005505000064'

# Abrir listagem de municípios para relação de UFs
ufs <- sprintf('%s/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces)
ufs <- read_excel(ufs, col_types = 'text')
ufs <- ufs %>% select(COD_MUN = Município, SIGLA_UF = UF) %>% distinct()

# Abrir seleção de setores censitários
set_censo <- sprintf('%s/georedus_setores_censitarios_%s.csv', pasta_base, ano)
set_censo <- read_delim(set_censo, delim = ';', col_types = 'c')


# # Testar com Marsilac
# marsilac <- data.frame(CD_GEOCODI =  c('355030852000002', '355030852000007', '355030852000020',
#                                        '355030852000021', '355030852000065', '355030852000066',
#                                        '355030852000069', '355030852000070', '355030852000071'))
# set_censo <- marsilac


# Remover setores censitários que já estão finalizados
if (file.exists(out_log_file)) {
  setores_ok <- read_delim(out_log_file, delim = ';', col_select = 'CD_GEOCODI', col_types = cols(.default = "c"))

  set_censo <- set_censo %>% filter(!CD_GEOCODI %in% setores_ok$CD_GEOCODI)
  rm(setores_ok)
}

# set_censo <- set_censo %>% filter(!str_starts(CD_GEOCODI, '35'))
# set_censo <- set_censo %>% filter(str_starts(CD_GEOCODI, '2919207'))
# set_censo <- set_censo %>% slice(1:6306)

# Variáveis de controle do loop
last_uf <- 'dummy'
last_muni <- 'dummy'

detach("package:tidylog")
for (setor in set_censo$CD_GEOCODI) {
  # setor <- set_censo$CD_GEOCODI[1]
  # setor <- '355030801000129' # setor com zero linhas resultantes (CD_GEO menor)
  # setor <- '355030852000007'
  # setor <- '210005505000064'
  print(setor)


  # Setor pertence a qual município e estado?
  cod_munic <- str_sub(setor, 1, 7)
  cod_uf    <- str_sub(cod_munic, 1, 2)
  uf <- ufs %>% filter(COD_MUN == cod_munic) %>% select(SIGLA_UF) %>% pull()

  # Abrir dados CNEFE por estado, já considerando somente municípios de interesse;
  # só abrir se o arquivo cnefe do estado já não estiver aberto
  if (last_uf != uf) {

    # Ler arquivo usando um delimitador dummy
    cnefe <- sprintf('%s/%s_short.txt', pasta_c_short, cod_uf)
    cnefe <- read_delim(cnefe, delim = ';', col_names = FALSE, col_types = 'c')

    # Separar string grande de texto em colunas
    cnefe <-
      cnefe %>%
      mutate(#COD_MUN     = str_sub(X1, 1, 7), # só para filtrar municípios
             CD_GEOCODI  = str_sub(X1, 1, 15),
             SITUACAO    = str_sub(X1, 16, 16), # urbano / rural
             LGR_TIPO    = str_sub(X1, 17, 36),
             LGR_TITULO  = str_sub(X1, 37, 66),
             LGR_NOME    = str_sub(X1, 67, 126),
             LGR_NUM     = str_sub(X1, 127, 134),
             LGR_NUM_MOD = str_sub(X1, 135, 141),
             LATITUDE    = str_sub(X1, 142, 156),
             LONGITUDE   = str_sub(X1, 157, 171),
             COD_ESPECIE = str_sub(X1, 172, 173),
             DSC_ESTAB   = str_sub(X1, 174, 213),
             NUM_QUADRA  = str_sub(X1, 214, 216),
             NUM_FACE    = str_sub(X1, 217, 219),
             CEP         = str_sub(X1, 220, 227),
             .before = 'X1') %>%
      select(-X1)

    # Remover trailing spaces e inserir NA onde valor é espaço vazio ('')
    cnefe <- cnefe %>% mutate(across(everything(), ~ str_trim(.x, side = 'right')),
                              across(everything(), ~ ifelse(. == '', as.character(NA), .)))


    # Criar coluna CD_GEO, para associar com faces de quadra
    cnefe <- cnefe %>% mutate(CD_GEO = str_c(CD_GEOCODI, NUM_QUADRA, NUM_FACE, sep = ''),
                              .before = 1)
    # head(cnefe)

    # Abrir centróides dos setores censitários por estado
    centroides_set <- sprintf('%s/%s_centroides_setores.csv', pasta_set_cent_gpkg, cod_uf)
    centroides_set <- read_delim(centroides_set, delim = ';', col_types = "cdd")
    # centroides_set %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326) %>% mapview()

  }


  # Criar pasta de saída
  pasta_cf_munic <- sprintf('%s/%s/%s', pasta_c_faces, cod_uf, cod_munic)
  dir.create(pasta_cf_munic, recursive = TRUE, showWarnings = FALSE)

  # Definir arquivo de saída
  out_gpkg <- sprintf('%s/%s.gpkg', pasta_cf_munic, setor)

  # Rodar somente se arquivo resultante não existir
  if (!file.exists(out_gpkg)) {

    # Isolar linhas do CNEFE referentes ao setor censitário
    cnefe_setor <- cnefe %>% filter(CD_GEOCODI == setor) %>% mutate(ID = row_number(), .before = 1)
    # Registrar número de casos para log
    qtd_linhas_cnefe <- nrow(cnefe_setor)

    # TODO: Se não há linhas do CNEFE, script deve pular todo o resto aqui e
    # ir direto para a gravação do log. Ex. setor <- '355030852000070'

    # Registrar quantidade de domicílios presentes no CNEFE
    cnefe_set_dom_part  <- cnefe_setor %>% filter(COD_ESPECIE == '01') %>% nrow()
    cnefe_set_dom_colet <- cnefe_setor %>% filter(COD_ESPECIE == '02') %>% nrow()

    # Se setor pertence a um shape de município que já esteja aberto, não precisa abrir de novo
    # if (exists('faces') && is.data.frame(get('faces')) && setor %in% faces$CD_SETOR)
    if (cod_munic != last_muni) {
      # Na base de 2010, não há arquivos de faces de quadra para os seguintes
      # COD_MUN: '2919207', '2919926' e '2930709'. Vamos abrir uma exceção aqui:
      faces_file <- sprintf('%s/%s/%s_v%s.gpkg', pasta_gpkg, cod_uf, cod_munic, ano)
      if (file.exists(faces_file)) {
        faces <- read_sf(faces_file)
      } else {
        # Quando arquivo não existe, vamos criar um sf dummy de forma que o
        # caso_1 seja desconsiderado
        faces <- data.frame(ID = 'X', CD_GEO = 'X', CD_SETOR = 'X', CD_SETOR_JOINED = 'X', lat = 0, lon = 0)
        faces <- faces %>% st_as_sf(coords = c('lon', 'lat'), crs = 31983)
      }
    }

    # Isolar somente faces referentes ao setor censitário
    faces_set <- faces %>% filter(CD_SETOR == setor | CD_SETOR_JOINED == setor)
    # faces_set %>% filter(CD_SETOR != CD_SETOR_JOINED)
    # mapview(faces_set)

    # Puxar dados de latlon dos centróides das faces de quadra
    faces_set_cent <-
      st_centroid(faces_set) %>%
      mutate(lat = st_coordinates(.)[,2],
             lon = st_coordinates(.)[,1]) %>%
      st_drop_geometry() %>%
      select(CD_GEO, lat, lon) %>%
      # Alguns arquivos de faces têm linhas com CD_GEO duplicadas mas latlon
      # diferentes - manter só uma
      distinct(CD_GEO, .keep_all = TRUE)


    # Temos quatro casos para fazer o map matching:
    # (1) CNEFE e faces podem ser associados via CD_GEO -> atribuir latlon do centróide da face de quadra
    caso_1 <- cnefe_setor %>% left_join(faces_set_cent, by = 'CD_GEO') %>% filter(!is.na(lat))
    caso_1 <- caso_1 %>% mutate(distance_origem = as.double(NA),
                                geo_method = 'centroides quadras')
    # caso_1 %>% select(ID, CD_GEO, lat, lon)

    # Registrar número de casos para log
    qtd_caso_1 <- nrow(caso_1)
    # caso_1 %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326) %>% mapview(cex = 2)


    # (2) há dados de latlon na linha -> manter latlon originais (possibilidade
    # é associar ao viário mais próximo, comentado no código)
    caso_2 <- cnefe_setor %>% filter(!ID %in% caso_1$ID & !is.na(LATITUDE))
    if (nrow(caso_2) > 0) {
      caso_2 <- converter_latlon(caso_2)
      caso_2 <- caso_2 %>% filter(!is.na(lat) & !is.na(lon))
      # caso_2 <- snap_points(caso_2, faces_set, dist_threshold = 300)
      # caso_2 <- caso_2 %>% mutate(geo_method = 'aproximação viário')
      caso_2 <- caso_2 %>% mutate(distance_origem = as.double(NA),
                                  geo_method = 'latlon originais')

      # Registrar número de casos para log
      qtd_caso_2 <- nrow(caso_2)

    } else {
      # Registrar número de casos para log
      qtd_caso_2 <- 0

    }

    # Juntar casos 1 e 2 - se ambos forem vazios, vai gerar um warning:
    # In max(cc[[2]], na.rm = TRUE) :
    # nenhum argumento não faltante para max; retornando -Inf
    cnefe_matched <- rbind(caso_1, caso_2) %>% ungroup() %>% arrange(ID)

    # Se todas as linhas já estão processadas, gravar resultados
    if (qtd_caso_1 + qtd_caso_2 == qtd_linhas_cnefe) {

      # Registrar número de casos para log
      qtd_caso_3 <- 0
      # Registrar quantidade de domicílios do caso 3
      cnefe_set_dom_part_c3  <- 0
      cnefe_set_dom_colet_c3 <- 0
      dist_caso_3 <- as.double(NA)

      cnefe_matched <- cnefe_matched %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326)
      st_write(cnefe_matched, out_gpkg, driver = 'GPKG', append = FALSE)
      # mapview(cnefe_matched)

    } else {
      # (3) Não é possível estabelecer uma relação entre a face de quadra do shape
      # de logradouros e o CNEFE; além disso, a linha do CNEFE não possui dados de
      # latlon. Para esses casos, vamos adotar o centróide do setor censitário e
      # registrar a distância de cada ponto até o mais próximo dos casos 1 ou 2.
      # O objetivo é deixar algum registro do quão longe esses pontos estão dos
      # demais que possuem coordenadas geográficas para tomar uma decisão sobre
      # descartá-los ou não
      caso_3 <- cnefe_setor %>% filter(!ID %in% caso_1$ID & !ID %in% caso_2$ID)

      # Registrar número de casos para log
      qtd_caso_3 <- nrow(caso_3)

      # Registrar quantidade de domicílios do caso 3
      cnefe_set_dom_part_c3  <- caso_3 %>% filter(COD_ESPECIE == '01') %>% nrow()
      cnefe_set_dom_colet_c3 <- caso_3 %>% filter(COD_ESPECIE == '02') %>% nrow()


      # Agregar centróides do setor
      caso_3_tmp <- caso_3 %>% left_join(centroides_set, by = 'CD_GEOCODI') %>% select(ID, lat, lon)

      # Calcular distância do ponto mais próximo, quando há pontos
      if (nrow(cnefe_matched) > 0) {
        cnefe_matched <- cnefe_matched %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326)
        # caso_3_tmp <- centroid_nearest_feature(caso_3_tmp, cnefe_matched %>% select(ID)
        caso_3_tmp <- centroid_nearest_feature(caso_3_tmp, cnefe_matched)

        # Atualizar dataframe caso_3
        caso_3 <-
          caso_3_tmp %>%
          mutate(geo_method = 'centróide setor - dist pontos') %>%
          left_join(caso_3, by = 'ID') %>%
          relocate(all_of(c('distance_origem', 'geo_method', 'geometry')), .after = -1)

        # Registrar distância calculada entre centróide e ponto/linha mais próximos
        dist_caso_3 <- caso_3$distance_origem[1]

        # Gravar resultados
        cnefe_matched <- rbind(cnefe_matched, caso_3) %>% arrange(ID)
        st_write(cnefe_matched, out_gpkg, driver = 'GPKG', append = FALSE)

      } else {
        # Se não há pontos, a distância vai ser a da linha mais próxima
        # caso_3_tmp <- centroid_nearest_feature(caso_3_tmp, faces_set %>% select(ID))
        caso_3_tmp <- centroid_nearest_feature(caso_3_tmp, faces_set)
        # mapview(caso_3_tmp)

        # Atualizar dataframe caso_3
        caso_3 <-
          caso_3_tmp %>%
          mutate(geo_method = 'centróide setor - dist faces') %>%
          left_join(caso_3, by = 'ID') %>%
          relocate(all_of(c('distance_origem', 'geo_method', 'geometry')), .after = -1)

        # Registrar distância calculada entre centróide e ponto/linha mais próximos
        # ATENÇÃO: há um subcaso desses caso_3 que é quando o setor censitário é
        # muito pequeno e não passam viários por ele. Nesses casos, a variável
        # dist_caso_3 vai ser NA (ver, por exemplo, CD_GEOCODI 355030802000019)
        # ainda que qtd_caso_3 será maior que zero. Nos shapefiles resultantes,
        # o filtro vai ser pelo atributo geo_method com distance_origem = NA.
        # No log essas variáveis estão abaixo e o filtro será:
        # filter(centroide_setor > 0 & is.na(dist_cent_setor))
        dist_caso_3 <- caso_3$distance_origem[1]

        # Gravar resultados
        st_write(caso_3, out_gpkg, driver = 'GPKG', append = FALSE)

      }

    }

    # Registrar um log de quantas linhas
    out_log <- data.frame(CD_GEOCODI   = setor,
                          linhas_cnefe = qtd_linhas_cnefe,
                          centroide_face   = qtd_caso_1,
                          latlon_original  = qtd_caso_2,
                          centroide_setor  = qtd_caso_3,
                          dist_cent_setor  = dist_caso_3,
                          # sem_local   = qtd_caso_4,
                          dom_particular_tot = cnefe_set_dom_part,
                          dom_coletivo_tot   = cnefe_set_dom_colet,
                          dom_partic_sem_loc = cnefe_set_dom_part_c3,
                          dom_colet_sem_loc  = cnefe_set_dom_colet_c3)

    # Gravar log de tratamento de linhas do CNEFE
    if (file.exists(out_log_file)) {
      write_delim(out_log, out_log_file, delim = ';', append = TRUE)
    } else {
      write_delim(out_log, out_log_file, delim = ';', append = FALSE)
    }
  }

  # Criar variáveis de controle para o loop
  last_uf <- uf
  last_muni <- cod_munic

  # Limpar ambiente
  rm(setor, cod_uf, pasta_cf_munic, out_gpkg, cnefe_setor, qtd_linhas_cnefe,
     cnefe_set_dom_part, cnefe_set_dom_colet, faces_set, faces_set_cent,
     caso_1, qtd_caso_1, caso_2, qtd_caso_2, cnefe_matched, caso_3, qtd_caso_3, dist_caso_3,
     cnefe_set_dom_part_c3, cnefe_set_dom_colet_c3, caso_3_tmp, out_log)

}


# ------------------------------------------------------------------------------
# Remover duplicatas do log
# ------------------------------------------------------------------------------

# Reordenar e retirar eventuais duplicatas do arquivo de log
setores_ok <- read_delim(out_log_file, delim = ';', col_types = cols(.default = "c"))
file.copy(out_log_file, str_replace(out_log_file, '\\.csv$', '_BKP.csv'))
setores_ok <- setores_ok %>% distinct() %>% arrange(CD_GEOCODI)
write_delim(setores_ok, out_log_file, delim = ';')
rm(setores_ok)


# ------------------------------------------------------------------------------
# Checar se todas as linhas do CNEFE estão com coordenadas
# ------------------------------------------------------------------------------

# Abrir listagem de municípios para relação de UFs
ufs <- sprintf('%s/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces)
ufs <- read_excel(ufs, col_types = 'text')
ufs <- ufs %>% mutate(COD_UF = str_sub(Município, 1, 2)) %>% select(COD_UF) %>% distinct()

detach("package:tidylog")
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[1]

  # Ler arquivo usando um delimitador dummy
  cnefe <- sprintf('%s/%s_short.txt', pasta_c_short, cod_uf)
  cnefe <- read_delim(cnefe, delim = ';', col_names = FALSE, col_types = 'c')

  # Calcular quantidades de linhas do CNEFE processadas por município
  setores_ok <- read_delim(out_log_file, delim = ';', col_types = 'ciiiidiiii')
  setores_ok <- setores_ok %>% filter(str_starts(CD_GEOCODI, cod_uf))
  setores_ok <- setores_ok %>% mutate(COD_MUN = str_sub(CD_GEOCODI, 1, 7), .before = 1)
  # head(setores_ok)

  # Checagem: quantidade de linhas bate?
  if (sum(setores_ok$linhas_cnefe) == nrow(cnefe)) {
    print(sprintf('Checagem de linhas do CNEFE OK para UF: %s', cod_uf))
  } else {
    # Se não bate, onde está o problema?
    cnefe <- cnefe %>% mutate(COD_MUN = str_sub(X1, 1, 7)) %>% select(-X1)
    cnefe_short <- cnefe %>% group_by(COD_MUN) %>% tally() %>% ungroup() %>% rename(cnefe = n)
    setores_short <- setores_ok %>% group_by(COD_MUN) %>% summarise(result = sum(linhas_cnefe)) %>% ungroup()

    print(sprintf('Problema na checagem de linhas do CNEFE para UF: %s', cod_uf))

    # A soma de todas as linhas do CNEFE estão batendo entre a fonte e os resultados processados?
    this <- left_join(cnefe_short, setores_short, by = 'COD_MUN') %>% filter(cnefe != result)
    this
  }

}


# test_code <- '3550308'
# cnefe %>% filter(COD_MUN == test_code)
#
# # Checar por setor censitário
# cnefe_setores <- cnefe %>% filter(COD_MUN == test_code) %>% group_by(CD_GEOCODI) %>% tally() %>% ungroup() %>% rename(cnefe = n)
# setores_res   <- setores_ok %>% filter(COD_MUN == test_code) %>% group_by(CD_GEOCODI) %>% summarise(result = sum(linhas_cnefe)) %>% ungroup()
# left_join(cnefe_setores, setores_res, by = 'CD_GEOCODI') %>% filter(cnefe != result)
# left_join(cnefe_setores, setores_res, by = 'CD_GEOCODI') %>% filter(is.na(result))
#
#
# # Se algum município der diferença, checar por município:
# cnefe_short %>% filter(COD_MUN == test_code)
# setores_short %>% filter(COD_MUN == test_code)


# ------------------------------------------------------------------------------
# Resumos dos resultados
# ------------------------------------------------------------------------------

# Abrir listagem de municípios para relação de UFs
ufs <- sprintf('%s/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces)
ufs <- read_excel(ufs, col_types = 'text')
ufs <- ufs %>% mutate(COD_UF = str_sub(Município, 1, 2)) %>% select(COD_UF, SIGLA_UF = UF) %>% distinct()

setores_ok <- read_delim(out_log_file, delim = ';', col_types = 'ciiiidiiii')
setores_ok <-
  setores_ok %>%
  mutate(COD_UF = str_sub(CD_GEOCODI, 1, 2),
         COD_BR = 'BR') %>%
  left_join(ufs, by = 'COD_UF') %>%
  relocate(COD_BR, COD_UF, SIGLA_UF, .before = 1)


no_brasil <-
  setores_ok %>%
  group_by(COD_BR) %>%
  summarise(linhas_cnefe    = sum(linhas_cnefe),
            centroide_face  = sum(centroide_face),
            latlon_original = sum(latlon_original),
            centroide_setor = sum(centroide_setor),
            p_centroide_face  = round(centroide_face / linhas_cnefe  * 100, 1),
            p_latlon_original = round(latlon_original / linhas_cnefe * 100, 1),
            p_centroide_setor = round(centroide_setor / linhas_cnefe * 100, 1)) %>%
  select(-c(centroide_face, latlon_original, centroide_setor)) %>%
  ungroup()

no_brasil # - geral
#   COD_BR linhas_cnefe p_centroide_face p_latlon_original p_centroide_setor
#   <chr>         <int>            <dbl>             <dbl>             <dbl>
# 1 BR         81552176             66.7              13.2              20.1

no_brasil # - regiões metropolitanas
# COD_BR linhas_cnefe p_centroide_face p_latlon_original p_centroide_setor
# <chr>           <int>            <dbl>             <dbl>             <dbl>
# 1 BR         34136175               71               2.6              26.4

por_estado <-
  setores_ok %>%
  group_by(SIGLA_UF, COD_UF) %>%
  summarise(linhas_cnefe    = sum(linhas_cnefe),
            centroide_face  = sum(centroide_face),
            latlon_original = sum(latlon_original),
            centroide_setor = sum(centroide_setor),
            p_centroide_face  = round(centroide_face  / linhas_cnefe * 100, 1),
            p_latlon_original = round(latlon_original / linhas_cnefe * 100, 1),
            p_centroide_setor = round(centroide_setor / linhas_cnefe * 100, 1)) %>%
  select(-c(centroide_face, latlon_original, centroide_setor)) %>%
  ungroup() %>%
  arrange(SIGLA_UF)


tail(por_estado, 20) #- geral
# SIGLA_UF COD_UF linhas_cnefe p_centroide_face p_latlon_original p_centroide_setor
#  <chr>    <chr>           <int>            <dbl>             <dbl>             <dbl>
#  1 AC       12           283321             66.8              27.8               5.4
#  2 AL       27          1208310             72                17.4              10.6
#  3 AM       13          1091726             77.8              14.9               7.3
#  4 AP       16           217529             78.1               8.3              13.6
#  5 BA       29          6474545             54.3              22                23.6 *
#  6 CE       23          3348627             68.1              21.1              10.8
#  7 DF       53           956344             94.1               1.3               4.7
#  8 ES       32          1657966             74.3              16                 9.7
#  9 GO       52          2733412             82.7              12.7               4.6
# 10 MA       21          2290312             65.9              15.8              18.3
# 11 MG       31          8922565             75.7              17                 7.3
# 12 MS       50          1101543             79.1              17.3               3.6
# 13 MT       51          1376728             70                21.8               8.2
# 14 PA       15          2676742             63.3              20.2              16.5 *
# 15 PB       25          1644703             68.2              22.5               9.3
# 16 PE       26          3624665             43.2              12.8              44
# 17 PI       22          1323611             50.9              27.9              21.2 *
# 18 PR       41          4572947             78.4              14.9               6.6
# 19 RJ       33          7027708             81.9               1.9              16.2
# 20 RN       24          1323224             76.4              15.1               8.5
# 14 RO       11           698008             62                26.8              11.3 *
# 15 RR       14           169923             64.9              15.3              19.8 *
# 16 RS       43          5129203             63.6              15.8              20.6 *
# 17 SC       42          2942785             81.8               8.8               9.4
# 18 SE       28           879262             71.3              15.1              13.6
# 19 SP       35         17283155             54.3               4.9              40.8 *
# 20 TO       17           593312             71.3              22.1               6.7

tail(por_estado, 20) # - regiões metropolitanas
# SIGLA_UF COD_UF linhas_cnefe p_centroide_face p_latlon_original p_centroide_setor
# <chr>   <chr>             <int>            <dbl>             <dbl>             <dbl>
#  1 AC       12           127258             86.7               8.8               4.5
#  2 AL       27           467506             91.3               1.2               7.5
#  3 AM       13           741657             87.2               8.1               4.7
#  4 AP       16           162906             82.9               4                13.1
#  5 BA       29          1542004             54.3               0.6              45.1 *
#  6 CE       23          1378311             85.6               3.6              10.8
#  7 DF       53           956344             94.1               1.3               4.7
#  8 ES       32           748730             89.7               1.7               8.5
#  9 GO       52          1434009             89.2               5.8               5
# 10 MA       21           837441             80.3               8.4              11.2
# 11 MG       31          2293964             85.8               3.5              10.7
# 12 MS       50           331558             97.8               1.3               0.9
# 13 MT       51           396872             78.7               9.3              12
# 14 PA       15           834467             78.2               2.7              19.2
# 15 PB       25           453406             84.4               2.8              12.8
# 16 PE       26          1414519             24.6               1.1              74.3 *
# 17 PI       22           367428             47.8              10                42.3 *
# 18 PR       41          1314703             87.4               5.3               7.3
# 19 RJ       33          5122967             82.9               0.7              16.4
# 20 RN       24           573623             87.8               6.1               6.1
# 15 RO       11           165843             80.5               7.9              11.7
# 16 RS       43          1735154             65.9               3.2              30.9 *
# 17 SC       42           491105             89                 4                 6.9
# 18 SE       28           324817             94.5               1.6               3.9
# 19 SP       35          9758375             52.8               1.2              46   *
# 20 TO       17           161208             85.7              11.2               3.1

# 4% da base possui dados de latlon - regiões metropolitanas
# filter: removed 120,515 rows (96%), 5,616 rows remaining
setores_ok %>% filter(latlon_original > 0)

# Regiões metropolitanas:
# 42% da base possui linhas do CNEFE que foram jogadas para o centróide do setor
# filter: removed 73,391 rows (58%), 52,740 rows remaining
setores_ok %>% filter(centroide_setor > 0)

