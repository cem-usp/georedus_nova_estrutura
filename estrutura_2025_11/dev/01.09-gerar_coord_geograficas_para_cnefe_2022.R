library('tidyverse')
library('tidylog')
library('readxl')
library('sf')
library('mapview')
# Para conversão de coordenadas geográficas
library('measurements')

# Definir ano do Censo IBGE
ano <- '2022'

# Estrutura de pastas e arquivos
pasta_base    <- '/home/livre/Desktop/Base_GtsRegionais/Arquivos_CENSO'
pasta_faces   <- sprintf('%s/faces_logradouros', pasta_base)
pasta_gpkg    <- sprintf('%s/%s/02_GPKG', pasta_faces, ano)
pasta_cnefe   <- sprintf('%s/CNEFE/CENSO_%s', pasta_base, ano)
pasta_c_munic <- sprintf('%s/02_CSVS_SHORT', pasta_cnefe)
pasta_c_faces <- sprintf('%s/03_CNEFE_FACES', pasta_cnefe)
pasta_c_faces   <- '/media/livre/SSD120GB/CENSO_2022/03_CNEFE_FACES'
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


# Puxar relação UF, COD_UF
ufs <- sprintf('%s/2010/composicao_dos_arquivos_da_Base_de_Faces_de_Logradouros_do_CD2010.xls', pasta_faces)
ufs <- read_excel(ufs, col_types = 'text') %>% mutate(COD_UF = str_sub(Município, 1, 2), .before = 1)
ufs <- ufs %>% select(COD_UF, SIGLA_UF = UF) %>% distinct()


# pasta_base    <- '/Volumes/Macintosh HD/Users/renataeflavio/Downloads/georedus/Dados'
# pasta_faces   <- sprintf('%s/faces_logradouros/%s', pasta_base, ano)
# pasta_gpkg    <- sprintf('%s/02_GPKG', pasta_faces)
# pasta_cnefe   <- sprintf('%s/CNEFE/CENSO_%s', pasta_base, ano)
# pasta_c_munic <- sprintf('%s/03_TXTS_MUNIC', pasta_cnefe)
# pasta_c_faces <- sprintf('%s/03_CNEFE_FACES', pasta_cnefe)
# pasta_setores <- sprintf('%s/setores_censitarios', pasta_base)
# pasta_set_gpkg <- sprintf('%s/%s/02_GPKG', pasta_setores, ano)
# pasta_set_cent_gpkg <- sprintf('%s/CENTROIDES', pasta_set_gpkg)
# dir.create(pasta_c_faces, recursive = TRUE, showWarnings = FALSE)


# ------------------------------------------------------------------------------
# Funções
# ------------------------------------------------------------------------------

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


# ------------------------------------------------------------------------------
# Associar as coordenadas geográficas a cada linha do CNEFE
# ------------------------------------------------------------------------------

# Abrir setores censitários
set_censo <- sprintf('%s/georedus_setores_censitarios_%s.csv', pasta_base, ano)
set_censo <- read_delim(set_censo, delim = ';', col_types = 'c')
munics <- set_censo %>% mutate(CD_MUN = str_sub(COD_SETOR, 1, 7)) %>% select(CD_MUN) %>% distinct()

# Remover setores censitários que já estão finalizados
if (file.exists(out_log_file)) {
  setores_ok <- read_delim(out_log_file, delim = ';', col_select = 'COD_SETOR', col_types = cols(.default = "c"))

  set_censo <- set_censo %>% filter(!COD_SETOR %in% setores_ok$COD_SETOR)
  rm(setores_ok)
}

# set_censo <- set_censo %>% filter(!str_starts(COD_SETOR, '3[135]') & !str_starts(COD_SETOR, '29'))
# set_censo <- set_censo %>% filter(str_starts(COD_SETOR, '35'))
# set_censo <- set_censo %>% filter(str_starts(COD_SETOR, '29') | str_starts(COD_SETOR, '31') | str_starts(COD_SETOR, '33'))

# set_censo <- set_censo %>% filter(str_starts(COD_SETOR, '2919207'))
# set_censo <- set_censo %>% slice(1:29939)


# Variáveis de controle do loop
last_uf <- 'dummy'
last_muni <- 'dummy'

# TODO: Diferentemente de 2010, em 2022 não há linhas do CNEFE que não possam
# ser associadas à face de logradouro e/ou não tenham latlon. Com isso, o caso_3
# abaixo não se aplica e esta parte do script seria bem mais rápida se rodasse
# por município em vez de por setor censitário.
# TODO: Este código deveria gerar CSVs em vez de .gpkg para ser mais rápido
detach("package:tidylog")
for (setor in set_censo$COD_SETOR) {
  # setor <- set_censo$COD_SETOR[2]
  print(setor)

  # Setor pertence a qual município e estado?
  cod_munic <- str_sub(setor, 1, 7)
  cod_uf    <- str_sub(cod_munic, 1, 2)
  uf <- ufs %>% filter(COD_UF == cod_uf) %>% select(SIGLA_UF) %>% pull()

  # Abrir dados CNEFE por estado, já considerando somente municípios de interesse;
  # só abrir se o arquivo cnefe do estado já não estiver aberto
  if (last_uf != uf) {
    # Limpar memória de processamentos anteriores
    if (exists('cnefe')) { rm(cnefe); gc() }

    cnefe <- sprintf('%s/%s_%s_short.csv', pasta_c_munic, cod_uf, uf)
    cnefe <- read_delim(cnefe, delim = ';', col_types = cols(.default = "c"))
    # Números de quadra e face precisam ser uma string de três caracteres para
    # juntar com shapefile
    cnefe <- cnefe %>% mutate(NUM_QUADRA = sprintf('%03d', as.numeric(.$NUM_QUADRA)),
                              NUM_FACE   = sprintf('%03d', as.numeric(.$NUM_FACE)))
    # Criar coluna CD_GEO, para associar com faces de quadra
    cnefe <- cnefe %>% mutate(CD_GEO = str_c(COD_SETOR, NUM_QUADRA, NUM_FACE, sep = ''),
                              .before = 1)
    # head(cnefe)

    # Abrir centróides dos setores censitários por estado
    centroides_set <- sprintf('%s/%s_centroides_setores.csv', pasta_set_cent_gpkg, cod_uf)
    centroides_set <- read_delim(centroides_set, delim = ';', col_types = "cdd")
    centroides_set <- centroides_set %>% rename(COD_SETOR = CD_SETOR)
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
    cnefe_setor <- cnefe %>% filter(COD_SETOR == setor)
    # Registrar número de casos para log
    qtd_linhas_cnefe <- nrow(cnefe_setor)

    # TODO: Se não há linhas do CNEFE, script deve pular todo o resto aqui e
    # ir direto para a gravação do log. Ex. setor <- '355030852000070'

    # Registrar quantidade de domicílios presentes no CNEFE
    cnefe_set_dom_part  <- cnefe_setor %>% filter(COD_ESPECIE == '1') %>% nrow()
    cnefe_set_dom_colet <- cnefe_setor %>% filter(COD_ESPECIE == '2') %>% nrow()

    # Se setor pertence a um shape de município que já esteja aberto, não precisa abrir de novo
    # if (exists('faces') && is.data.frame(get('faces')) && setor %in% faces$CD_SETOR)
    if (cod_munic != last_muni) {
      # Limpar memória de processamentos anteriores
      if (exists('faces_file')) { rm(faces_file); gc() }

      # Vamos abrir uma exceção para quando não houver arquivos de faces de quadra
      # para algum setor censitário
      faces_file <- sprintf('%s/%s/%s_v%s.gpkg', pasta_gpkg, cod_uf, cod_munic, ano)
      if (file.exists(faces_file)) {
        faces <- read_sf(faces_file)
      } else {
        # Quando arquivo não existe, vamos criar um sf dummy de forma que o
        # caso_1 seja desconsiderado
        faces <- data.frame(ID = 'X', CD_GEO = 'X', CD_SETOR = 'X', lat = 0, lon = 0)
        faces <- faces %>% st_as_sf(coords = c('lon', 'lat'), crs = 31983)
      }
    }

    # Isolar somente faces referentes ao setor censitário
    faces_set <- faces %>% filter(CD_SETOR == setor)
    # mapview(faces_set)

    # Puxar dados de latlon dos centróides das faces de quadra
    faces_set_cent <-
      st_centroid(faces_set) %>%
      # Há linhas  em que os campos de CD_QUADRA e CD_FACE estão vazios
      filter(!is.na(CD_QUADRA) & !is.na(CD_FACE)) %>%
      mutate(CD_GEO = str_c(CD_SETOR, CD_QUADRA, CD_FACE, sep = '')) %>%
      mutate(lat = st_coordinates(.)[,2],
             lon = st_coordinates(.)[,1]) %>%
      st_drop_geometry() %>%
      select(CD_GEO, lat, lon) %>%
      # Garantir que se arquivos de faces tiverem linhas com CD_GEO duplicadas
      # mas latlon diferentes, só o primeiro registro vai ficar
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
      caso_2 <- caso_2 %>% mutate(lat = as.double(LATITUDE),
                                  lon = as.double(LONGITUDE))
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
      cnefe_set_dom_part_c3  <- caso_3 %>% filter(COD_ESPECIE == '1') %>% nrow()
      cnefe_set_dom_colet_c3 <- caso_3 %>% filter(COD_ESPECIE == '2') %>% nrow()


      # Agregar centróides do setor
      caso_3_tmp <- caso_3 %>% left_join(centroides_set, by = 'COD_SETOR') %>% select(ID, lat, lon)

      # Calcular distância do ponto mais próximo, quando há pontos
      if (nrow(cnefe_matched) > 0) {
        cnefe_matched <- cnefe_matched %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326)
        # caso_3_tmp <- centroid_nearest_feature(caso_3_tmp, cnefe_matched %>% select(ID))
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
        caso_3_tmp <- centroid_nearest_feature(caso_3_tmp, faces_set)
        # mapview(caso_3_tmp)
        # mapview(faces_set)

        # Atualizar dataframe caso_3
        caso_3 <-
          caso_3_tmp %>%
          mutate(geo_method = 'centróide setor - dist faces') %>%
          left_join(caso_3, by = 'ID') %>%
          relocate(all_of(c('distance_origem', 'geo_method', 'geometry')), .after = -1)

        # Registrar distância calculada entre centróide e ponto/linha mais próximos
        # ATENÇÃO: há um subcaso desses caso_3 que é quando o setor censitário é
        # muito pequeno e não passam viários por ele. Nesses casos, a variável
        # dist_caso_3 vai ser NA (ver, por exemplo, COD_SETOR 355030802000019 em 2010)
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
    out_log <- data.frame(COD_SETOR    = setor,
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
setores_ok <- setores_ok %>% distinct() %>% arrange(COD_SETOR)
write_delim(setores_ok, out_log_file, delim = ';')
rm(setores_ok)


# ------------------------------------------------------------------------------
# Checar se todas as linhas do CNEFE estão com coordenadas
# ------------------------------------------------------------------------------

detach("package:tidylog")
for (cod_uf in ufs$COD_UF) {
  # cod_uf <- ufs$COD_UF[1]

  # Calcular quantidades de linhas do CNEFE originais por município
  uf <- ufs %>% filter(COD_UF == cod_uf) %>% select(SIGLA_UF) %>% pull()
  cnefe <- sprintf('%s/%s_%s_short.csv', pasta_c_munic, cod_uf, uf)
  cnefe <- read_delim(cnefe, delim = ';', col_types = cols(.default = "c"))

  # Calcular quantidades de linhas do CNEFE processadas por município
  setores_ok <- read_delim(out_log_file, delim = ';', col_types = 'ciiiidiiii')
  setores_ok <- setores_ok %>% filter(str_starts(COD_SETOR, cod_uf))
  # head(setores_ok)

  # Checagem: quantidade de linhas bate?
  if (sum(setores_ok$linhas_cnefe) == nrow(cnefe)) {
    print(sprintf('Checagem de linhas do CNEFE OK para UF: %s', cod_uf))
  } else {
    # Se não bate, onde está o problema?
    cnefe_short <- cnefe %>% group_by(COD_MUN) %>% tally() %>% ungroup() %>% rename(cnefe = n)
    setores_short <-
      setores_ok %>%
      mutate(COD_MUN = str_sub(COD_SETOR, 1, 7), .before = 1) %>%
      group_by(COD_MUN) %>%
      summarise(result = sum(linhas_cnefe)) %>%
      ungroup()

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
# cnefe_setores <- cnefe %>% filter(COD_MUN == test_code) %>% group_by(COD_SETOR) %>% tally() %>% ungroup() %>% rename(cnefe = n)
# setores_res   <- setores_ok %>% filter(COD_MUN == test_code) %>% group_by(COD_SETOR) %>% summarise(result = sum(linhas_cnefe)) %>% ungroup()
# left_join(cnefe_setores, setores_res, by = 'COD_SETOR') %>% filter(cnefe != result)
# left_join(cnefe_setores, setores_res, by = 'COD_SETOR') %>% filter(is.na(result))
#
#
# # Se algum município der diferença, checar por município:
# cnefe_short %>% filter(COD_MUN == test_code)
# setores_short %>% filter(COD_MUN == test_code)


# ------------------------------------------------------------------------------
# Resumos dos resultados
# ------------------------------------------------------------------------------

setores_ok <- read_delim(out_log_file, delim = ';', col_types = 'ciiiidiiii')
setores_ok <-
  setores_ok %>%
  mutate(COD_UF = str_sub(COD_SETOR, 1, 2),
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

no_brasil
# COD_BR linhas_cnefe p_centroide_face p_latlon_original p_centroide_setor
# <chr>           <int>            <dbl>             <dbl>             <dbl>
# 1 BR         46006369             90.7               9.3                 0

por_estado <-
  setores_ok %>%
  group_by(SIGLA_UF, COD_UF) %>%
  summarise(linhas_cnefe    = sum(linhas_cnefe),
            centroide_face  = sum(centroide_face),
            latlon_original = sum(latlon_original),
            centroide_setor = sum(centroide_setor),
            p_centroide_face  = round(centroide_face / linhas_cnefe  * 100, 1),
            p_latlon_original = round(latlon_original / linhas_cnefe * 100, 1),
            p_centroide_setor = round(centroide_setor / linhas_cnefe * 100, 1)) %>%
  ungroup() %>%
  select(-c(centroide_face, latlon_original, centroide_setor)) %>%
  arrange(SIGLA_UF)

tail(por_estado, 20)
# SIGLA_UF COD_UF linhas_cnefe p_centroide_face p_latlon_original p_centroide_setor
# <chr>     <chr>           <int>            <dbl>             <dbl>             <dbl>
#  1 AC       12           177995             89                11                   0
#  2 AL       27           637859             96.7               3.3                 0
#  3 AM       13          1122739             86.9              13.1                 0
#  4 AP       16           236137             91.4               8.6                 0
#  5 BA       29          2066002             94.4               5.6                 0
#  6 CE       23          1962238             33                67                   0 *
#  7 DF       53          1318887             94.9               5.1                 0
#  8 ES       32          1010394             96.9               3.1                 0
#  9 GO       52          2165815             93                 7                   0
# 10 MA       21          1236039             87.9              12.1                 0
# 11 MG       31          3078459             93.4               6.6                 0
# 12 MS       50           462591             94.9               5.1                 0
# 13 MT       51           569159             85.1              14.9                 0
# 14 PA       15          1130006             85.7              14.3                 0
# 15 PB       25           677231             90.4               9.6                 0
# 16 PE       26          1933689             86.7              13.3                 0
# 17 PI       22           532487             86.9              13.1                 0
# 18 PR       41          1770482             86.9              13.1                 0
# 19 RJ       33          6362550             96.5               3.5                 0
# 20 RN       24           818487             92.4               7.6                 0
# 15 RO       11           261856             85.1              14.9                 0
# 16 RS       43          2165970             89.5              10.5                 0
# 17 SC       42           765386             88.2              11.8                 0
# 18 SE       28           476261             95.1               4.9                 0
# 19 SP       35         12805786             96.3               3.7                 0
# 20 TO       17           261864             87.7              12.3                 0

# 24% dos setores censitários possuem pelo menos algum ponto para o qual foi usado o latlon original
# filter: removed 137,383 rows (76%), 44,203 rows remaining
setores_ok %>% filter(latlon_original > 0)

# 0% da base possui linhas do CNEFE que foram jogadas para o centróide do setor
# filter: removed 73,391 rows (58%), 52,740 rows remaining
filter: removed all rows (100%)


