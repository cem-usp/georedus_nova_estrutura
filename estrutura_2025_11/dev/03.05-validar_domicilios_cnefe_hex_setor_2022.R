# Valida domicílios do CNEFE a serem utilizados: são os que estão associados
# geograficamente a um hexágono que esteja associado ao mesmo setor censitário
# original do domicílio. Gera um arquivo de log para registrar as exclusões

library('tidyverse')
library('tidylog')
library('sf')
library('arrow')

# Definir ano do Censo IBGE
ano <- '2022'

# Estrutura de pastas de dados finalizados por etapa
pasta_dados      <- "/home/livre/Desktop/Base_GtsRegionais/GitLab/georedus/Dados"
pasta_cnefe_pub  <- sprintf('%s/01_CNEFE_GEO/%s', pasta_dados, ano)
pasta_cnefe_univ <- sprintf('%s/03_CNEFE_UNIVERSO/%s', pasta_dados, ano)
dir.create(pasta_cnefe_univ, recursive = TRUE, showWarnings = FALSE)

# Estrutura de pastas de dados temporários
pasta_tmp           <- sprintf("%s/00_TMP_APAGAR/03_TMP_CNEFE_INT", pasta_dados)
pasta_tmp_cnefe_hex <- sprintf("%s/05_CNEFE_HEX_%s", pasta_tmp, ano)
pasta_tmp_hex_setor <- sprintf("%s/01_HEX_SETOR", pasta_tmp_cnefe_hex)
pasta_tmp_hex_cnefe <- sprintf("%s/02_HEX_CNEFE", pasta_tmp_cnefe_hex)
pasta_tmp_descartes <- sprintf("%s/03_DESCARTADOS", pasta_tmp_cnefe_hex)
pasta_tmp_cnefe_ok  <- sprintf("%s/06_CNEFE_URBANOS_%s", pasta_tmp, ano)
dir.create(pasta_tmp_cnefe_ok, recursive = TRUE, showWarnings = FALSE)
dir.create(pasta_tmp_descartes, recursive = TRUE, showWarnings = FALSE)


# Definir arquivo de log de saída
out_log_file1 <- sprintf('%s/log_cnefe_setor_hexagono_urbanos_%s.csv', pasta_cnefe_univ, ano)
out_log_file2 <- sprintf('%s/log_cnefe_diferente_shape_setor_%s.csv', pasta_cnefe_univ, ano)


# ------------------------------------------------------------------------------
# Validar associação dos domicílios CNEFE com setores censitários e hexágonos
# ------------------------------------------------------------------------------

# Puxar todos os domicílios do CNEFE por UF
cnefe_files <- list.files(pasta_cnefe_pub, pattern = '\\.parquet$', recursive = FALSE, full.names = TRUE)

# Validar relação domicílios CNEFE > hexágonos urbanos >
for (c_file in cnefe_files) {
  # c_file <- cnefe_files[1]
  print(c_file)

  uf <- str_extract(c_file, sprintf('[0-9]{2}_CNEFE_%s.parquet', ano)) %>% str_sub(1, 2)

  # Continuar somente se UF ainda não tiver sido processada
  if (file.exists(out_log_file1)) {
    this <- read_delim(out_log_file1, delim = ';', col_types = cols(.default = "c"))
    if (uf %in% this$uf) {
      rm(this)
      next
    } else {
      rm(this)
    }
  }

  # Abrir associações geoespaciais. A lógica é:
  # 1. Linha do CNEFE foi associada a um hexágono urbano? Se não foi, descartar;
  # 2. Se sim, o código de setor censitário (CD_SETOR) presente nela é o mesmo
  # existente no hexágono? Se sim, tudo ok;
  # 3. Se não é mas a atribuição dela tenha sido feita por meio dos centroides
  # de face de quadra, há uma divergência entre as bases do IBGE. Especificamente,
  # alguns logradouros estão marcados com o CD_SETOR de um setor mas estão fora
  # dele quando considerados os shapefiles dos setores censitários. Nesses casos,
  # vamos considerá-los como válidos, mas o seu CD_SETOR será considerado o
  # que veio da base do CNEFE, pois é este número que bate com o dos resultados
  # do universo.

  # Associação hexágonos urbanos - setores censitários. Alguns setores são
  # associados a mais de um hexágono, seja por algum erro de geometria (ex.
  # 150680705000285P), seja porque são geometrias curvas ou ilhas que passam
  # mais de uma vez no mesmo hexágono (ex 291360645000024P)
  hex_setor_pattern <- sprintf('%s_intersect_hex_setor.csv$', uf)
  hex_setor <- list.files(pasta_tmp_hex_setor, hex_setor_pattern, recursive = FALSE, full.names = TRUE)
  hex_setor <- read_delim(hex_setor, delim = ';', col_types = 'cc') %>% distinct()
  # hex_setor %>% group_by(h3_address, CD_SETOR) %>% tally() %>% filter(n > 1)
  # head(hex_setor)

  # Associação linhas cnefe - hexágonos urbanos
  hex_cnefe_pattern <- sprintf('%s_intersect_hex_cnefe.csv$', uf)
  hex_cnefe <- list.files(pasta_tmp_hex_cnefe, hex_cnefe_pattern, recursive = FALSE, full.names = TRUE)
  hex_cnefe <- read_delim(hex_cnefe, delim = ';', col_types = 'cc') %>% distinct()
  # head(hex_cnefe)
  rm(hex_setor_pattern, hex_cnefe_pattern)


  # Somente domicílios do CNEFE - demais infos podem ser acessadas depois
  cnefe_uf <- open_dataset(c_file)
  cnefe_uf <-
    cnefe_uf %>%
    filter(COD_ESPECIE %in% c('1', '2')) %>%
    select(id_geral, CD_GEO, geo_method) %>%
    collect()

  # Declarar totais para log
  total_cnefe_uf <- nrow(cnefe_uf)

  # Quais domicílios do cnefe foram associados a hexágonos urbanos?
  cnefe_assoc_hex <-
    cnefe_uf %>%
    left_join(hex_cnefe, by = 'id_geral') %>%
    filter(!is.na(h3_address)) %>%
    mutate(CD_SETOR = str_sub(CD_GEO, 1, 16), .after = 'id_geral') %>%
    select(-CD_GEO)

  # Quais não foram?
  cnefe_nassoc_hex <- cnefe_uf %>% filter(!id_geral %in% cnefe_assoc_hex$id_geral)

  # Checagem:
  # nrow(cnefe_uf) == nrow(cnefe_assoc_hex) + nrow(cnefe_nassoc_hex)
  rm(cnefe_uf)

  # Para ser considerado válido, o domicílio do CNEFE precisa ser sido associado
  # a um hexágono urbano que esteja relacionado (faça parte ou intersecione) a
  # seu setor censitário de origem (constante na base original do CNEFE)
  cnefe_valido <-
    cnefe_assoc_hex %>%
    left_join(hex_setor, by = 'h3_address') %>%
    filter(CD_SETOR.x == CD_SETOR.y) %>%
    rename(CD_SETOR = CD_SETOR.y) %>%
    select(-CD_SETOR.x)

  # Não válidos são, inicialmente, o restante dos que haviam sido associados
  cnefe_nao_valido <- cnefe_assoc_hex %>% filter(!id_geral %in% cnefe_valido$id_geral)

  # Checagem:
  # nrow(cnefe_assoc_hex) == nrow(cnefe_valido) + nrow(cnefe_nao_valido)

  # # Checagem: exportar domicílios não validados para avaliar
  # cnefe_uf_check <- open_dataset(c_file)
  # cnefe_uf_check <-
  #   cnefe_uf_check %>%
  #   filter(COD_ESPECIE %in% c(1, 2) & id_geral %in% cnefe_nao_valido$id_geral) %>%
  #   select(id_geral, CD_GEOCODI, SITUACAO, distance_origem, geo_method, lat, lon) %>%
  #   collect()
  #
  # cnefe_uf_check <- cnefe_uf_check %>% st_as_sf(coords = c('lon', 'lat'), crs = 4326)
  # check_file <- sprintf('%s/%s_cnefe_nao_validos.gpkg', pasta_tmp_cnefe_ok, uf)
  # st_write(cnefe_uf_check, check_file, driver = 'GPKG', append = FALSE)

  # Repescagem: domicílios que possuem geo_method == 'centroides quadras' e foram
  # associados aos hexágonos urbanos estão ok. O que está acontecendo é que as
  # bases do IBGE de (a) face de logradouro e (b) setores censitários estão
  # divergindo com relação à extensão do território do setor. Especificamente,
  # alguns logradouros possuem um código de setor (CD_GEOCODI) que não bate com
  # o existente no shapefile dos setores censitários.
  cnefe_nao_valido %>% group_by(geo_method) %>% tally()

  # Incluir domicílios que possuem geo_method == 'centroides quadras' como
  # válidos. Neste caso, há uma discrepância entre o local desses pontos e os
  # limites do shape do setor censitário. Vamos considerar o CD_GEOCODI original
  # do CNEFE como válido, pois é ele que bate com os resultados do universo
  repescagem <- cnefe_nao_valido %>% filter(geo_method == 'centroides quadras')

  # Registrar casos no log2
  if (file.exists(out_log_file2)) {
    write_delim(repescagem %>% select(id_geral), out_log_file2, delim = ';', append = TRUE)
  } else {
    write_delim(repescagem %>% select(id_geral), out_log_file2, delim = ';', append = FALSE)
  }


  # Atualizar domicílios válidos para incluir a repescagem
  cnefe_valido <- cnefe_valido %>% rbind(repescagem) %>% arrange(id_geral)

  # Preparar para exportar resultados válidos
  cnefe_valido <- cnefe_valido %>% select(id_geral, CD_SETOR, h3_address)

  out_file <- sprintf('%s/%s_cnefe_setor_hexagono_urbanos.csv',pasta_tmp_cnefe_hex, uf)
  write_delim(cnefe_valido, out_file, delim = ';', )


  # Preparar exportação dos cnefe_não_válidos
  cnefe_uf <- open_dataset(c_file)
  cnefe_uf <-
    cnefe_uf %>%
    filter(id_geral %in% cnefe_nao_valido$id_geral | id_geral %in% cnefe_valido$id_geral) %>%
    select(id_geral, lat, lon) %>%
    collect()

  cnefe_nao_valido <-
    cnefe_nao_valido %>%
    filter(geo_method != 'centroides quadras') %>%
    left_join(cnefe_uf, by = 'id_geral') %>%
    st_as_sf(coords = c('lon', 'lat'), crs = 4326)

  # Checagem:
  # nrow(cnefe_assoc_hex) == nrow(cnefe_valido) + nrow(cnefe_nao_valido)
  out_file2 <- sprintf('%s/%s_cnefe_descartados.gpkg',pasta_tmp_descartes, uf)
  st_write(cnefe_nao_valido, out_file2, driver = 'GPKG', append = FALSE)


  # cnefe_valido <-
  #   cnefe_valido %>%
  #   left_join(cnefe_uf, by = 'id_geral') %>%
  #   st_as_sf(coords = c('lon', 'lat'), crs = 4326)
  #
  # out_file3 <- sprintf('%s/%s_cnefe_ok.gpkg',pasta_tmp_descartes, uf)
  # st_write(cnefe_valido, out_file3, driver = 'GPKG', append = FALSE)


  # Registrar resultados do processamento em log
  out_log <-
    data.frame(uf = uf,
               dom_cnefe_total = total_cnefe_uf,
               dom_nao_urbanos = nrow(cnefe_nassoc_hex),
               dom_hex_set_validos   = nrow(cnefe_valido),
               dom_hex_set_invalidos = nrow(cnefe_nao_valido))

  # Gravar log na pasta de dados consolidados
  if (file.exists(out_log_file1)) {
    write_delim(out_log, out_log_file1, delim = ';', append = TRUE)
  } else {
    write_delim(out_log, out_log_file1, delim = ';', append = FALSE)
  }

  # LImpar ambiente
  rm(uf, hex_setor, hex_cnefe, total_cnefe_uf, cnefe_assoc_hex, cnefe_nassoc_hex,
     cnefe_valido, cnefe_nao_valido, repescagem, cnefe_uf, out_file, out_file2,
     out_file3, out_log)
  gc(T)

}


# ------------------------------------------------------------------------------
# Juntar resultados de todos os estados em parquet
# ------------------------------------------------------------------------------

# Somente domicílios do CNEFE com associação a setor-hexágono
cnefe_set_hex <- list.files(pasta_tmp_cnefe_hex, pattern = '\\.csv$', recursive = FALSE, full.names = TRUE)
cnefe_set_hex <- cnefe_set_hex %>% map_df(read_delim, delim = ';', col_types = 'ccc')
head(cnefe_set_hex)

# Gravar resultados
out_file <- sprintf('%s/cnefe_setor_hexagono_urbanos_desagrupados_%s.parquet', pasta_tmp_cnefe_ok, ano)
write_parquet(cnefe_set_hex, out_file)
gc(T)


# ------------------------------------------------------------------------------
# Agrupar resultados por setor-hexágono
# ------------------------------------------------------------------------------

dom_validos_set_hex <-
  cnefe_set_hex %>%
  group_by(CD_SETOR, h3_address) %>%
  summarise(dom_urbanos_validos = n())

# sum(dom_validos_set_hex$dom_urbanos_validos) + nrow(descartados) == nrow(cnefe_uf)

# Gravar resultados
out_file <- sprintf('%s/cnefe_setor_hexagono_urbanos_agrupados_%s.parquet', pasta_tmp_cnefe_ok, ano)
write_parquet(dom_validos_set_hex, out_file)
