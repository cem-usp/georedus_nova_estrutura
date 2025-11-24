# Seleciona, calcula e organiza indicadores para a plataforma GeoReDUS

library(tidyverse)
library(arrow)

# setwd('C:/Users/taian/OneDrive/Documents/georedus/02_UNIVERSO/2022')
# setwd('C:/Users/taina.bittencourt.FNP/georedus/dados/02_UNIVERSO/2022')

pasta_dados     <- './dados_tratados/Base_GtsRegionais/Arquivos_CENSO/02_UNIVERSO/2022'

# Abrir os dados organizados do censo
# arquivos <- list.files(
#   path = pasta_dados,
#   pattern = "\\.parquet$",
#   full.names = T)
# arquivos

basico <- read_parquet(sprintf("%s/01_basico.parquet", pasta_dados)) %>%
  mutate(
    dom_mor_mor_tot_med_mor = V0005 # vem do básico
  )

# Calcular indicadores dos domicilios
domicilios <- read_parquet(sprintf("%s/02_domicilio.parquet", pasta_dados)) %>%
  replace(is.na(.), 0) %>%
  mutate(
    V00001_V00002 = V00001 + V00002,
    
    dom_bas_dom_tot_dom = V00001 + V00002 + V00003,
    dom_bas_dom_tot_dpp = V00001,
    dom_bas_dom_tot_imp = V00002,
    dom_bas_mor_sex_dpp_fem = V00014,
    dom_bas_mor_sex_dpp_mas = V00011,
    dom_bas_mor_tot_dom = V00005 + V00006 + V00007,
    dom_bas_mor_tot_dpp = V00005,
    dom_mor_dom_tot_6mor = V00022 + V00023 + V00024 + V00025 + V00026,
    dom_mor_dom_tot_apt = V00049,
    dom_mor_dom_tot_cas = V00047 + V00048,
    dom_mor_mor_sex_apt_fem = V00507,
    dom_mor_mor_sex_apt_mas = V00504,
    dom_mor_mor_sex_cas_fem = V00505 + V00506,
    dom_mor_mor_sex_cas_mas = V00502 + V00503,
    dom_mor_mor_tot_apt = V00086,
    dom_mor_mor_tot_cas = V00084 + V00085,
    # dom_mor_mor_tot_med_mor = V0005 # vem do básico
  ) %>%
  select(contains(c("cd","V00001_V00002", "dom_bas_dom_tot_dom", "V00001", "V00002", "V00003", "V00004")))

verific <- basico %>%
  # filter(cd_mun == '1721000') %>%
  left_join(domicilios, by="cd_setor") %>%
  mutate(
    diff_V0007__V00001_V00002 = V0007 - V00001_V00002,
    perc_diff_V0007__V00001_V00002 = (V0007 - V00001_V00002) * 100 / V0007,
    diff_V00001__V00004 = V00001 - V00004,
  )


# Calcular indicadores da população
pessoas <- read_parquet(sprintf("%s/03_pessoas.parquet", pasta_dados)) %>%
  replace(is.na(.), 0) %>%
  mutate(
    pop_bas_mor_cor_60_mais_ama = V01389,
    pop_bas_mor_cor_60_mais_bra = V01387,
    pop_bas_mor_cor_60_mais_ind = V01391,
    pop_bas_mor_cor_60_mais_neg = V01388 + V01390,
    pop_bas_mor_cor_ama = V01319,
    pop_bas_mor_cor_bra = V01317,
    pop_bas_mor_cor_ind = V01321,
    pop_bas_mor_cor_neg = V01318 + V01320,
    pop_bas_mor_cor_res_ama = V01334,
    pop_bas_mor_cor_res_bra = V01332,
    pop_bas_mor_cor_res_ind = V01336,
    pop_bas_mor_cor_res_neg = V01333 + V01335,
    pop_bas_mor_cor_sex_ama_fem = V01331,
    pop_bas_mor_cor_sex_ama_mas = V01326,
    pop_bas_mor_cor_sex_bra_fem = V01327,
    pop_bas_mor_cor_sex_bra_mas = V01322,
    pop_bas_mor_cor_sex_ind_mas = V01323 + V01325,
    pop_bas_mor_cor_sex_neg_fem = V01329,
    pop_bas_mor_cor_sex_neg_mas = V01324,
    pop_bas_mor_cor_sex_res_ama_fem = V01342,
    pop_bas_mor_cor_sex_res_ama_mas = V01341,
    pop_bas_mor_cor_sex_res_bra_fem = V01338,
    pop_bas_mor_cor_sex_res_bra_mas = V01337,
    pop_bas_mor_cor_sex_res_ind_fem = V01346,
    pop_bas_mor_cor_sex_res_ind_mas = V01345,
    pop_bas_mor_cor_sex_res_neg_fem = V01340 + V01344,
    pop_bas_mor_cor_sex_res_neg_mas = V01339 + V01343,
    pop_bas_mor_sex_0_4_fem = V01020,
    pop_bas_mor_sex_0_4_mas = V01009,
    pop_bas_mor_sex_10_14_fem = V01022,
    pop_bas_mor_sex_10_14_mas = V01011,
    pop_bas_mor_sex_15_19_fem = V01023,
    pop_bas_mor_sex_15_19_mas = V01012,
    pop_bas_mor_sex_20_59_fem = V01024 + V01025 + V01026 + V01027 + V01028,
    pop_bas_mor_sex_20_59_mas = V01013 + V01014 + V01015 + V01016 + V01017,
    pop_bas_mor_sex_5_9_fem = V01021,
    pop_bas_mor_sex_5_9_mas = V01010,
    pop_bas_mor_sex_60_mais_fem = V01029 + V01030,
    pop_bas_mor_sex_60_mais_mas = V01018 + V01019,
    pop_bas_mor_sex_fem = V01008,
    pop_bas_mor_sex_mas = V01007,
    pop_bas_mor_sex_res_fem = V01063,
    pop_bas_mor_sex_res_mas = V01062,
    pop_bas_mor_tot_0_4 = V01031,
    pop_bas_mor_tot_10_14 = V01033,
    pop_bas_mor_tot_15_19 = V01034,
    pop_bas_mor_tot_20_59 = V01035 + V01036 + V01037 + V01038 + V01039,
    pop_bas_mor_tot_5_9 = V01032,
    pop_bas_mor_tot_60_mais = V01040 + V01041,
    pop_bas_mor_tot_pes = V01006,
    pop_bas_mor_tot_res = V01042
  ) %>%
  select(contains(c("cd","pop")))

# Calcular indicadores de serviços
servicos <- read_parquet(sprintf("%s/02_domicilio.parquet", pasta_dados)) %>%
  replace(is.na(.), 0) %>%
  mutate(
    ser_agu_dom_tot_dom = V00001 - V00111,
    ser_agu_mor_sex_fem = V00014 - V00532,
    ser_agu_mor_sex_mas = V00011 - V00524,
    ser_agu_mor_tot_dom = V00005 - V00508,
    ser_esg_dom_tot_dom = V00001 - V00309,
    ser_esg_mor_sex_fem = V00001 - V00604,
    ser_esg_mor_sex_mas = V00001 - V00596,
    ser_esg_mor_tot_dom = V00001 - V00580,
    ser_lix_dom_tot_dom = V00001 - (V00397 + V00398),
    ser_lix_mor_sex_fem = V00001 - (V00630 + V00631),
    ser_lix_mor_sex_mas = V00001 - (V00624 +V00625),
    ser_lix_mor_tot_dom = V00001 - (V00612 + V00613)
  ) %>%
  select(contains(c("cd","ser")))

basico %>%
  left_join(domicilios, by="cd_setor") %>%
  left_join(pessoas, by="cd_setor") %>%
  left_join(servicos, by="cd_setor") %>%
  write_csv(sprintf("%s/censo_2022_abs.csv", pasta_dados))

