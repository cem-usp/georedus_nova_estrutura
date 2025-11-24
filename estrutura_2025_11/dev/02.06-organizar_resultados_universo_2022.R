# Seleciona, calcula e organiza indicadores para a plataforma GeoReDUS

library(tidyverse)
library(arrow)

# setwd('C:/Users/taian/OneDrive/Documents/georedus/02_UNIVERSO/2022')
# setwd('C:/Users/taina.bittencourt.FNP/georedus/dados/02_UNIVERSO/2022')

pasta_dados     <- './dados_tratados/Base_GtsRegionais/Arquivos_CENSO/02_UNIVERSO/2022'

# Abrir os dados organizados do censo
arquivos <- list.files(
  path = pasta_dados,
  pattern = "\\.parquet$",
  full.names = T)
# arquivos

# Calcular indicadores dos domicilios
domicilios <- read_parquet(sprintf("%s/02_domicilio.parquet", pasta_dados)) %>%
  replace(is.na(.), 0) %>%
  mutate(dom_mor_dom_tot_6mor = V00022 + V00023 + V00024 + V00025 + V00026,
         dom_bas_dom_tot_imp = V00002,
         dom_bas_dom_tot_dpp = V00001,
         dom_bas_dom_tot_dom = V00001 + V00059 + V00060 + V00061 + V00062 + V00063 + V00064 + V00065 + V00066 + V00067 + V00068 + V00069,
         ser_agu_dom_tot_dom = V00111,
         ser_agu_mor_cor_bra = V00143,
         ser_agu_mor_cor_neg = V00144 + V00146,
         ser_agu_mor_cor_ama = V00145,
         ser_agu_mor_cor_ind = V00147,
         ser_agu_mor_sex_mas = V00524,
         ser_agu_mor_sex_fem = V00532,
         ser_agu_mor_tot_dom = V00508,
         ser_lix_dom_tot_dom = V00397,
         ser_lix_mor_cor_bra = V00421,
         ser_lix_mor_cor_neg = V00422 + V00424,
         ser_lix_mor_cor_ama = V00423,
         ser_lix_mor_cor_ind = V00425,
         ser_lix_mor_sex_mas = V00624,
         ser_lix_mor_sex_fem = V00630,
         ser_lix_mor_tot_dom = V00612,
         ser_esg_dom_tot_dom = V00316,
         ser_esg_dom_cor_bra = V00376,
         ser_esg_dom_cor_neg = V00377 + V00379,
         ser_esg_dom_cor_ama = V00378,
         ser_esg_dom_cor_ind = V00380,
         ser_esg_mor_sex_mas = V00603,
         ser_esg_mor_sex_fem = V00611,
         ser_esg_mor_tot_dom = V00587,
         dom_mor_dom_tot_apt = V00049,
         dom_mor_dom_tot_cas = V00047) %>%
  select(contains(c("cd","dom","mor","bas","ren")))

# Calcular indicadores da população
pessoas <- read_parquet(sprintf("%s/03_pessoas.parquet", pasta_dados)) %>%
  replace(is.na(.), 0) %>%
  mutate(pop_bas_mor_tot_0_4 = V01031,
         pop_bas_mor_sex_0_4_mas = V01009,
         pop_bas_mor_sex_0_4_fem = V01020,
         pop_bas_mor_tot_10_14 = V01033,
         pop_bas_mor_sex_10_14_mas = V01011,
         pop_bas_mor_sex_10_14_fem = V01022,
         pop_bas_mor_tot_15_19 = V01034,
         pop_bas_mor_sex_15_19_mas = V01012,
         pop_bas_mor_sex_15_19_fem = V01023,
         pop_bas_mor_tot_20_59 = V01035 + V01036 + V01037 + V01038 + V01039,
         pop_bas_mor_sex_20_59_mas = V01013 + V01014 + V01015 + V01016 + V01017,
         pop_bas_mor_sex_20_59_fem = V01024 + V01025 + V01026 + V01027 + V01028,
         pop_bas_mor_tot_5_9 = V01032,
         pop_bas_mor_sex_5_9_mas = V01010,
         pop_bas_mor_sex_5_9_fem = V01021,
         pop_bas_mor_tot_60_mais = V01040 + V01041,
         pop_bas_mor_cor_60_mais_bra = V01387,
         pop_bas_mor_cor_60_mais_ama = V01389,
         pop_bas_mor_cor_60_mais_ind = V01391,
         pop_bas_mor_cor_60_mais_neg = V01388 + V01390,
         pop_bas_mor_sex_60_mais_mas = V01018 + V01019,
         pop_bas_mor_sex_60_mais_fem = V01029 + V01030,
         pop_bas_mor_cor_bra = V01317,
         pop_bas_mor_cor_ama = V01319,
         pop_bas_mor_cor_ind = V01321,
         pop_bas_mor_cor_neg = V01318 + V01320,
         pop_bas_mor_cor_sex_bra_mas = V01322,
         pop_bas_mor_cor_sex_neg_mas = V01323 + V01325,
         pop_bas_mor_cor_sex_ama_mas = V01324,
         pop_bas_mor_cor_sex_ind_mas = V01326,
         pop_bas_mor_cor_sex_bra_fem = V01327,
         pop_bas_mor_cor_sex_neg_fem = V01328 + V01330,
         pop_bas_mor_cor_sex_ama_fem = V01329,
         pop_bas_mor_cor_sex_ind_mas = V01331,
         pop_bas_mor_cor_res_bra = V01332,
         pop_bas_mor_cor_res_neg = V01333 + V01335,
         pop_bas_mor_cor_res_ama = V01334,
         pop_bas_mor_cor_res_ind = V01336,
         pop_bas_mor_cor_sex_res_bra_mas = V01337,
         pop_bas_mor_cor_sex_res_bra_fem = V01338,
         pop_bas_mor_cor_sex_res_neg_mas = V01339 + V01343,
         pop_bas_mor_cor_sex_res_neg_fem = V01340 + V01344,
         pop_bas_mor_cor_sex_res_ama_mas = V01341,
         pop_bas_mor_cor_sex_res_ama_fem = V01342,
         pop_bas_mor_cor_sex_res_ind_mas = V01345,
         pop_bas_mor_cor_sex_res_ind_fem = V01346) %>%
  select(contains(c("cd","pop")))

domicilios %>%
  left_join(pessoas,by="cd_setor") %>%
  write_csv(sprintf("%s/censo2022.csv", pasta_dados))

