# Seleciona, calcula e organiza indicadores para a plataforma GeoReDUS

library(tidyverse)
library(arrow)
library(dplyr)

pasta_dados     <- './dados_tratados/Base_GtsRegionais/Arquivos_CENSO/02_UNIVERSO/2022'

safe_div <- function(num, den) {
  ifelse(is.na(den) | den == 0, 0, num / den)
}

basico <- read_parquet(sprintf("%s/01_basico.parquet", pasta_dados)) %>%
  mutate(
    dom_mor_mor_tot_med_mor = V0005 # vem do básico
  ) %>%
  mutate(
    dom_mor_mor_tot_med_mor_pct = safe_div(dom_mor_mor_tot_med_mor, 1),
  )

# Calcular indicadores dos domicilios
domicilios <- read_parquet(sprintf("%s/02_domicilio.parquet", pasta_dados)) %>%
  replace(is.na(.), 0) %>%
  mutate(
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
  ) %>%
  mutate(
    dom_bas_dom_tot_dom_pct = safe_div(dom_bas_dom_tot_dom, 1),
    dom_bas_dom_tot_dpp_pct = safe_div(dom_bas_dom_tot_dpp, (V00001 + V00002 + V00003)),
    dom_bas_dom_tot_imp_pct = safe_div(dom_bas_dom_tot_imp, (V00001 + V00002 + V00003)),
    dom_bas_mor_sex_dpp_fem_pct = safe_div(dom_bas_mor_sex_dpp_fem, (V00005)),
    dom_bas_mor_sex_dpp_mas_pct = safe_div(dom_bas_mor_sex_dpp_mas, (V00005)),
    dom_bas_mor_tot_dom_pct = safe_div(dom_bas_mor_tot_dom, 1),
    dom_bas_mor_tot_dpp_pct = safe_div(dom_bas_mor_tot_dpp, (V00005 + V00006 + V00007)),
    dom_mor_dom_tot_6mor_pct = safe_div(dom_mor_dom_tot_6mor, (V00001)),
    dom_mor_dom_tot_apt_pct = safe_div(dom_mor_dom_tot_apt, (V00001)),
    dom_mor_dom_tot_cas_pct = safe_div(dom_mor_dom_tot_cas, (V00001)),
    dom_mor_mor_sex_apt_fem_pct = safe_div(dom_mor_mor_sex_apt_fem, (V00014)),
    dom_mor_mor_sex_apt_mas_pct = safe_div(dom_mor_mor_sex_apt_mas, (V00011)),
    dom_mor_mor_sex_cas_fem_pct = safe_div(dom_mor_mor_sex_cas_fem, (V00014)),
    dom_mor_mor_sex_cas_mas_pct = safe_div(dom_mor_mor_sex_cas_mas, (V00011)),
    dom_mor_mor_tot_apt_pct = safe_div(dom_mor_mor_tot_apt, (V00005)),
    dom_mor_mor_tot_cas_pct = safe_div(dom_mor_mor_tot_cas, (V00005)),
  ) %>%
  select(matches("^(cd|dom)"))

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
  mutate(
    pop_bas_mor_cor_ama_pct = safe_div(pop_bas_mor_cor_ama, (V01006)),
    pop_bas_mor_cor_bra_pct = safe_div(pop_bas_mor_cor_bra, (V01006)),
    pop_bas_mor_cor_ind_pct = safe_div(pop_bas_mor_cor_ind, (V01006)),
    pop_bas_mor_cor_neg_pct = safe_div(pop_bas_mor_cor_neg, (V01006)),
    pop_bas_mor_cor_res_ama_pct = safe_div(pop_bas_mor_cor_res_ama, (V01042)),
    pop_bas_mor_cor_res_bra_pct = safe_div(pop_bas_mor_cor_res_bra, (V01042)),
    pop_bas_mor_cor_res_ind_pct = safe_div(pop_bas_mor_cor_res_ind, (V01042)),
    pop_bas_mor_cor_res_neg_pct = safe_div(pop_bas_mor_cor_res_neg, (V01042)),
    pop_bas_mor_cor_sex_ama_fem_pct = safe_div(pop_bas_mor_cor_sex_ama_fem, (V01006)),
    pop_bas_mor_cor_sex_ama_mas_pct = safe_div(pop_bas_mor_cor_sex_ama_mas, (V01006)),
    pop_bas_mor_cor_sex_bra_fem_pct = safe_div(pop_bas_mor_cor_sex_bra_fem, (V01006)),
    pop_bas_mor_cor_sex_bra_mas_pct = safe_div(pop_bas_mor_cor_sex_bra_mas, (V01006)),
    pop_bas_mor_cor_sex_ind_mas_pct = safe_div(pop_bas_mor_cor_sex_ind_mas, (V01006)),
    pop_bas_mor_cor_sex_neg_fem_pct = safe_div(pop_bas_mor_cor_sex_neg_fem, (V01006)),
    pop_bas_mor_cor_sex_neg_mas_pct = safe_div(pop_bas_mor_cor_sex_neg_mas, (V01006)),
    pop_bas_mor_cor_sex_res_ama_fem_pct = safe_div(pop_bas_mor_cor_sex_res_ama_fem, (V01042)),
    pop_bas_mor_cor_sex_res_ama_mas_pct = safe_div(pop_bas_mor_cor_sex_res_ama_mas, (V01042)),
    pop_bas_mor_cor_sex_res_bra_fem_pct = safe_div(pop_bas_mor_cor_sex_res_bra_fem, (V01042)),
    pop_bas_mor_cor_sex_res_bra_mas_pct = safe_div(pop_bas_mor_cor_sex_res_bra_mas, (V01042)),
    pop_bas_mor_cor_sex_res_ind_fem_pct = safe_div(pop_bas_mor_cor_sex_res_ind_fem, (V01042)),
    pop_bas_mor_cor_sex_res_ind_mas_pct = safe_div(pop_bas_mor_cor_sex_res_ind_mas, (V01042)),
    pop_bas_mor_cor_sex_res_neg_fem_pct = safe_div(pop_bas_mor_cor_sex_res_neg_fem, (V01042)),
    pop_bas_mor_cor_sex_res_neg_mas_pct = safe_div(pop_bas_mor_cor_sex_res_neg_mas, (V01042)),
    pop_bas_mor_sex_0_4_fem_pct = safe_div(pop_bas_mor_sex_0_4_fem, (V01006)),
    pop_bas_mor_sex_0_4_mas_pct = safe_div(pop_bas_mor_sex_0_4_mas, (V01006)),
    pop_bas_mor_sex_10_14_fem_pct = safe_div(pop_bas_mor_sex_10_14_fem, (V01006)),
    pop_bas_mor_sex_10_14_mas_pct = safe_div(pop_bas_mor_sex_10_14_mas, (V01006)),
    pop_bas_mor_sex_15_19_fem_pct = safe_div(pop_bas_mor_sex_15_19_fem, (V01006)),
    pop_bas_mor_sex_15_19_mas_pct = safe_div(pop_bas_mor_sex_15_19_mas, (V01006)),
    pop_bas_mor_sex_20_59_fem_pct = safe_div(pop_bas_mor_sex_20_59_fem, (V01006)),
    pop_bas_mor_sex_20_59_mas_pct = safe_div(pop_bas_mor_sex_20_59_mas, (V01006)),
    pop_bas_mor_sex_5_9_fem_pct = safe_div(pop_bas_mor_sex_5_9_fem, (V01006)),
    pop_bas_mor_sex_5_9_mas_pct = safe_div(pop_bas_mor_sex_5_9_mas, (V01006)),
    pop_bas_mor_sex_60_mais_fem_pct = safe_div(pop_bas_mor_sex_60_mais_fem, (V01006)),
    pop_bas_mor_sex_60_mais_mas_pct = safe_div(pop_bas_mor_sex_60_mais_mas, (V01006)),
    pop_bas_mor_sex_fem_pct = safe_div(pop_bas_mor_sex_fem, (V01006)),
    pop_bas_mor_sex_mas_pct = safe_div(pop_bas_mor_sex_mas, (V01006)),
    pop_bas_mor_sex_res_fem_pct = safe_div(pop_bas_mor_sex_res_fem, (V01042)),
    pop_bas_mor_sex_res_mas_pct = safe_div(pop_bas_mor_sex_res_mas, (V01042)),
    pop_bas_mor_tot_0_4_pct = safe_div(pop_bas_mor_tot_0_4, (V01006)),
    pop_bas_mor_tot_10_14_pct = safe_div(pop_bas_mor_tot_10_14, (V01006)),
    pop_bas_mor_tot_15_19_pct = safe_div(pop_bas_mor_tot_15_19, (V01006)),
    pop_bas_mor_tot_20_59_pct = safe_div(pop_bas_mor_tot_20_59, (V01006)),
    pop_bas_mor_tot_5_9_pct = safe_div(pop_bas_mor_tot_5_9, (V01006)),
    pop_bas_mor_tot_60_mais_pct = safe_div(pop_bas_mor_tot_60_mais, (V01006)),
    pop_bas_mor_tot_pes_pct = safe_div(pop_bas_mor_tot_pes, (1)),
    pop_bas_mor_tot_res_pct = safe_div(pop_bas_mor_tot_res, (1)),
  ) %>%
  select(matches("^(cd|pop)"))

# Calcular indicadores de serviços
servicos <- read_parquet(sprintf("%s/02_domicilio.parquet", pasta_dados)) %>%
  replace(is.na(.), 0) %>%
  mutate(
    ser_agu_dom_tot_dom = V00001 - V00111,
    ser_agu_mor_sex_fem = V00014 - V00532,
    ser_agu_mor_sex_mas = V00011 - V00524,
    ser_agu_mor_tot_dom = V00005 - V00508,
    ser_esg_dom_tot_dom = V00001 - V00309,
    ser_esg_mor_sex_fem = V00014 - V00604,
    ser_esg_mor_sex_mas = V00011 - V00596,
    ser_esg_mor_tot_dom = V00005 - V00580,
    ser_lix_dom_tot_dom = V00001 - (V00397 + V00398),
    ser_lix_mor_sex_fem = V00014 - (V00630 + V00631),
    ser_lix_mor_sex_mas = V00011 - (V00624 + V00625),
    ser_lix_mor_tot_dom = V00005 - (V00612 + V00613)
  ) %>%
  mutate(
    ser_agu_dom_tot_dom_pct = safe_div(ser_agu_dom_tot_dom, (V00001)),
    ser_agu_mor_sex_fem_pct = safe_div(ser_agu_mor_sex_fem, (V00014)),
    ser_agu_mor_sex_mas_pct = safe_div(ser_agu_mor_sex_mas, (V00011)),
    ser_agu_mor_tot_dom_pct = safe_div(ser_agu_mor_tot_dom, (V00005)),
    ser_esg_dom_tot_dom_pct = safe_div(ser_esg_dom_tot_dom, (V00001)),
    ser_esg_mor_sex_fem_pct = safe_div(ser_esg_mor_sex_fem, (V00014)),
    ser_esg_mor_sex_mas_pct = safe_div(ser_esg_mor_sex_mas, (V00011)),
    ser_esg_mor_tot_dom_pct = safe_div(ser_esg_mor_tot_dom, (V00005)),
    ser_lix_dom_tot_dom_pct = safe_div(ser_lix_dom_tot_dom, (V00001)),
    ser_lix_mor_sex_fem_pct = safe_div(ser_lix_mor_sex_fem, (V00014)),
    ser_lix_mor_sex_mas_pct = safe_div(ser_lix_mor_sex_mas, (V00011)),
    ser_lix_mor_tot_dom_pct = safe_div(ser_lix_mor_tot_dom, (V00005)),
  ) %>%
  select(matches("^(cd|ser)"))

censo_2022 <- basico %>%
  left_join(domicilios, by="cd_setor") %>%
  left_join(pessoas, by="cd_setor") %>%
  left_join(servicos, by="cd_setor") %>%
  rename(
    cod_setor = cd_setor,
    cod_bairro = cd_bairro,
    cod_distrito = cd_dist,
    cod_subdistrito = cd_subdist,
    cod_municipio = cd_mun,
    situacao_setor = situacao,
    cod_uf = cd_uf,
    nome_bairro = nm_bairro,
    nome_distrito = nm_dist,
    nome_municipio = nm_mun,
    nome_subdistrito = nm_subdist,
    nome_uf = nm_uf
  )

id_cols <- c(
  "cod_setor","cod_bairro","cod_distrito","cod_subdistrito","cod_municipio",
  "situacao_setor","cod_uf",
  "nome_bairro","nome_distrito","nome_municipio","nome_subdistrito","nome_uf"
)

censo_2022_abs = censo_2022 %>%
  select(-ends_with("_pct"))

censo_2022_abs %>%
  write_csv(sprintf("%s/censo_2022_abs.csv", pasta_dados))

censo_2022_pct = censo_2022 %>%
  select(
    all_of(id_cols),
    ends_with("_pct")
  )

censo_2022_pct %>%
  write_csv(sprintf("%s/censo_2022_rel.csv", pasta_dados))
