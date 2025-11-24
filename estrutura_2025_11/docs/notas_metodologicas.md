# Notas metodológicas

## Etapa `01.XX`: Geocodificação dos domicílios - base CNEFE
Realizados para os anos 2010 e 2022 (dados preliminares). As coordenadas geográficas atribuídas a cada domicílio registrado no [CNEFE](https://www.ibge.gov.br/estatisticas/sociais/populacao/38734-cadastro-nacional-de-enderecos-para-fins-estatisticos.html) são, pela ordem: 
1. O centroide da [face de logradouro](https://www.ibge.gov.br/geociencias/organizacao-do-territorio/malhas-territoriais/28971-base-de-faces-de-logradouros-do-brasil.html), por quadra, caso possível; 
2. Os dados originais de latitude e longitude, sem revisão, quando existentes; 
3. O centroide do setor censitário. 

Esta ordem se dá porque a associação à face de quadra seria mais precisa do que as coordenadas originais de latlon. Para o ano de 2022, o caso 3 não se aplica pois todos os domicílios podem ser associados à face de logradouro e/ou possuem coordenadas próprias de latitude e longitude.

### Observações referente a esta etapa
* 3 municípios na Bahia estão com o arquivo shapefile de face de logradouro incompleto (falta o .shp vindo do IBGE): '2919207', '2919926', '2930709'.

### Listagem de variáveis na base de dados

## Etapa `02.XX`: Dados de resultados do Universo
Realizados para os anos 2000, 2010 e 2022 (dados preliminares). Os resultados foram agrupados por bases temáticas:
1. Arquivo Basico > basico.parquet;
2. Arquivos Domicilio 01, 02 e DomicilioRenda > domicilio.parquet;
3. Arquivos Pessoa 01 a 13 e PessoaRenda > pessoa.parquet;
4. Arquivos Responsavel 01, 02 e ResponsavelRenda > reponsavel.parquet;
5. Arquivos Entorno 01 a 05 > entorno.parquet.

Variáveis das bases 2010:
| arquivo | var | tipo |
| ------ | ------ | ------ |
| todos | cod_setor | string |
| basico | cod_grandes_regioes | string |
| basico | nome_grande_regiao | string |
| basico | cod_uf | string |
| basico | nome_uf | string |
| basico | cod_meso | string |
| basico | nome_meso | string |
| basico | cod_micro | string |
| basico | nome_micro | string |
| basico | cod_rm | string |
| basico | nome_rm | string |
| basico | cod_municipio | string |
| basico | nome_municipio | string |
| basico | cod_distrito | string |
| basico | nome_distrito | string |
| basico | cod_subdistrito | string |
| basico | nome_subdistrito | string |
| basico | cod_bairro | string |
| basico | nome_bairro | string |
| basico | situacao_setor | string |
| basico | bas_V001...bas_V012 | double |
| domicilio | dom01_V001... dom02_V001... (...) dom_r_V001...dom_r_V014 | double |
| pessoa | pes01_V001... pes02_V001... (...) pes13_V001...pes13_V134 | double |
| reponsavel | res01_V001... res02_V001... (...) res_r_V001...res_r_V132 | double |
| entorno | ent_V001...ent_V1062 | double |
