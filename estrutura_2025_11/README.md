# georedus
Conjunto de ferramentas de visualização e download de dados territoriais no nível intramunicipal e mapeamento colaborativo

(em construção)

## Organização do repositório
Os scripts estão organizados conforme as etapas de construção das bases do GeoReDUS. Cada etapa resulta em um grupo de bases consolidadas a serem utilizadas nas seguintes. O objetivo é permitir a reprodutibilidade de todos os passos utilizados.

* Etapa `01.XX`: Geocodificação dos domicílios da base do [CNEFE](https://www.ibge.gov.br/estatisticas/sociais/populacao/38734-cadastro-nacional-de-enderecos-para-fins-estatisticos.html) 2010 e 2022 (dados preliminares). Resultado: Bases do CNEFE geolocalizadas por UF;
* Etapa `02.XX`: Consolidação dos resultados do [resultados do universo do CENSO](https://www.ibge.gov.br/estatisticas/sociais/populacao/22827-censo-demografico-2022.html) para os anos de 2000, 2010 e 2022 (dados preliminares). Resultado: Bases do Universo unificadas em arquivos temáticos (básico, domicílio, pessoa, responsável e entorno);
* Etapa `03.XX`: Criação dos hexágonos e dasimetria
* Etapa `04.XX`: Educação
* Etapa `05.XX`: Saúde
* Etapa `06.XX`: Matrizes de tempo de viagem
* Etapa `07.XX`: Acesso a oportunidades
* Etapa `08.XX`: Riscos Climáticos

## Estrutura de pastas e arquivos
A estrutura não contém pastas temporárias, criadas por etapa nos scripts acima - somente as bases resultantes de cada uma delas.

- `/Dados`: Bases de dados resultantes de cada etapa ([neste link](https://drive.google.com/drive/folders/1pJJcptgLDYyr0XWxVRd-4Mk4CUIHRq6r?usp=drive_link)). A nomenclatura segue a dos scripts: `01_XX`, `02_YY` etc. Os arquivos estão no formato .parquet para otimização de espaço (ver [pacote Arrow para o R](https://arrow.apache.org/docs/r/index.html)).
- `/dev`: Scripts em desenvolvimento;
- `/docs`: Documentos auxiliares, como notas metodológicas;
- `/R`: Scripts publicados
