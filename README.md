# Herpetofauna de Ubatuba, São Paulo, Brasil: Pipeline Reprodutível de Inventário, Ciência Cidadã e Análise Ecológica

**Autoria do Projeto:** Lucas Aosf et al.  
**Referência Metodológica Base:** *Aosf et al. (2026) - Melanophryniscus moreirae* (*Reptiles & Amphibians*); *Cavalheri et al. (2024)* (*Herpetological Conservation and Biology*); *Garey et al. (2014)* (*Check List*).  
**Área de Estudo:** Município de Ubatuba, Litoral Norte de São Paulo, Brasil (Mata Atlântica / Serra do Mar).  
**Escopo Taxonômico:** Classe Amphibia (Anura, Gymnophiona) e Classe Reptilia (Squamata, Testudines, Crocodylia).

---

## 1. Visão Geral do Projeto

Este repositório contém um pipeline científico completo, modular e reprodutível em **R** para a compilação, curadoria, enriquecimento ambiental e análise ecológica da herpetofauna de Ubatuba, São Paulo. O projeto integra dados de:
1. **Ciência Cidadã:** iNaturalist (via API `rinat`) e GBIF Human Observations (via API `rgbif`).
2. **Coleções Biológicas de Referência:** Museus zoológicos indexados no **speciesLink (CRIA)** (via API REST e importação manual) e no **GBIF** (CFBH - UNESP Rio Claro, ZUEC - UNICAMP, MZUSP - USP, MNRJ - Museu Nacional, USNM - Smithsonian, etc.).
3. **Literatura Científica Especializada:** Inventários históricos e contemporâneos na Serra do Mar e Parque Estadual da Serra do Mar (PESM - Núcleos Picinguaba e Santa Virgínia).

---

## 2. Estrutura de Diretórios e Arquivos

```text
Artigos/
│
├── 00_setup_dependencies.R            # Verificação e instalação de bibliotecas R
├── 01_download_dados.R                 # Download via APIs (GBIF, iNaturalist, speciesLink/CRIA, geobr)
├── 02_limpeza_curadoria.R              # Deduplicação cruzada (GBIF × speciesLink), taxonomia e 4 categorias
├── 03_enriquecimento_ambiental_status.R# Elevação (SRTM/AWS), listas vermelhas e endemismo
├── 04_analises_ecologicas_figuras.R    # iNEXT (q=0,1,2), fenologia polar, altimetria, cluster UPGMA, mapas
├── 05_tabelas_manuscrito.R             # Geração de planilhas formatadas (.xlsx e .csv)
├── README.md                           # Documentação técnica e guia do manuscrito
│
├── data/
│   ├── raw/                            # Arquivos brutos baixados via API ou importados
│   │   ├── muni_ubatuba.rds            # Polígono municipal oficial (IBGE 3555406)
│   │   ├── gbif_amphibia_raw.rds       # Registros brutos de anfíbios do GBIF
│   │   ├── gbif_reptilia_raw.rds       # Registros brutos de répteis do GBIF
│   │   ├── inat_amphibia_raw.rds       # Registros brutos do iNaturalist
│   │   ├── inat_reptilia_raw.rds       # Registros brutos do iNaturalist
│   │   ├── splink_amphibia_raw.rds     # Registros da API speciesLink (CRIA) - Amphibia
│   │   ├── splink_reptilia_raw.rds     # Registros da API speciesLink (CRIA) - Reptilia
│   │   ├── splink/                     # Pasta para arquivos manuais (.csv/.txt) do speciesLink
│   │   └── literatura_ubatuba_raw.csv  # Registros compilados de literatura
│   ├── processed/                      # Dados curados e particionados
│   │   ├── herpeto_ubatuba_validated.csv           # Categoria 1: Registros validados
│   │   ├── herpeto_ubatuba_centroid.csv            # Categoria 2: Registros no centroide municipal
│   │   ├── herpeto_ubatuba_without_coordinates.csv # Categoria 3: Registros sem coordenadas
│   │   ├── herpeto_ubatuba_invalidated.csv         # Categoria 4: Registros invalidados (erros/mar)
│   │   ├── herpeto_ubatuba_taxa_indet.csv          # Espécies indeterminadas (sp., cf., aff.)
│   │   └── herpeto_ubatuba_enriquecido.rds / .csv  # Dataset final enriquecido com altitude e status
│   └── reference/                      # Tabelas auxiliares taxonômicas e biogeográficas
│       ├── herpeto_ubatuba_taxa_reference.csv      # Status IUCN, ICMBio, SP e endemismo
│       └── serra_do_mar_similarity_matrix.csv      # Matriz de presença/ausência Serra do Mar
│
├── figures/                            # Figuras de alta resolução (300 DPI - PNG e PDF)
│   ├── Fig_01_Rarefacao_Extrapolacao_Taxa_iNEXT.png
│   ├── Fig_02_Complementaridade_Fontes_iNEXT.png
│   ├── Fig_03_Fenologia_e_Serie_Temporal.png
│   ├── Fig_04_Distribuicao_Altitudinal.png
│   ├── Fig_05_Cluster_Similaridade_Jaccard_UPGMA.png
│   └── Fig_06_Mapa_Espacial_Ubatuba_Herpetofauna.png
│
└── tables/                             # Tabelas finais formatadas para o artigo
    ├── Tabela_01_Checklist_Mestre_Herpetofauna_Ubatuba.csv
    ├── Tabela_02_Resumo_Curadoria_Registros.csv
    ├── Tabela_03_Especies_Ameacadas_e_Endemicas.csv
    └── Tabelas_Completas_Manuscrito_Herpetofauna_Ubatuba.xlsx
```

---

## 3. Protocolo de Curadoria e Classificação dos Registros (Padrão Aosf et al. 2026)

Seguindo o rigor metodológico estabelecido em *Aosf et al. (2026)* no estudo de *Melanophryniscus moreirae*, os dados compilados são tratados de forma automatizada e divididos em quatro categorias qualitativas explícitas:

1. **`validated` (Validados):**
   - Registros com coordenadas geográficas precisas, validadas espacialmente dentro do polígono oficial de Ubatuba (com tolerância de 250 m na linha costeira para ambientes de restinga, praia e manguezal).
   - Registros que passaram em todos os testes do pacote `CoordinateCleaner` (sem coordenadas 0,0, sem coordenadas invertidas, fora de capitais, instituições e centros de província/estado).
2. **`centroid` (Centroides):**
   - Registros cujas coordenadas coincidem com o centroide administrativo/municipal de Ubatuba ou caíram dentro de um raio de 1.500 m do mesmo. Esses pontos quase invariavelmente representam georreferenciamento retrospectivo genérico de espécimes antigos de museu onde a etiqueta original anotava apenas "Ubatuba". Como apontado em *Aosf et al. (2026)*, mantê-los em análises de micro-distribuição ou altitude distorceria os resultados ecológicos.
3. **`without_coordinates` (Sem Coordenadas):**
   - Registros cuja localidade textual refere-se comprovadamente a Ubatuba (ou localidades como Picinguaba, Ilha Anchieta, Rio Escuro, Ubatumirim), mas que não possuem valores numéricos de latitude/longitude. São retidos para composição da lista taxonômica mestre e contagem de espécimes em coleções.
4. **`invalidated` (Invalidados):**
   - Registros com falha evidente de coordenadas (pontos caindo em mar aberto a quilômetros da costa para espécies estritamente terrestres/florestais), erros de digitação de coordenadas fora do estado de São Paulo, ou espécies flagrantemente exóticas/erros grotescos de identificação descartados após triagem.

### 3.1 Integração Automatizada com speciesLink (CRIA) e Deduplicação Cruzada

- **Consulta Automatizada via API REST:** O script `01_download_dados.R` conecta-se diretamente ao endpoint `https://api.splink.org.br/records/Format/JSON/`, filtrando por `StateProvince/São Paulo`, `County/Ubatuba` e `Class/Amphibia` e `Class/Reptilia` utilizando `httr2` e `jsonlite`.
- **Mapeamento Darwin Core:** Todos os campos nativos do speciesLink (`scientificname`, `decimallatitude`, `decimallongitude`, `institutioncode`, `collectioncode`, `catalognumber`, `yearcollected`, `monthcollected`, `daycollected`, `recordedby`, `locality`) são traduzidos de imediato para a nomenclatura padronizada Darwin Core.
- **Fallback Manual (`data/raw/splink/`):** O pipeline faz a varredura automática por arquivos `.csv`, `.tsv` ou `.txt` depositados na pasta `data/raw/splink/`, mesclando-os de forma transparente caso a API do CRIA esteja indisponível.
- **Deduplicação Cruzada com Pontuação de Metadados (GBIF × speciesLink):** Como coleções zoológicas brasileiras (ex.: ZUEC, MZUSP, CFBH) frequentemente espelham seus tombos no GBIF, o script `02_limpeza_curadoria.R` implementa:
  1. *Chave Composta de Voucher:* Normalização de `institutionCode + catalogNumber` (ex.: `CFBH_1234`), unificando instâncias com o mesmo tombo.
  2. *Escore de Completude de Metadados:* Avalia a presença de coordenadas válidas, datas exatas, coletor e riqueza da descrição de localidade textual em português (onde o speciesLink com frequência supera os dados resumidos do GBIF), preservando o registro mais informativo e mesclando atributos complementares.
  3. *Deduplicação por Evento Amostral:* Para registros sem número de tombo (ex.: observações de campo), agrupa por `espécie + data (ano/mês/dia) + coordenadas arredondadas a ~100 m`.

---

## 4. Análises Ecológicas e Figuras Geradas

### Padrão Visual e Gráficos Inspirados no The R Graph Gallery
Todas as figuras foram desenhadas aplicando as melhores práticas de visualização científica do [The R Graph Gallery](https://r-graph-gallery.com/):
- **Paletas cromáticas contrastantes e inclusivas:** Tons terrosos/quentes para ciência cidadã e anfíbios (`#E65100`, `#D84315`), azul marinho para museus (`#1565C0`), verde esmeralda para speciesLink (`#00897B`) e verde floresta para répteis (`#2E7D32`).
- **Composição gráfica:** Uso de `patchwork` para painéis múltiplos alinhados, eliminação de linhas de grade secundárias poluentes (`panel.grid.minor = element_blank()`) e combinação de *violins + jitter points* para demonstrar densidade e dispersão altitudinal simultaneamente.

### Figura 1 & 2: Rarefação, Extrapolação e Diversidade Assintótica (Números de Hill via `iNEXT`)
- **Parâmetros:** 1.000 randomizações por bootstrap. Ordens de Hill analisadas: $q = 0$ (Riqueza de espécies), $q = 1$ (Exponencial do índice de Shannon / espécies abundantes), $q = 2$ (Inverso do índice de Simpson / espécies muito dominantes).
- **Comparações:**
  - *Anfíbios vs. Répteis:* Avalia o grau de completude inventarial de cada grupo na região.
  - *Ciência Cidadã vs. Coleções de Museu:* Demonstra a impressionante complementaridade metodológica, comprovando que a ciência cidadã adiciona novos pontos e maximiza a curva de acúmulo de espécies.

### Figura 3: Fenologia Sazonal (Circular Polar) e Série Temporal Histórica (Padrão Fig. 2 de Aosf et al. 2026)
- **Painel A (Polar):** Distribuição radial mensal dos encontros (Jan–Dez), destacando o pico reprodutivo da anurofauna e serpentes durante os meses mais quentes e chuvosos da Mata Atlântica (Outubro a Março).
- **Painel B (Temporal):** Histórico de amostragem por ano e década (1950 a 2025), evidenciando o ponto de inflexão a partir de 2015 proporcionado pelo iNaturalist e pelas plataformas de ciência cidadã frente às coletas tradicionais de museu.

### Figura 4: Gradiente Altitudinal da Serra do Mar (Padrão Fig. 3 de Aosf et al. 2026)
- Extração de altitude (m a.s.l.) utilizando o Modelo Digital de Elevação (DEM SRTM/AWS) via pacote `elevatr`.
- Estratificação em 5 cinturões ecológicos da Serra do Mar:
  1. *0–100 m:* Planície costeira, manguezais e restingas;
  2. *101–300 m:* Floresta Ombrófila Densa Submontana baixa;
  3. *301–600 m:* Floresta Ombrófila Densa Submontana alta;
  4. *601–900 m:* Floresta Ombrófila Densa Montana;
  5. *>900 m:* Cristas e cumes da Serra do Mar (Alto-montana).
- Exibição em histograma de frequências e diagramas de violino/densidade altitudinal.

### Figura 5: Similaridade Faunística Regional (Jaccard / UPGMA - Padrão Cavalheri et al. 2024)
- Comparação biogeográfica da lista consolidada de Ubatuba com inventários clássicos do complexo Serra do Mar / Litoral Sudeste:
  - Estação Biológica de Boracéia, SP (Heyer et al. 1990);
  - Parque Estadual Carlos Botelho, SP (Forlani et al. 2010);
  - Parque Nacional da Serra da Bocaina, SP/RJ (Garey et al. 2014);
  - Ilhabela / Arquipélago de São Sebastião, SP (Centeno et al. / Hartmann et al.);
  - Município de Paraty e Ilha Grande, RJ (Almeida-Gomes et al. / Rocha et al.).
- Agrupamento hierárquico por ligação média (UPGMA) a partir de matriz de presença/ausência.

### Figura 6: Cartografia Espacial em Alta Resolução
- Mapa completo com projeção SIRGAS 2000 / WGS 84, exibindo o limite municipal de Ubatuba, relevo, limites das Unidades de Conservação (Parque Estadual da Serra do Mar - Núcleos Picinguaba e Santa Virgínia; Parque Nacional da Serra da Bocaina; APA Marinha do Litoral Norte) e espacialização dos pontos com simbologia diferenciada por fonte de dado e classe taxonômica.

---

## 5. Instruções Passo a Passo de Execução

Abra o terminal ou o console do R / RStudio no diretório deste projeto e execute sequencialmente:

```r
# Passo 0: Instalar e checar pacotes
source("00_setup_dependencies.R")

# Passo 1: Download de dados brutos das APIs (GBIF, iNaturalist e speciesLink)
source("01_download_dados.R")

# Passo 2: Limpeza, deduplicação cruzada e categorização (validated, centroid, etc.)
source("02_limpeza_curadoria.R")

# Passo 3: Enriquecimento ambiental (altitude SRTM, listas vermelhas, endemismo)
source("03_enriquecimento_ambiental_status.R")

# Passo 4: Executar modelos ecológicos (iNEXT, fenologia, altimetria, cluster, mapas)
source("04_analises_ecologicas_figuras.R")

# Passo 5: Gerar tabelas formatadas para submissão (CSV e Excel XLSX)
source("05_tabelas_manuscrito.R")
```

---

## 6. Estrutura Recomendada para o Artigo Científico

O pipeline foi projetado para alimentar diretamente periódicos de referência como ***Check List***, ***Biota Neotropica***, ***Herpetology Notes*** ou ***Reptiles & Amphibians***:

- **Título Sugerido:**  
  *Integrating Citizen-Science Data and Scientific Collections to Update the Herpetofauna Checklist and Ecological Patterns of a Coastal Biodiversity Hotspot in the Serra do Mar, Southeastern Brazil*
- **Seção de Métodos:**  
  Descrever o protocolo de curadoria em quatro categorias (`validated`, `centroid`, `without_coordinates`, `invalidated`), citando *Aosf et al. (2026)* e *CoordinateCleaner*; a extração altitudinal com *SRTM/AWS* via `elevatr`; e a modelagem assintótica de diversidade com números de Hill via `iNEXT` (*Chao et al. 2014*; *Cavalheri et al. 2024*).
- **Destaques do Estudo:**  
  1. Espécies com localidade-tipo em Ubatuba (ex.: *Brachycephalus hermogenesi*, *Cycloramphus lutzorum*, *Hylodes phyllodes*, *Thoropa taophora*, *Fritziana mitus*).
  2. Espécies ameaçadas de extinção (ex.: *Phrynomedusa appendiculata*, *Cycloramphus lutzorum*, *Megaelosia boticana*, *Hydromedusa maximiliani*, *Lachesis muta*).
  3. O papel transformador da ciência cidadã na detecção de espécies raras e na expansão do conhecimento fenológico e altitudinal.
