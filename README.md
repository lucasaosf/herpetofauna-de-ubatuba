# Herpetofauna de Ubatuba - Scripts e Códigos em R

**Autoria do Pipeline:** Lucas Aosf et al.  
**Projeto:** Inventário, curadoria e ecologia quantitativa da herpetofauna terrestre do município de Ubatuba, São Paulo, Brasil (Mata Atlântica / Serra do Mar).

Este repositório contém exclusivamente os **scripts e códigos em R** desenvolvidos para a extração, padronização, curadoria espacial e modelagem ecológica da herpetofauna de Ubatuba/SP, integrando dados de ciência cidadã (iNaturalist), repositórios de biodiversidade (GBIF e speciesLink/CRIA) e literatura especializada (Atlas de Serpentes de Nogueira et al. 2019).

---

## 📁 Estrutura de Scripts

| Script | Finalidade Principal |
| :--- | :--- |
| **`00_setup_dependencies.R`** | Verificação e instalação automatizada de todos os pacotes necessários do CRAN (`tidyverse`, `sf`, `geobr`, `rgbif`, `rinat`, `httr2`, `jsonlite`, `CoordinateCleaner`, `elevatr`, `iNEXT`, `vegan`, etc.). |
| **`01_obter_e_curar_dados_ubatuba.R`** | **Script 1:** Conecta às APIs do GBIF, iNaturalist e speciesLink (CRIA), integra dados históricos de serpentes (Nogueira et al. 2019), descarta tartarugas marinhas/serpentes pelágicas, realiza deduplicação cruzada de vouchers e classifica os registros nas 4 categorias de qualidade (Aosf et al. 2026: *validated*, *centroid*, *without_coordinates*, *invalidated*). Gera a camada de pontos pronta para o QGIS. |
| **`02_analises_ecologicas_e_graficos.R`** | **Script 2:** Realiza a extração altitudinal (DEM SRTM/AWS via `elevatr`), modelagem de rarefação e extrapolação por Números de Hill ($q = 0, 1, 2$) via `iNEXT`, estimadores não-paramétricos de riqueza (Chao 1, Jackknife), análise de raridade (*singletons* e *doubletons*), fenologia sazonal circular polar (`coord_polar`), série temporal histórica e exportação das tabelas formatadas do manuscrito. |
| **`03_mapa_rayshader_ubatuba.R`** | **Script 3 (Mapa 3D Cobertura Florestal - Rayshader):** Gera o mapa 3D recortado no limite oficial de Ubatuba (estilo *Forest Cover Map*, gradiente creme–ocre–verde), evidenciando o relevo da Serra do Mar e as porções de Mata Atlântica até o mar, com versão adicional contendo os pontos de encontro/coleta. |
| **`04_mapa_rayshader_riqueza_amostragem.R`** | **Script 4 (Mapa 3D Riqueza por Área de Amostragem):** Para uso após consolidação da Lista Primária + Secundária; gera colunas 3D hexagonais proporcionais à contagem de espécies por área amostrada em Ubatuba. |

---

## 🚀 Como Executar o Pipeline

No terminal ou no console do R / RStudio:

```r
# 1. Instalar dependências (executar apenas na primeira vez)
source("00_setup_dependencies.R")

# 2. Puxar todos os dados secundários e aplicar curadoria e deduplicação
source("01_obter_e_curar_dados_ubatuba.R")

# 3. Executar as análises de diversidade, rarefação, fenologia, altimetria e tabelas
source("02_analises_ecologicas_e_graficos.R")

# 4. Gerar o mapa 3D de cobertura florestal da Serra do Mar (para rodar agora)
source("03_mapa_rayshader_ubatuba.R")

# 5. Gerar o mapa 3D de contagem de espécies por área (após preencher lista primária)
source("04_mapa_rayshader_riqueza_amostragem.R")
```

---

## 📚 Referências Metodológicas

- **Aosf, L. et al. (2026).** Using citizen-science data to update our understanding of the distribution of the Maldonado Red-bellied Toad, *Melanophryniscus moreirae*. *Reptiles & Amphibians*, 33: e24093.
- **Cavalheri, D.G. et al. (2024).** The Herpetofauna of Boqueirão da Onça: an important natural heritage site in the Caatinga of Brazil. *Herpetological Conservation and Biology*, 19: 366–385.
- **Chao, A. et al. (2014).** Rarefaction and extrapolation with Hill numbers: a framework for sampling and estimation in species diversity studies. *Ecological Monographs*, 84: 45–67.
- **Nogueira, C.C. et al. (2019).** Atlas of Brazilian snakes: verified point-locality maps to mitigate the Wallacean shortfall in a megadiverse snake fauna. *South American Journal of Herpetology*, 14: 1–274.
- **Silva, F.R. et al. (2022).** *Análises Ecológicas no R*. Nupeea/Canal 6 Editora, 641 pp.
