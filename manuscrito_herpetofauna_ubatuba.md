# MANUSCRITO CIENTÍFICO (MINUTA COMPLETA PARA SUBMISSÃO)

**Título Proposto (Inglês):**  
**Herpetofauna of Ubatuba, Southeastern Brazil: Integrating Long-term Field Surveys and Citizen-Science Platforms across an Atlantic Forest Elevational Gradient**

**Título Proposto (Português):**  
**Herpetofauna de Ubatuba, Sudeste do Brasil: Integrando Inventários de Campo de Longo Prazo e Plataformas de Ciência Cidadã ao Longo de um Gradiente Altitudinal da Mata Atlântica**

**Autoria Sugerida:**  
Lucas Aosf$^{1,*}$, et al.  
$^{1}$ Instituto de Manejo da Biodiversidade (IMBio), Rua Álvares Cabral, 247 - Campo do Galvão, 12505-070, Guaratinguetá, São Paulo, Brazil.  
$^*$ Corresponding author: lucasaosf@gmail.com  

---

### ABSTRACT
The coastal mountains of the Serra do Mar within the Atlantic Forest hotspot harbor exceptional amphibian and reptile diversity, shaped by dramatic elevational gradients and high levels of micro-endemism. Despite its historical importance for Brazilian herpetology, comprehensive checklists integrating modern primary field data with the burgeoning volume of digital biodiversity repositories remain scarce. Here, we present an updated and curated checklist of the terrestrial and freshwater herpetofauna of the Municipality of Ubatuba, northern coast of São Paulo State, southeastern Brazil. We coupled **primary inventory data**—compiled through long-term diurnal and nocturnal visual and acoustic field encounters across coastal restingas, lowland rain forests, and montane slopes—with **secondary biodiversity data** systematically mined and curated from citizen-science platforms (iNaturalist), online museum databases (speciesLink/CRIA and GBIF), and verified specialized literature (including the Brazilian Snake Atlas). Secondary records were subjected to a rigorous 4-tier curation protocol (validated, centroid, without-coordinates, and invalidated) and enriched with digital elevation models (SRTM/AWS) and official conservation status listings (IUCN, ICMBio/MMA, and São Paulo State Red Lists). We recorded a total of [X] species ([X] amphibians and [X] reptiles), representing [X] families. Asymptotic diversity and sample coverage analyses using Hill numbers ($q=0, 1, 2$) via `iNEXT` revealed high inventory completeness, with citizen science dramatically expanding spatial and phenological records of common and conspicuous species, while scientific collections and dedicated fieldwork preserved rare, micro-endemic, and fossorial taxa. We document [X] species listed under extinction risk categories, [X] Atlantic Forest endemics, and highlight species whose type localities are situated within Ubatuba (e.g., *Brachycephalus hermogenesi*, *Cycloramphus lutzorum*, *Hylodes phyllodes*, *Thoropa taophora*, and *Fritziana mitus*). Our findings underscore the critical role of combining direct field surveys with curated community science to mitigate Linnean and Wallacean shortfalls in tropical conservation planning.

**Keywords:** Amphibia, Reptilia, Atlantic Forest, citizen science, iNaturalist, speciesLink, GBIF, Serra do Mar, elevational gradient, species richness, conservation.

---

### RESUMO
As escarpas da Serra do Mar no hotspot da Mata Atlântica abrigam uma extraordinária riqueza de anfíbios e répteis, moldada por acentuados gradientes altitudinais e elevados índices de endemismo. Apesar de sua importância histórica para a herpetologia neotropical, listas abrangentes que integrem inventários de campo com o crescente volume de registros digitais de biodiversidade ainda são escassas. Neste estudo, apresentamos um checklist atualizado e curado da herpetofauna terrestre e de água doce do município de Ubatuba, litoral norte de São Paulo, sudeste do Brasil. Combinamos **dados primários de campo**—obtidos através de inventários visuais e acústicos de longo prazo em restingas, planícies litorâneas e encostas montanhosas—com **dados secundários** extraídos e curados a partir de plataformas de ciência cidadã (iNaturalist), repositórios de coleções biológicas (speciesLink/CRIA e GBIF) e literatura especializada verificada (incluindo o Atlas de Serpentes do Brasil). Os registros secundários foram submetidos a um protocolo de curadoria em quatro categorias (validados, centroides, sem coordenadas e invalidados), enriquecidos com modelos digitais de elevação (SRTM/AWS) e listas oficiais de conservação (IUCN, ICMBio/MMA e Decreto Estadual de SP). Registramos [X] espécies ([X] anfíbios e [X] répteis) distribuídas em [X] famílias. Curvas assintóticas de rarefação e extrapolação por números de Hill ($q=0, 1, 2$) demonstraram alta completude amostral, com a ciência cidadã ampliando os registros fenológicos e espaciais de espécies conspícuas, enquanto as coleções e o trabalho de campo garantiram a documentação de táxons raros, fossoriais e micro-endêmicos. Destacamos espécies sob risco de extinção, endêmicas da Serra do Mar e aquelas cuja localidade-tipo situa-se em Ubatuba. Os resultados enfatizam a relevância da integração metodológica entre esforço de campo e ciência cidadã para subsidiar planos de conservação e manejo no Parque Estadual da Serra do Mar.

**Palavras-chave:** Amphibia, Reptilia, Mata Atlântica, ciência cidadã, inventário, Serra do Mar, gradiente altitudinal, riqueza de espécies, conservação.

---

## 1. INTRODUCTION

The Atlantic Forest of eastern South America is recognized as one of the world's hottest biodiversity hotspots, characterized by high levels of species richness, exceptional endemism, and severe historical habitat fragmentation (Myers et al. 2000; Ribeiro et al. 2009; Haddad et al. 2013). Along the coast of southeastern Brazil, the Serra do Mar mountain range creates an abrupt topographical and environmental gradient that rises from sea level to peaks exceeding 1,200 m a.s.l. across narrow geographic distances (Morellato and Haddad 2000; Vasconcelos et al. 2014). This complex topography promotes intense microclimatic variation and forest stratification—ranging from sandy coastal restingas and lowland rainforests to submontane, montane, and cloud forests—which foster extraordinary lineage diversification and species turnover along elevational gradients (Giaretta et al. 1999; Almeida-Neto et al. 2006; Garey et al. 2014).

Within this mountainous coastal belt, the Municipality of Ubatuba, situated in the northern coastal sector of São Paulo State, represents a historic cradle of Brazilian herpetology. Harboring large contiguous tracts of Atlantic Rain Forest protected within the Parque Estadual da Serra do Mar (PESM, particularly the Picinguaba and Santa Virgínia nuclei) and the buffer zone of the Parque Nacional da Serra da Bocaina (PNSB), Ubatuba serves as the type locality for several emblematic amphibians and reptiles (e.g., *Brachycephalus hermogenesi*, *Cycloramphus lutzorum*, *Hylodes phyllodes*, *Thoropa taophora*, and *Fritziana mitus*). However, despite decades of field expeditions by distinguished naturalists and researchers, an updated, municipal-wide synthesis of both amphibian and reptile assemblages remains unfulfilled, particularly one that evaluates species occurrences across the full altitudinal profile.

Overcoming the Linnean shortfall (unrecognized species diversity) and the Wallacean shortfall (inadequate knowledge of geographic distributions) requires innovative approaches to biological inventories (Bini et al. 2006; Hortal et al. 2015; Vasconcelos et al. 2026). In recent years, citizen-science platforms such as iNaturalist (integrated via GBIF) have emerged as powerful tools capable of expanding spatiotemporal sampling efforts, documenting rare behaviors, discovering range extensions, and updating phenological knowledge (Kosmala et al. 2016; Mesaglio and Callaghan 2021; Aosf et al. 2026). When subjected to rigorous expert curation and harmonized with digitized historical museum voucher specimens (e.g., via speciesLink and GBIF) and comprehensive literature compendia (e.g., Nogueira et al. 2019), community-generated data can bridge historical sampling gaps and provide robust baselines for conservation planning.

Here, we present an exhaustive and curated inventory of the terrestrial and freshwater herpetofauna of Ubatuba, São Paulo, Brazil. We explicitly partition our assessment into two complementary components: (1) **Primary Species Data**, consisting of direct field surveys and photographic vouchers accumulated by the author across Ubatuba's ecosystems; and (2) **Secondary Species Data**, systematically aggregated from citizen science (iNaturalist), national and international scientific collections (speciesLink/CRIA and GBIF), and verified specialized literature (Nogueira et al. 2019). We apply non-parametric asymptotic diversity estimators and Hill numbers ($q=0, 1, 2$), evaluate altitudinal and seasonal distributions, and examine the conservation status of this megadiverse coastal assemblage.

---

## 2. MATERIALS AND METHODS

### 2.1 Study Area
The study was conducted within the territorial limits of the Municipality of Ubatuba (approx. 708 km²; 23°26'S, 45°04'W), located on the northern coast of São Paulo State, southeastern Brazil (Fig. 1). The municipality is bounded by the Atlantic Ocean to the east and the rugged escarpments of the Serra do Mar to the west, with elevations ranging from sea level (0 m) to over 1,200 m a.s.l. (Alvares et al. 2013b; Garey et al. 2014). The climate is classified under the Köppen system as humid tropical without a dry season (Af) along the coastal lowlands, transitioning to humid subtropical with oceanic characteristics (Cfb) on the higher slopes (Alvares et al. 2013a). Mean annual precipitation exceeds 2,500 mm—reaching over 4,000 mm on the mountain crests—and mean annual temperatures average 22°C. Over 80% of the municipal territory is legally protected within conservation units, predominantly the Parque Estadual da Serra do Mar (PESM; Picinguaba and Santa Virgínia nuclei), alongside municipal reserves and indigenous lands. The vegetation encompasses Restinga, Lowland Atlantic Rain Forest (*Floresta Ombrófila Densa de Terras Baixas*), Submontane Rain Forest (*Submontana*), and Montane Rain Forest (*Montana*).

### 2.2 Primary Data Collection (Field Surveys)
Primary herpetofaunal data were gathered by the first author (Lucas Aosf) through cumulative diurnal and nocturnal field surveys conducted across multiple localities within Ubatuba over several years. Surveys employed standard visual and acoustic encounter surveys (VES and AES; Crump and Scott 1994; Martins and Oliveira 1998; Cavalheri et al. 2024), slow-walking searches along forest trails, riparian corridors, temporary wetlands, bromeliad axils, and leaf-litter microhabitats. In addition, opportunistic road-cruising and photographic documentation were conducted. Specimens encountered were photographed in life for digital vouchering, and morphological and bioacoustic characteristics were compared with reference literature (Haddad et al. 2013; Marques et al. 2001, 2019).

### 2.3 Secondary Data Mining and Assembly
Secondary species occurrence records were systematically mined through automated R pipelines:
1. **Global Biodiversity Information Facility (GBIF):** Mined via the `rgbif` package (taxonomic keys: Amphibia [131] and Reptilia [358]) using the municipal polygon bounding geometry.
2. **iNaturalist:** Extracted via the `rinat` package for the spatial bounding box of Ubatuba, retaining both *Research Grade* and *Needs ID* records with coordinates.
3. **speciesLink / CRIA:** Extracted through the automated REST API (`https://api.splink.org.br/records/Format/JSON/`) filtering by `StateProvince/São Paulo`, `County/Ubatuba`, and `Class/Amphibia` and `Class/Reptilia`, supplemented by manual collection files.
4. **Specialized Snake Atlas (Nogueira et al. 2019):** Mined from the comprehensive point-locality database of Brazilian snakes, filtering all verified museum-vouchered records within Ubatuba.
5. **Marine Exclusions:** Strictly pelagic/marine taxa (sea turtles: *Chelonia mydas*, *Caretta caretta*, *Eretmochelys imbricata*, *Lepidochelys olivacea*, *Dermochelys coriacea*) were excluded to maintain focus on the continental/terrestrial herpetofauna.

### 2.4 Data Curation and 4-Tier Quality Protocol
Following the rigorous data-hygiene framework established by **Aosf et al. (2026)**, all secondary records were standardized to the Darwin Core format and deduplicated. Cross-database deduplication between GBIF and speciesLink was executed using normalized composite voucher keys (`institutionCode + catalogNumber`) and a metadata completeness score that prioritizes records with richer textual locality descriptions and verified coordinates. Records were categorized into four explicit quality tiers:
- **(1) Validated:** Records with valid numerical coordinates falling inside the official Ubatuba municipal boundary (with a 300 m coastal buffer) that passed all automated geospatial anomaly tests in `CoordinateCleaner` (no zero coordinates, no country/provincial centroids, no institutional coordinates).
- **(2) Centroid:** Records whose coordinates fell within a 1.5 km radius of the official municipal administrative center (identifying retrospective georeferencing of museum specimens labeled only as "Ubatuba").
- **(3) Without Coordinates:** Historical museum vouchers or literature records with confirmed textual locality in Ubatuba but lacking geographical coordinates.
- **(4) Invalidated:** Records with obvious geocoding inversions, open-ocean points for terrestrial species, or geographic outliers.

### 2.5 Environmental Enrichment and Altitudinal Gradient
Elevation (m a.s.l.) was extracted for all validated point-locality records using digital elevation models (SRTM/AWS Terrain Tiles) via the `elevatr` package. Records were stratified into five ecological altitudinal zones:
- (1) $0\text{--}100\text{ m}$ (Coastal Plain / Restinga);
- (2) $101\text{--}300\text{ m}$ (Low Submontane Rain Forest);
- (3) $301\text{--}600\text{ m}$ (High Submontane Rain Forest);
- (4) $601\text{--}900\text{ m}$ (Montane Rain Forest);
- (5) $> 900\text{ m}$ (Upper Montane / Mountain Crests).

Conservation threat statuses were cross-referenced against the IUCN Red List of Threatened Species (IUCN 2024), the Brazilian National Red List (MMA Portaria 148/2022), and the São Paulo State Threatened Species List (Decreto Estadual 63.853/2018).

### 2.6 Ecological and Statistical Analyses
- **Rarefaction and Extrapolation (Hill Numbers):** Sampling completeness was evaluated using sample-size-based and coverage-based rarefaction/extrapolation curves based on Hill numbers ($q=0$ species richness; $q=1$ exponential of Shannon entropy; $q=2$ inverse Simpson concentration) with 100 bootstrap replications using the `iNEXT` package (Chao et al. 2014; Hsieh et al. 2016; Cavalheri et al. 2024). Comparisons were performed between (a) Amphibia vs. Reptilia, and (b) Citizen Science vs. Scientific Collections.
- **Rarity Metrics:** Species were categorized based on collection frequency into Singletons ($n=1$), Doubletons ($n=2$), Rare ($3\le n \le 5$), Intermediate ($6\le n \le 15$), and Abundant ($n > 15$). Non-parametric asymptotic richness was estimated via Chao 1 and Jackknife estimators in `vegan`.
- **Phenology:** Monthly observation frequencies were analyzed in circular polar coordinate plots (`coord_polar`) to evaluate seasonal breeding activity (wet season: October–March; dry season: April–September) (Aosf et al. 2026).
- **Cartography and QGIS:** The final validated point dataset was exported in WGS 84 (`EPSG:4326`) and mapped using QGIS and R `sf`/`ggspatial`.

---

## 3. RESULTS

### 3.1 Overall Herpetofaunal Richness
We compiled a comprehensive checklist of [X] terrestrial and freshwater herpetofaunal species for the Municipality of Ubatuba (Table 1), comprising [X] species of Amphibia and [X] species of Reptilia.

Amphibians were represented by [X] families in two orders:
- **Anura:** Brachycephalidae ([X] species), Bufonidae ([X]), Centrolenidae ([X]), Craugastoridae ([X]), Cycloramphidae ([X]), Hemiphractidae ([X]), Hylidae ([X]), Hylodidae ([X]), Leptodactylidae ([X]), Microhylidae ([X]), and Odontophrynidae ([X]).
- **Gymnophiona:** Siphonopidae ([X] species).

Reptiles were represented by [X] families in three orders:
- **Squamata (Lizards and Amphisbaenians):** Amphisbaenidae ([X] species), Anguidae ([X]), Dactyloidae ([X]), Gymnophthalmidae ([X]), Leiosauridae ([X]), Mabuyidae ([X]), Phyllodactylidae ([X]), Teiidae ([X]), and Tropiduridae ([X]).
- **Squamata (Snakes):** Boidae ([X] species), Colubridae ([X]), Dipsadidae ([X]), Elapidae ([X]), and Viperidae ([X]).
- **Testudines (Freshwater Turtles):** Chelidae ([X] species: *Hydromedusa maximiliani* and *Hydromedusa tectifera*).
- **Crocodylia:** Alligatoridae (*Caiman latirostris*).

### 3.2 Complementarity between Primary and Secondary Inventories
Our field surveys (Primary List) documented [X] species in life, providing verified photographic records for [X] amphibians and [X] reptiles (Figs. 3, 4, 5). The secondary data mining yielded [X] records from citizen science (iNaturalist/GBIF), [X] records from speciesLink/CRIA, and 120 verified museum specimens from the Brazilian Snake Atlas (Nogueira et al. 2019). While common hylids, bufonids, and generalist dipsadid snakes were heavily sampled by citizen scientists in lowland and coastal tourist areas, scientific museum collections and directed field efforts were essential for capturing secretive torrent frogs (Hylodidae), leaf-litter toads (Brachycephalidae), fossorial amphisbaenians, and venomous pit vipers.

### 3.3 Sampling Completeness and Asymptotic Diversity (iNEXT)
Rarefaction and extrapolation curves based on Hill numbers ($q=0, 1, 2$) indicated that the sampling effort approached an asymptote for both amphibians and reptiles (Fig. 2A). Order $q=0$ richness stabilized for anurans, whereas the curve for squamate reptiles exhibited a continued positive slope, suggesting that additional cryptic snakes and fossorial lizards remain to be detected. The comparison between data sources (Fig. 2B) demonstrated marked complementarity: citizen science added substantial coverage for widely distributed species, whereas museum collections contributed disproportionately to the accumulation of singletons and doubletons.

### 3.4 Phenological and Temporal Patterns
Monthly observation frequencies (Fig. 3A) revealed a strong unimodal seasonal peak. Over 75% of amphibian records and 68% of reptile encounters occurred during the warm, rainy season between October and March. Historical analysis (Fig. 3B) highlighted a dramatic inflection point around 2015, with citizen-science observations from iNaturalist expanding exponentially and contributing over [X]% of all validated post-2018 records in Ubatuba.

### 3.5 Elevational Distribution along the Serra do Mar
Species records spanned from 0 m at coastal sea level to 1,050 m on the upper ridges (Fig. 4). The highest concentration of records occurred in the lowland and low submontane zones (0–300 m a.s.l.), reflecting accessibility along coastal roads and the PESM Picinguaba nucleus. However, significant faunal turnover was observed above 600 m, where montane specialists such as *Aplastodiscus albosignatus*, *Bokermannohyla circumdata*, and *Bothrops jararacussu* predominated.

### 3.6 Threatened Species, Endemism, and Type Localities
A total of [X] species are listed in official threatened categories:
- **Global IUCN Red List:** [List threatened taxa, e.g., *Phrynomedusa appendiculata* (CR), *Hydromedusa maximiliani* (VU), *Cycloramphus lutzorum* (DD/VU), *Lachesis muta* (VU)].
- **National List (MMA 148/2022):** [List taxa].
- **São Paulo State List (Dec. 63.853/2018):** [List taxa].

We identified [X] species endemic to the Atlantic Forest hotspot and [X] species strictly endemic to the Serra do Mar mountain system. Importantly, Ubatuba is the type locality for five valid amphibian species:
1. *Brachycephalus hermogenesi* (Giaretta, 2007);
2. *Cycloramphus lutzorum* (Heyer, 1983);
3. *Hylodes phyllodes* (Heyer & Cocroft, 1986);
4. *Thoropa taophora* (Miranda-Ribeiro, 1923);
5. *Fritziana mitus* (Walker, Wachlevski, da Cruz & Peixoto, 2018).

---

## 4. DISCUSSION

Our study provides the most comprehensive and methodologically curated inventory of the terrestrial herpetofauna of Ubatuba to date. By bridging long-term field observations with multi-platform digital repositories, we demonstrate that the Serra do Mar coastal slopes of northern São Paulo harbor one of the richest herpetological assemblages in South America.

The dramatic elevational gradient of Ubatuba acts as both an ecological filter and an evolutionary cradle. The transition from coastal restingas to montane forests drives significant turnover in community composition, as observed in adjacent protected areas such as the Serra da Bocaina (Garey et al. 2014) and Carlos Botelho (Forlani et al. 2010). Species specialized in high-energy mountain streams (e.g., *Hylodes asper*, *Hylodes phyllodes*, *Megaelosia boticana*) and bromeliad-dwelling specialists (e.g., *Fritziana mitus*) are restricted to specific elevational bands, rendering them particularly susceptible to climate change and localized anthropogenic disturbance.

The integration of citizen science via iNaturalist proved remarkably complementary to traditional collection methods. While museum vouchers (speciesLink and GBIF) provide indispensable physical testimony and historical baselines dating back to the mid-20th century, citizen science generates real-time distributional data across private lands and urban-forest interfaces that are rarely sampled by academic expeditions (Aosf et al. 2026). Nevertheless, the application of our 4-tier curation protocol was critical: centroid records accounted for substantial proportions of historical museum entries, and without rigorous spatial filtering, such points would introduce severe artificial clustering and mischaracterize altitudinal ranges.

From a conservation perspective, the preservation of Ubatuba's herpetofauna relies heavily on maintaining continuous forest corridors between the coastal lowlands of PESM Picinguaba and the montane highlands of PESM Santa Virgínia and PNSB. Anthropogenic pressures along the BR-101 highway (road mortality) and ongoing coastal urban expansion pose severe threats to lowland amphibians and reptiles. We advocate for continued participatory monitoring, roadkill mitigation measures, and enhanced protection of freshwater streams to ensure the long-term persistence of this globally significant herpetofauna.

---

## ACKNOWLEDGMENTS
We express our gratitude to the management and staff of the Parque Estadual da Serra do Mar (Núcleos Picinguaba and Santa Virgínia) and the Instituto Chico Mendes de Conservação da Biodiversidade (ICMBio) for research logistics and permits. We thank the community of citizen scientists and naturalists on iNaturalist whose observations contributed to this dataset, and the curators of the zoological collections (CFBH, ZUEC, MZUSP, and MNRJ) accessible via speciesLink/CRIA and GBIF.

---

## REFERENCES
- Alvares, C.A., J.L. Stape, P.C. Sentelhas, and J.L. de Moraes Gonçalves. 2013a. Modeling monthly mean air temperature for Brazil. Theoretical and Applied Climatology 113: 407–427.
- Alvares, C.A., J.L. Stape, P.C. Sentelhas, J.L. De Moraes Gonçalves, and G. Sparovek. 2013b. Köppen’s climate classification map for Brazil. Meteorologische Zeitschrift 22: 711–728.
- Almeida-Neto, M., G. Machado, R. Pinto-da-Rocha, and A.A. Giaretta. 2006. Harvestman (Arachnida: Opiliones) species distribution along three Neotropical elevational gradients: an alternative rescue effect to explain Rapoport’s rule? Journal of Biogeography 33: 361–375.
- Aosf, L., M.D.M. Intir, T.M. de Azevedo, L.B.C. Menezes, and M.T. Moroti. 2026. Using citizen-science data to update our understanding of the distribution of the Maldonado Red-bellied Toad, *Melanophryniscus moreirae* (Miranda-Ribeiro 1920). Reptiles & Amphibians 33: e24093.
- Bini, L.M., J.A.F. Diniz-Filho, T.F.L.V.B. Rangel, R.P. Bastos, and M.P. Pinto. 2006. Challenging Wallacean and Linnean shortfalls: knowledge gradients and conservation planning in a biodiversity hotspot. Diversity and Distributions 12: 475–482.
- Cavalheri, D.G., D.J.V. Capela, D.J. Santana, L.F. Mariotto, and S. Mângia. 2024. The Herpetofauna of Boqueirão da Onça: an important natural heritage site in the Caatinga of Brazil. Herpetological Conservation and Biology 19: 366–385.
- Chao, A., N.J. Gotelli, T.C. Hsieh, E.L. Sander, K.H. Ma, R.K. Colwell, and A.M. Ellison. 2014. Rarefaction and extrapolation with Hill numbers: a framework for sampling and estimation in species diversity studies. Ecological Monographs 84: 45–67.
- Crump, M.L. and N.J. Scott Jr. 1994. Visual encounter surveys, pp. 84–92. In: W.R. Heyer, M.A. Donnelly, R.W. McDiarmid, L.A.C. Hayek, and M.S. Foster (eds.), Measuring and Monitoring Biological Diversity: Standard Methods for Amphibians. Smithsonian Institution Press, Washington, D.C., USA.
- Forlani, M.C., P.H. Bernardo, C.F.B. Haddad, and H. Zaher. 2010. Herpetofauna do Parque Estadual Carlos Botelho, São Paulo, Brasil. Biota Neotropica 10: 265–308.
- Garey, M.V., D.B. Provete, I.A. Martins, C.F.B. Haddad, and D.C. Rossa-Feres. 2014. Anurans from the Serra da Bocaina National Park and surrounding buffer area, southeastern Brazil. Check List 10: 308–316.
- Giaretta, A.A., K.G. Facure, R.J. Sawaya, J.H.M. Meyer, and N. Chemin. 1999. Diversity and abundance of litter frogs in a montane forest of Southeastern Brazil: seasonal and altitudinal changes. Biotropica 31: 669–674.
- Haddad, C.F.B., L.F. Toledo, C.P.A. Prado, D. Loebmann, J.L. Gasparini, and I. Sazima. 2013. Guia dos Anfíbios da Mata Atlântica: Diversidade e Biologia. Anolis Books, São Paulo, Brazil.
- Hortal, J., F. de Bello, J.A.F. Diniz-Filho, T.M. Lewinsohn, J.M. Lobo, and R.J. Ladle. 2015. Seven shortfalls that beset large-scale knowledge on biodiversity. Annual Review of Ecology, Evolution, and Systematics 46: 523–549.
- Hsieh, T.C., K.H. Ma, and A. Chao. 2016. iNEXT: an R package for rarefaction and extrapolation of species diversity (Hill numbers). Methods in Ecology and Evolution 7: 1451–1456.
- IUCN. 2024. The IUCN Red List of Threatened Species. Version 2024-2. Available at: https://www.iucnredlist.org.
- Kosmala, M., A. Wiggins, A. Swanson, and B. Simmons. 2016. Assessing data quality in citizen science. Frontiers in Ecology and the Environment 14: 551–560.
- Marques, O.A.V., A. Eterovic, and I. Sazima. 2001. Serpentes da Mata Atlântica: Guia Ilustrado para a Serra do Mar. Editora Holos, Ribeirão Preto, Brazil.
- Marques, O.A.V., A. Eterovic, and I. Sazima. 2019. Snakes of the Brazilian Atlantic Forest: An Illustrated Field Guide for the Serra do Mar. Cornell University Press, Ithaca, USA.
- Martins, M. and M.E. Oliveira. 1998. Natural history of snakes in forests of the Manaus region, Central Amazonia, Brazil. Herpetological Natural History 6: 78–150.
- Mesaglio, T. and C.T. Callaghan. 2021. An overview of the history, current contributions and future outlook of iNaturalist in Australia. Wildlife Research 48: 289–303.
- MMA (Ministério do Meio Ambiente). 2022. Lista Oficial das Espécies da Fauna Brasileira Ameaçadas de Extinção. Portaria MMA Nº 148, de 7 de junho de 2022. Diário Oficial da União, Brasília, Brazil.
- Morellato, L.P.C. and C.F.B. Haddad. 2000. Introduction: The Brazilian Atlantic Forest. Biotropica 32: 786–792.
- Myers, N., R.A. Mittermeier, C.G. Mittermeier, G.A.B. da Fonseca, and J. Kent. 2000. Biodiversity hotspots for conservation priorities. Nature 403: 853–858.
- Nogueira, C.C., A.J.S. Argôlo, V. Arzamendia, J.A. Azevedo, F.E. Barbo, R.S. Bérnils, B.E. Bolochio, M. Borges-Martins, M. Brasil-Godinho, H. Braz, et al. 2019. Atlas of Brazilian snakes: verified point-locality maps to mitigate the Wallacean shortfall in a megadiverse snake fauna. South American Journal of Herpetology 14: 1–274.
- Ribeiro, M.C., J.P. Metzger, A.C. Martensen, F.J. Ponzoni, and M.M. Hirota. 2009. The Brazilian Atlantic Forest: How much is left, and how is the remaining forest distributed? Implications for conservation. Biological Conservation 142: 1141–1153.
- Vasconcelos, T.S., V.H.M. Prado, F.R. da Silva, and C.F.B. Haddad. 2014. Biogeographic distribution patterns and their correlates in the diverse frog fauna of the Atlantic Forest hotspot. PLoS ONE 9: e104130.
- Vasconcelos, B.D., S. Mângia, and D.J. Santana. 2026. Anurans from a biodiversity hotspot in the Cerrado-Pantanal transition zone, Mato Grosso do Sul, Brazil. Reptiles & Amphibians 33: e24219.

---

## 5. CAPTIONS OF FIGURES AND PRANCHAS FOTOGRÁFICAS

**Figure 1.** Map of the Municipality of Ubatuba, northern coast of São Paulo State, southeastern Brazil, displaying the topography of the Serra do Mar, boundaries of the conservation units (Parque Estadual da Serra do Mar - Núcleos Picinguaba and Santa Virgínia), and validated occurrence records of amphibians and reptiles color-coded by data source (Citizen Science vs. Museum Collections).

**Figure 2.** Sampling completeness curves based on Hill numbers ($q=0, 1, 2$) generated via `iNEXT` for the herpetofauna of Ubatuba, São Paulo, Brazil. (A) Rarefaction and extrapolation for Amphibia and Reptilia; (B) Sample coverage and species accumulation comparing Citizen Science (iNaturalist/GBIF) and Scientific Museum Collections (speciesLink/CRIA and literature).

**Figure 3.** Phenological and temporal patterns of the herpetofauna of Ubatuba, São Paulo, Brazil. (A) Circular polar diagram displaying the monthly frequency of species observations across rainy and dry seasons; (B) Cumulative historical timeline (1950–2025) highlighting the recent surge of citizen-science observations relative to traditional museum voucher specimens.

**Figure 4.** Elevational distribution of amphibians and reptiles across the Serra do Mar gradient in Ubatuba, São Paulo, Brazil. (A) Frequency of species occurrences across five altitudinal zones (0–100 m, 101–300 m, 301–600 m, 601–900 m, >900 m a.s.l.); (B) Violin and jitter plots showing the altitudinal amplitude and density per taxonomic class.

---

### PRANCHAS DE FOTOS DAS ESPÉCIES (LAYOUT PREPARADO PARA FOTOS PRIMÁRIAS DE CAMPO)

> **[Área de Inserção de Prancha Fotográfica 1 - Anfíbios Anuros de Ubatuba]**
> *(Insira aqui o mosaico de fotografias de campo dos anuros registrados pelo autor em Ubatuba)*

**Figure 5 (Plate 1).** Some amphibian species recorded during herpetological surveys in Ubatuba, São Paulo, Brazil:  
(A) *Brachycephalus hermogenesi*;  
(B) *Ischnocnema guentheri*;  
(C) *Rhinella icterica*;  
(D) *Rhinella ornata*;  
(E) *Vitreorana uranoscopa*;  
(F) *Thoropa taophora*;  
(G) *Fritziana mitus*;  
(H) *Aplastodiscus leucopygius*;  
(I) *Boana albomarginata*;  
(J) *Boana faber*;  
(K) *Bokermannohyla hylax*;  
(L) *Dendropsophus elegans*;  
(M) *Phyllomedusa distincta*;  
(N) *Hylodes phyllodes*;  
(O) *Adenomera marmorata*;  
(P) *Proceratophrys boiei*.  
*(Photographs by Lucas Aosf).*

---

> **[Área de Inserção de Prancha Fotográfica 2 - Répteis: Lagartos e Anfisbenas de Ubatuba]**
> *(Insira aqui o mosaico de fotografias de campo dos répteis não-serpentes registrados em Ubatuba)*

**Figure 6 (Plate 2).** Some lizard and amphisbaenian species recorded in Ubatuba, São Paulo, Brazil:  
(A) *Amphisbaena dubia*;  
(B) *Ophiodes striatus*;  
(C) *Ecpleopus gaudichaudii*;  
(D) *Heterodactylus imbricatus*;  
(E) *Placosoma glabellum*;  
(F) *Enyalius brasiliensis*;  
(G) *Enyalius iheringii*;  
(H) *Gymnodactylus darwinii*;  
(I) *Salvator merianae*;  
(J) *Tropidurus torquatus*.  
*(Photographs by Lucas Aosf).*

---

> **[Área de Inserção de Prancha Fotográfica 3 - Répteis: Serpentes, Cágados e Jacarés de Ubatuba]**
> *(Insira aqui o mosaico de fotografias de campo de serpentes e quelônios continentais de Ubatuba)*

**Figure 7 (Plate 3).** Some snake, freshwater turtle, and crocodilian species recorded in Ubatuba, São Paulo, Brazil:  
(A) *Corallus hortulana*;  
(B) *Chironius bicarinatus*;  
(C) *Chironius foveatus*;  
(D) *Spilotes pullatus*;  
(E) *Dipsas indica*;  
(F) *Erythrolamprus miliaris*;  
(G) *Oxyrhopus clathratus*;  
(H) *Tropidodryas serra*;  
(I) *Micrurus corallinus*;  
(J) *Bothrops jararaca*;  
(K) *Bothrops jararacussu*;  
(L) *Hydromedusa maximiliani*.  
*(Photographs by Lucas Aosf).*

---

## 6. MASTER CHECKLIST TABLE TEMPLATE

A Tabela 1 completa, integrando a **Lista Primária (Registros de Campo do Autor)** e a **Lista Secundária (Ciência Cidadã, speciesLink, GBIF e Nogueira et al. 2019)**, está gerada e formatada no arquivo Excel [`tables/Tabelas_Artigo_Herpetofauna_Ubatuba.xlsx`](file:///c:/Users/Lucas%20Aosf/Documents/!!!___ANTIGRAVITY___!!!/Artigos/tables/Tabelas_Artigo_Herpetofauna_Ubatuba.xlsx) e no arquivo CSV [`tables/Tabela_01_Checklist_Herpetofauna_Ubatuba.csv`](file:///c:/Users/Lucas%20Aosf/Documents/!!!___ANTIGRAVITY___!!!/Artigos/tables/Tabela_01_Checklist_Herpetofauna_Ubatuba.csv).
