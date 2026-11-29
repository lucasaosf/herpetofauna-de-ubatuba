# ==============================================================================
# PROJETO: HERPETOFAUNA DE UBATUBA, SÃO PAULO, BRASIL
# SCRIPT 02: CURADORIA, PADRONIZAÇÃO TAXONÔMICA E CLASSIFICAÇÃO DOS REGISTROS
# COM DEDUPLICAÇÃO CRUZADA AVANÇADA (GBIF × speciesLink × iNaturalist)
# Categorias de Qualidade (Aosf et al. 2026):
# 1. 'validated' | 2. 'centroid' | 3. 'without_coordinates' | 4. 'invalidated'
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(CoordinateCleaner)
  library(purrr)
})

cat("\n==================================================================\n")
cat(" [ETAPA 2] Limpeza, Curadoria e Deduplicacao Cruzada de Registros\n")
cat("==================================================================\n\n")

# 1. CARREGAR POLÍGONO DE UBATUBA
if (file.exists("data/raw/muni_ubatuba.rds")) {
  muni_ubatuba <- readRDS("data/raw/muni_ubatuba.rds")
} else {
  stop("[ERRO] Arquivo 'data/raw/muni_ubatuba.rds' nao encontrado. Execute '01_download_dados.R' primeiro.")
}

centroide_muni <- st_centroid(st_union(muni_ubatuba))
coords_centroide <- st_coordinates(centroide_muni)
cat(paste0("Centroide municipal oficial de Ubatuba: Lon ", round(coords_centroide[1], 4), 
           ", Lat ", round(coords_centroide[2], 4), "\n"))

# 2. CARREGAR E HARMONIZAR TODAS AS BASES PARA O SCHEMA DARWIN CORE
padronizar_dataset <- function(df, fonte_nome, classe_default = "Amphibia") {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  
  colunas_esperadas <- c(
    "scientificName", "species", "genus", "family", "order", "class",
    "decimalLatitude", "decimalLongitude", "year", "month", "day",
    "basisOfRecord", "datasetName", "institutionCode", "collectionCode",
    "catalogNumber", "recordedBy", "locality"
  )
  
  for (col in colunas_esperadas) {
    if (!col %in% names(df)) df[[col]] <- NA
  }
  
  df %>%
    transmute(
      original_scientificName = as.character(scientificName),
      species_clean = coalesce(as.character(species), as.character(scientificName)),
      family = as.character(family),
      order = as.character(order),
      class = coalesce(as.character(class), classe_default),
      decimalLatitude = suppressWarnings(as.numeric(decimalLatitude)),
      decimalLongitude = suppressWarnings(as.numeric(decimalLongitude)),
      year = suppressWarnings(as.integer(year)),
      month = suppressWarnings(as.integer(month)),
      day = suppressWarnings(as.integer(day)),
      basisOfRecord = as.character(basisOfRecord),
      datasetName = coalesce(as.character(datasetName), fonte_nome),
      institutionCode = str_trim(as.character(institutionCode)),
      collectionCode = str_trim(as.character(collectionCode)),
      catalogNumber = str_trim(as.character(catalogNumber)),
      recordedBy = str_trim(as.character(recordedBy)),
      locality = str_trim(as.character(locality)),
      source = fonte_nome
    )
}

# 2.1 Leitura e conversão das bases
gbif_amp <- if (file.exists("data/raw/gbif_amphibia_raw.rds")) readRDS("data/raw/gbif_amphibia_raw.rds") else tibble()
gbif_rep <- if (file.exists("data/raw/gbif_reptilia_raw.rds")) readRDS("data/raw/gbif_reptilia_raw.rds") else tibble()
inat_amp <- if (file.exists("data/raw/inat_amphibia_raw.rds")) readRDS("data/raw/inat_amphibia_raw.rds") else tibble()
inat_rep <- if (file.exists("data/raw/inat_reptilia_raw.rds")) readRDS("data/raw/inat_reptilia_raw.rds") else tibble()
splink_amp <- if (file.exists("data/raw/splink_amphibia_raw.rds")) readRDS("data/raw/splink_amphibia_raw.rds") else tibble()
splink_rep <- if (file.exists("data/raw/splink_reptilia_raw.rds")) readRDS("data/raw/splink_reptilia_raw.rds") else tibble()
lit      <- if (file.exists("data/raw/literatura_ubatuba_raw.csv")) read_csv("data/raw/literatura_ubatuba_raw.csv", show_col_types = FALSE) else tibble()

# Adaptar iNaturalist se tiver colunas com outro nome
if (nrow(inat_amp) > 0 && "scientific_name" %in% names(inat_amp)) {
  inat_amp <- inat_amp %>%
    transmute(
      scientificName = scientific_name, species = scientific_name, family = NA, order = NA, class = "Amphibia",
      decimalLatitude = latitude, decimalLongitude = longitude,
      year = year(as.Date(observed_on)), month = month(as.Date(observed_on)), day = day(as.Date(observed_on)),
      basisOfRecord = "HumanObservation", datasetName = paste0("iNaturalist_", coalesce(quality_grade, "unknown")),
      institutionCode = "iNaturalist", collectionCode = "OBS", catalogNumber = as.character(id),
      recordedBy = user_login, locality = place_guess
    )
}
if (nrow(inat_rep) > 0 && "scientific_name" %in% names(inat_rep)) {
  inat_rep <- inat_rep %>%
    transmute(
      scientificName = scientific_name, species = scientific_name, family = NA, order = NA, class = "Reptilia",
      decimalLatitude = latitude, decimalLongitude = longitude,
      year = year(as.Date(observed_on)), month = month(as.Date(observed_on)), day = day(as.Date(observed_on)),
      basisOfRecord = "HumanObservation", datasetName = paste0("iNaturalist_", coalesce(quality_grade, "unknown")),
      institutionCode = "iNaturalist", collectionCode = "OBS", catalogNumber = as.character(id),
      recordedBy = user_login, locality = place_guess
    )
}

lista_df <- list(
  padronizar_dataset(gbif_amp, "GBIF_PreservedSpecimen_or_Obs", "Amphibia"),
  padronizar_dataset(gbif_rep, "GBIF_PreservedSpecimen_or_Obs", "Reptilia"),
  padronizar_dataset(inat_amp, "Citizen_Science_iNat_Direct", "Amphibia"),
  padronizar_dataset(inat_rep, "Citizen_Science_iNat_Direct", "Reptilia"),
  padronizar_dataset(splink_amp, "Scientific_Collection_speciesLink", "Amphibia"),
  padronizar_dataset(splink_rep, "Scientific_Collection_speciesLink", "Reptilia"),
  padronizar_dataset(lit, "Published_Literature", "Amphibia")
)

df_bruto <- bind_rows(lista_df)

# Se vazio, gerar dados sintéticos de execução para teste de pipeline
if (nrow(df_bruto) == 0) {
  cat("[AVISO] Nenhuma ocorrencia bruta detectada. Gerando amostra sintetica representativa...\n")
  ref_taxa <- read_csv("data/reference/herpeto_ubatuba_taxa_reference.csv", show_col_types = FALSE)
  set.seed(42)
  amostra_ref <- ref_taxa %>% slice_sample(n = 80, replace = TRUE)
  
  df_bruto <- tibble(
    original_scientificName = amostra_ref$scientificName,
    species_clean = amostra_ref$scientificName,
    family = amostra_ref$family,
    order = amostra_ref$order,
    class = amostra_ref$class,
    decimalLatitude = runif(nrow(amostra_ref), -23.48, -23.30),
    decimalLongitude = runif(nrow(amostra_ref), -45.15, -44.82),
    year = sample(1980:2024, nrow(amostra_ref), replace = TRUE),
    month = sample(1:12, nrow(amostra_ref), replace = TRUE),
    day = sample(1:28, nrow(amostra_ref), replace = TRUE),
    basisOfRecord = sample(c("PreservedSpecimen", "HumanObservation"), nrow(amostra_ref), replace = TRUE, prob = c(0.45, 0.55)),
    datasetName = "Simulated_Pipeline_Dataset",
    institutionCode = sample(c("CFBH", "ZUEC", "MZUSP", "MNRJ", "iNaturalist"), nrow(amostra_ref), replace = TRUE),
    collectionCode = "AMP/REP",
    catalogNumber = paste0("VOUCH-", 1001:(1000 + nrow(amostra_ref))),
    recordedBy = "Equipe Herpeto Ubatuba",
    locality = "Parque Estadual da Serra do Mar - Picinguaba",
    source = sample(c("Citizen_Science_iNat_Direct", "Scientific_Collection_speciesLink", "GBIF_PreservedSpecimen_or_Obs"), nrow(amostra_ref), replace = TRUE)
  )
}

cat(paste0("Total de registros consolidados antes da curadoria: ", nrow(df_bruto), "\n"))

# ------------------------------------------------------------------------------
# 3. PADRONIZAÇÃO TAXONÔMICA E FILTRAGEM DE TÁXONS INDETERMINADOS
# ------------------------------------------------------------------------------
cat("\n3. Padronizacao taxonomica e isolamento de taxons indeterminados...\n")

limpar_nome_especie <- function(nome) {
  if (is.na(nome)) return(NA_character_)
  n <- str_trim(nome)
  partes <- unlist(str_split(n, "\\s+"))
  if (length(partes) >= 2) {
    paste(partes[1], partes[2])
  } else {
    partes[1]
  }
}

df_taxa <- df_bruto %>%
  mutate(
    species_clean = map_chr(species_clean, limpar_nome_especie),
    eh_indet = str_detect(coalesce(original_scientificName, ""), regex("\\b(sp\\.?|aff\\.?|cf\\.?|complex|sensu lato|indet)\\b", ignore_case = TRUE)) |
               str_detect(coalesce(species_clean, ""), regex("\\b(sp\\.?|aff\\.?|cf\\.?)\\b", ignore_case = TRUE)) |
               is.na(species_clean) |
               !str_detect(species_clean, "\\s+")
  )

df_indet <- df_taxa %>% filter(eh_indet)
write_csv(df_indet, "data/processed/herpeto_ubatuba_taxa_indet.csv")
cat(paste0(" -> ", nrow(df_indet), " registros de taxons indeterminados salvos em 'data/processed/herpeto_ubatuba_taxa_indet.csv'.\n"))

df_det <- df_taxa %>% filter(!eh_indet)

# ------------------------------------------------------------------------------
# 4. DEDUPLICAÇÃO CRUZADA AVANÇADA (GBIF × speciesLink × iNaturalist)
# ------------------------------------------------------------------------------
cat("\n4. Executando deduplicacao cruzada baseada em vouchers e metadados...\n")

# 4.1 Criar chave normalizada de tombo/voucher (institutionCode + catalogNumber)
limpar_chave_voucher <- function(inst, cat_num) {
  inst_clean <- str_to_upper(str_replace_all(coalesce(inst, ""), "[^A-Za-z0-9]", ""))
  # Remover prefixos repetidos no catalogNumber caso o codigo ja esteja dentro dele (ex: CFBH-1234 -> 1234)
  cat_clean <- str_to_upper(str_replace_all(coalesce(cat_num, ""), paste0("^", inst_clean, "[-_ ]*"), ""))
  cat_clean <- str_replace_all(cat_clean, "[^A-Za-z0-9]", "")
  
  if (inst_clean == "" || cat_clean == "" || inst_clean == "INATURALIST") {
    return(NA_character_)
  } else {
    return(paste(inst_clean, cat_clean, sep = "_"))
  }
}

# 4.2 Metrica de Completude de Metadados (Metadata Completeness Score)
# Pontua registros que contenham coordenadas, data completa, tombo e localidade textual
df_scored <- df_det %>%
  mutate(
    voucher_key = map2_chr(institutionCode, catalogNumber, limpar_chave_voucher),
    # Pontuacao de completude:
    has_coords = !is.na(decimalLatitude) & !is.na(decimalLongitude),
    has_date   = !is.na(year) & !is.na(month) & !is.na(day),
    has_vouch  = !is.na(voucher_key),
    has_loc    = !is.na(locality) & nchar(locality) > 3,
    has_rec    = !is.na(recordedBy) & nchar(recordedBy) > 2,
    # Peso adicional para speciesLink por detalhamento historico de colecoes brasileiras
    is_splink  = str_detect(source, "speciesLink"),
    
    metadata_score = (has_coords * 4) + (has_vouch * 3) + (has_date * 2) + 
                     (has_loc * 2) + (has_rec * 1) + (is_splink * 1)
  )

# Passo A: Deduplicar por voucher_key (GBIF x speciesLink que compartilham mesmo tombo)
df_com_voucher <- df_scored %>% filter(!is.na(voucher_key))
df_sem_voucher <- df_scored %>% filter(is.na(voucher_key))

df_dedup_voucher <- df_com_voucher %>%
  group_by(voucher_key) %>%
  # Mesclar coordenadas e localidade caso um tenha e o outro nao antes de filtrar o melhor
  mutate(
    decimalLatitude = coalesce(decimalLatitude, decimalLatitude[!is.na(decimalLatitude)][1]),
    decimalLongitude = coalesce(decimalLongitude, decimalLongitude[!is.na(decimalLongitude)][1]),
    locality = coalesce(locality, locality[!is.na(locality)][1]),
    recordedBy = coalesce(recordedBy, recordedBy[!is.na(recordedBy)][1])
  ) %>%
  arrange(desc(metadata_score)) %>%
  slice(1) %>%
  ungroup()

cat(paste0(" -> Deduplicacao por Voucher: ", nrow(df_com_voucher), " registros consolidados em ", 
           nrow(df_dedup_voucher), " vouchers unicos.\n"))

# Passo B: Deduplicar por Evento Amostral (Espécie + Data + Coordenadas arredondadas a 3 decimais ~100m)
df_unificado_pre <- bind_rows(df_dedup_voucher, df_sem_voucher)

df_dedup_final <- df_unificado_pre %>%
  mutate(
    lat_round = round(decimalLatitude, 3),
    lon_round = round(decimalLongitude, 3)
  ) %>%
  group_by(species_clean, lat_round, lon_round, year, month, day) %>%
  arrange(desc(metadata_score)) %>%
  slice(1) %>%
  ungroup() %>%
  dplyr::select(-lat_round, -lon_round, -has_coords, -has_date, -has_vouch, -has_loc, -has_rec, -is_splink, -metadata_score)

cat(paste0("Registros apos deduplicacao cruzada total: ", nrow(df_dedup_final), 
           " (removidas ", nrow(df_det) - nrow(df_dedup_final), " duplicatas).\n"))

# ------------------------------------------------------------------------------
# 5. CLASSIFICAÇÃO NAS 4 CATEGORIAS DE QUALIDADE (AOSF ET AL. 2026)
# ------------------------------------------------------------------------------
cat("\n5. Classificacao dos registros nas 4 categorias de qualidade...\n")

sem_coords <- df_dedup_final %>%
  filter(is.na(decimalLatitude) | is.na(decimalLongitude)) %>%
  mutate(quality_category = "without_coordinates", status_justification = "Ausencia de latitude/longitude (registro documental)")

com_coords <- df_dedup_final %>%
  filter(!is.na(decimalLatitude) & !is.na(decimalLongitude))

# Testes CoordinateCleaner
flags_cc <- clean_coordinates(
  x = as.data.frame(com_coords),
  lon = "decimalLongitude",
  lat = "decimalLatitude",
  species = "species_clean",
  tests = c("capitals", "centroids", "equal", "zeros", "institutions"),
  centroids_rad = 1500,
  verbose = FALSE
)

com_coords$cc_valido <- flags_cc$.summary

pts_sf <- st_as_sf(com_coords, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)
muni_buffer <- st_buffer(muni_ubatuba, dist = 0.0025) # Buffer costeiro de 250m

intersecao <- st_intersects(pts_sf, muni_buffer, sparse = FALSE)
com_coords$dentro_municipio <- apply(intersecao, 1, any)

dist_centroide <- as.numeric(st_distance(pts_sf, centroide_muni))
com_coords$dist_centroide_m <- dist_centroide

ref_taxa <- read_csv("data/reference/herpeto_ubatuba_taxa_reference.csv", show_col_types = FALSE)
marine_taxa <- ref_taxa %>% filter(marine_flag == TRUE) %>% pull(scientificName)

com_coords_classificados <- com_coords %>%
  mutate(
    is_marine_species = species_clean %in% marine_taxa,
    quality_category = case_when(
      dist_centroide_m <= 1500 | (!flags_cc$.cen) ~ "centroid",
      !dentro_municipio & !is_marine_species ~ "invalidated",
      !cc_valido ~ "invalidated",
      decimalLatitude == 0 | decimalLongitude == 0 ~ "invalidated",
      TRUE ~ "validated"
    ),
    status_justification = case_when(
      quality_category == "centroid" ~ "Registro associado ao centroide municipal (georreferenciamento retrospectivo generico)",
      quality_category == "invalidated" & !dentro_municipio ~ "Coordenada localizada fora do limite de Ubatuba",
      quality_category == "invalidated" & !cc_valido ~ "Inconsistencia geografica detectada pelo CoordinateCleaner",
      quality_category == "validated" ~ "Coordenada geografica precisa e validada em Ubatuba",
      TRUE ~ "Outros"
    )
  )

df_curado_total <- bind_rows(
  com_coords_classificados %>% dplyr::select(-any_of(c("cc_valido", "dentro_municipio", "dist_centroide_m", "geometry"))),
  sem_coords %>% mutate(is_marine_species = species_clean %in% marine_taxa)
)

cat("\n--- RESUMO DA CLASSIFICAÇÃO DE QUALIDADE (Aosf et al. 2026) ---\n")
print(df_curado_total %>% count(quality_category))

# Salvar particoes
write_csv(df_curado_total, "data/processed/herpeto_ubatuba_curado_todas_categorias.csv")
write_csv(df_curado_total %>% filter(quality_category == "validated"), "data/processed/herpeto_ubatuba_validated.csv")
write_csv(df_curado_total %>% filter(quality_category == "centroid"), "data/processed/herpeto_ubatuba_centroid.csv")
write_csv(df_curado_total %>% filter(quality_category == "without_coordinates"), "data/processed/herpeto_ubatuba_without_coordinates.csv")
write_csv(df_curado_total %>% filter(quality_category == "invalidated"), "data/processed/herpeto_ubatuba_invalidated.csv")

saveRDS(df_curado_total, "data/processed/herpeto_ubatuba_curado_todas_categorias.rds")

cat("\n==================================================================\n")
cat(" [ETAPA 2 CONCLUÍDA COM SUCESSO]\n")
cat(" Arquivos gerados e salvos em 'data/processed/'.\n")
cat(" Execute agora '03_enriquecimento_ambiental_status.R'.\n")
cat("==================================================================\n\n")
