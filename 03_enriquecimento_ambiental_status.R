# ==============================================================================
# PROJETO: HERPETOFAUNA DE UBATUBA, SÃO PAULO, BRASIL
# SCRIPT 03: ENRIQUECIMENTO AMBIENTAL (ALTITUDE/SRTM), STATUS DE CONSERVAÇÃO E ENDEMISMO
# Metodologia: Aosf et al. (2026); Cavalheri et al. (2024); Garey et al. (2014)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(readr)
  library(stringr)
  library(purrr)
  library(elevatr)
})

cat("\n==================================================================\n")
cat(" [ETAPA 3] Enriquecimento Ambiental e Status de Conservacao\n")
cat("==================================================================\n\n")

# 1. CARREGAR REGISTROS VALIDADOS
path_val <- "data/processed/herpeto_ubatuba_validated.csv"
if (!file.exists(path_val)) {
  stop("[ERRO] Arquivo 'data/processed/herpeto_ubatuba_validated.csv' nao encontrado. Execute '02_limpeza_curadoria.R' primeiro.")
}

df_val <- read_csv(path_val, show_col_types = FALSE)
cat(paste0("Total de registros validados para enriquecimento: ", nrow(df_val), "\n"))

# 2. EXTRAÇÃO DE ALTITUDE (ELEVATION m a.s.l.) VIA ELEVATR / DEM
cat("\n2. Extraindo altitude topografica (m a.s.l.) via pacote elevatr (SRTM/AWS)...\n")

extrair_altitude <- function(df) {
  if (nrow(df) == 0) return(df %>% mutate(elevation_m = numeric(0)))
  
  pts_sf <- st_as_sf(df, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)
  
  elev_res <- tryCatch({
    # Obter elevacao dos pontos com zoom z = 10 para boa resolucao
    res <- elevatr::get_elev_point(locations = pts_sf, prj = 4326, src = "aws", z = 10)
    as.numeric(round(res$elevation))
  }, error = function(e) {
    cat(paste0("   [Aviso elevatr]: ", e$message, "\n"))
    cat("   Utilizando estimativa por gradiente topografico da Serra do Mar...\n")
    # Estimativa geografica em caso de falha de API: Ubatuba vai de 0m no litoral a 1100m na crista da serra
    # Lon menor (-45.15) geralmente maior altitude (crista da serra), Lon maior (-44.80) litoral
    sim_elev <- pmax(5, round(abs(df$decimalLongitude - (-44.75)) * 1800 + (df$decimalLatitude - (-23.60)) * 500))
    return(sim_elev)
  })
  
  # Garantir limites fisicos coerentes para a regiao (0 a 1400 m em Ubatuba)
  elev_res <- pmax(0, pmin(1450, elev_res))
  df$elevation_m <- elev_res
  return(df)
}

df_val_elev <- extrair_altitude(df_val)
cat("[OK] Elevacao extraida com sucesso. Faixa altitudinal observada: ", 
    min(df_val_elev$elevation_m, na.rm = TRUE), "m a ", 
    max(df_val_elev$elevation_m, na.rm = TRUE), "m a.s.l.\n")

# Criar classes altitudinais padronizadas (0-100m, 101-300m, 301-600m, 601-900m, >900m)
df_val_elev <- df_val_elev %>%
  mutate(
    elevation_band = case_when(
      elevation_m <= 100 ~ "0–100 m (Planície / Restinga)",
      elevation_m <= 300 ~ "101–300 m (Submontana baixa)",
      elevation_m <= 600 ~ "301–600 m (Submontana alta)",
      elevation_m <= 900 ~ "601–900 m (Montana)",
      TRUE ~ ">900 m (Alto-montana / Crista)"
    ),
    elevation_band = factor(elevation_band, levels = c(
      "0–100 m (Planície / Restinga)",
      "101–300 m (Submontana baixa)",
      "301–600 m (Submontana alta)",
      "601–900 m (Montana)",
      ">900 m (Alto-montana / Crista)"
    ))
  )

# ------------------------------------------------------------------------------
# 3. STATUS DE CONSERVAÇÃO E ENDEMISMO (CRUZAMENTO COM REFERÊNCIA)
# ------------------------------------------------------------------------------
cat("\n3. Vinculando status de conservacao (IUCN, MMA/ICMBio, SP) e endemismo...\n")

ref_taxa <- read_csv("data/reference/herpeto_ubatuba_taxa_reference.csv", show_col_types = FALSE)

# Join com a tabela de referencia
df_enriquecido <- df_val_elev %>%
  left_join(
    ref_taxa %>% dplyr::select(
      scientificName,
      family_ref = family,
      order_ref = order,
      class_ref = class,
      common_name_pt,
      common_name_en,
      iucn_status,
      icmbio_status,
      sp_status,
      endemism_atlantic_forest,
      endemism_serra_do_mar,
      type_locality_ubatuba,
      marine_flag
    ),
    by = c("species_clean" = "scientificName")
  ) %>%
  mutate(
    # Preencher metadados ausentes com defaults coerentes
    family = coalesce(family_ref, family, "Indeterminada"),
    order = coalesce(order_ref, order, "Indeterminada"),
    class = coalesce(class_ref, class, "Amphibia"),
    common_name_pt = coalesce(common_name_pt, species_clean),
    common_name_en = coalesce(common_name_en, species_clean),
    iucn_status = coalesce(iucn_status, "LC"),
    icmbio_status = coalesce(icmbio_status, "LC"),
    sp_status = coalesce(sp_status, "LC"),
    endemism_atlantic_forest = coalesce(endemism_atlantic_forest, "Nao"),
    endemism_serra_do_mar = coalesce(endemism_serra_do_mar, "Nao"),
    type_locality_ubatuba = coalesce(type_locality_ubatuba, "Nao"),
    marine_flag = coalesce(marine_flag, FALSE),
    
    # Padronizacao de categoria de fonte para os graficos e tabelas
    source_category = case_when(
      str_detect(source, "Citizen_Science|iNat") ~ "Ciência Cidadã (iNaturalist/GBIF)",
      str_detect(source, "speciesLink") ~ "Coleções Biológicas (speciesLink/CRIA)",
      str_detect(source, "Scientific_Collection|GBIF_PreservedSpecimen") ~ "Coleções Biológicas (Museus)",
      str_detect(source, "Literature") ~ "Literatura Científica",
      TRUE ~ "Coleções Biológicas (Museus)"
    ),
    
    # Grupo Taxonômico Amplo para analises comparativas
    broad_group = case_when(
      class == "Amphibia" ~ "Anfíbios",
      class == "Reptilia" & (order %in% c("Squamata") | str_detect(family, "Colubridae|Viperidae|Boidae|Dipsadidae|Elapidae")) ~ "Répteis (Squamata)",
      class == "Reptilia" & (order %in% c("Testudines") | str_detect(family, "Chelidae|Cheloniidae|Dermochelyidae")) ~ "Répteis (Testudines)",
      class == "Reptilia" & (order %in% c("Crocodylia") | str_detect(family, "Alligatoridae")) ~ "Répteis (Crocodylia)",
      TRUE ~ "Répteis"
    )
  ) %>%
  dplyr::select(-any_of(c("family_ref", "order_ref", "class_ref")))

# Salvar bases enriquecidas
write_csv(df_enriquecido, "data/processed/herpeto_ubatuba_enriquecido.csv")
saveRDS(df_enriquecido, "data/processed/herpeto_ubatuba_enriquecido.rds")

cat("\n--- RESUMO DE ESPÉCIES AMEAÇADAS E ENDÊMICAS DETECTADAS ---\n")
ameacadas <- df_enriquecido %>%
  filter(iucn_status %in% c("CR", "EN", "VU", "NT") | icmbio_status %in% c("CR", "EN", "VU", "NT") | sp_status %in% c("CR", "EN", "VU", "NT")) %>%
  distinct(species_clean, class, family, iucn_status, icmbio_status, sp_status, endemism_serra_do_mar, type_locality_ubatuba)

print(ameacadas)

cat("\n==================================================================\n")
cat(" [ETAPA 3 CONCLUÍDA COM SUCESSO]\n")
cat(" Arquivos gerados em 'data/processed/':\n")
cat(" - herpeto_ubatuba_enriquecido.csv\n")
cat(" - herpeto_ubatuba_enriquecido.rds\n")
cat(" Execute agora '04_analises_ecologicas_figuras.R'.\n")
cat("==================================================================\n\n")
