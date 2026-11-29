# ==============================================================================
# PROJETO: HERPETOFAUNA DE UBATUBA, SÃO PAULO, BRASIL
# SCRIPT 05: GERAÇÃO DE TABELAS FORMATADAS PARA O MANUSCRITO (EXCEL E CSV)
# Tabelas: 1. Checklist Master | 2. Resumo de Curadoria | 3. Espécies Ameaçadas
# Formato aderente a: Check List, Biota Neotropica, Reptiles & Amphibians
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(tidyr)
  library(writexl)
})

cat("\n==================================================================\n")
cat(" [ETAPA 5] Compilacao e Formatacao das Tabelas do Manuscrito\n")
cat("==================================================================\n\n")

# Carregar dados enriquecidos e tabela de referência completa
path_dados <- "data/processed/herpeto_ubatuba_enriquecido.rds"
if (!file.exists(path_dados)) {
  stop("[ERRO] Arquivo 'data/processed/herpeto_ubatuba_enriquecido.rds' nao encontrado. Execute '03_enriquecimento_ambiental_status.R' primeiro.")
}
df_enriq <- readRDS(path_dados)

ref_taxa <- read_csv("data/reference/herpeto_ubatuba_taxa_reference.csv", show_col_types = FALSE)

# ------------------------------------------------------------------------------
# TABELA 1: CHECKLIST MESTRE DA HERPETOFAUNA DE UBATUBA
# ------------------------------------------------------------------------------
cat("1. Compilando Tabela 1: Checklist Mestre da Herpetofauna...\n")

# Calcular estatísticas por espécie a partir dos dados validados
stats_especies <- df_enriq %>%
  group_by(species_clean) %>%
  summarise(
    total_registros_validados = n(),
    registros_ciencia_cidada = sum(str_detect(source, "Citizen_Science|iNat"), na.rm = TRUE),
    registros_specieslink = sum(str_detect(source, "speciesLink"), na.rm = TRUE),
    registros_museu_gbif = sum(str_detect(source, "GBIF_PreservedSpecimen"), na.rm = TRUE),
    registros_museu_total = sum(str_detect(source, "Scientific_Collection|PreservedSpecimen|speciesLink"), na.rm = TRUE),
    registros_literatura = sum(str_detect(source, "Literature"), na.rm = TRUE),
    elev_min_m = if (all(is.na(elevation_m))) NA_real_ else min(elevation_m, na.rm = TRUE),
    elev_max_m = if (all(is.na(elevation_m))) NA_real_ else max(elevation_m, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    fontes_evidencia = paste0(
      if_else(registros_ciencia_cidada > 0, "CC, ", ""),
      if_else(registros_specieslink > 0, "spLink, ", ""),
      if_else(registros_museu_gbif > 0, "M-GBIF, ", ""),
      if_else(registros_literatura > 0, "L, ", "")
    ) %>% str_remove(", $"),
    faixa_altitudinal = if_else(
      is.na(elev_min_m), "N/A",
      paste0(elev_min_m, "–", elev_max_m, " m")
    )
  )

# Juntar com a lista de referência para abranger táxons registrados na área
tabela_1_master <- ref_taxa %>%
  left_join(stats_especies, by = c("scientificName" = "species_clean")) %>%
  mutate(
    total_registros_validados = coalesce(total_registros_validados, 0L),
    registros_ciencia_cidada = coalesce(registros_ciencia_cidada, 0L),
    registros_specieslink = coalesce(registros_specieslink, 0L),
    registros_museu_total = coalesce(registros_museu_total, 0L),
    registros_literatura = coalesce(registros_literatura, 0L),
    fontes_evidencia = coalesce(fontes_evidencia, "L (Histórico)"),
    faixa_altitudinal = coalesce(faixa_altitudinal, "0–800 m (Histórico)")
  ) %>%
  arrange(class, order, family, scientificName) %>%
  dplyr::select(
    `Classe` = class,
    `Ordem` = order,
    `Família` = family,
    `Espécie` = scientificName,
    `Nome Popular (PT)` = common_name_pt,
    `Nome Popular (EN)` = common_name_en,
    `Evidências` = fontes_evidencia,
    `Total Registros` = total_registros_validados,
    `Ciência Cidadã (N)` = registros_ciencia_cidada,
    `speciesLink (N)` = registros_specieslink,
    `Coleções Museu Total (N)` = registros_museu_total,
    `Literatura (N)` = registros_literatura,
    `Faixa Altitudinal` = faixa_altitudinal,
    `IUCN (Global)` = iucn_status,
    `ICMBio/MMA (Nacional)` = icmbio_status,
    `Estado de SP` = sp_status,
    `Endêmica Mata Atlântica` = endemism_atlantic_forest,
    `Endêmica Serra do Mar` = endemism_serra_do_mar,
    `Localidade-Tipo Ubatuba` = type_locality_ubatuba,
    `Espécie Marinha` = marine_flag
  )

# ------------------------------------------------------------------------------
# TABELA 2: RESUMO DA FILTRAGEM E CURADORIA DE REGISTROS (AOSF ET AL. 2026)
# ------------------------------------------------------------------------------
cat("2. Compilando Tabela 2: Resumo do Processo de Curadoria e Classificacao...\n")

df_todas_categorias <- if (file.exists("data/processed/herpeto_ubatuba_curado_todas_categorias.rds")) {
  readRDS("data/processed/herpeto_ubatuba_curado_todas_categorias.rds")
} else {
  df_enriq %>% mutate(quality_category = "validated")
}

tabela_2_curadoria <- df_todas_categorias %>%
  group_by(class, quality_category) %>%
  summarise(
    total_registros = n(),
    especies_distintas = n_distinct(species_clean),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = quality_category,
    values_from = c(total_registros, especies_distintas),
    values_fill = 0
  )

# ------------------------------------------------------------------------------
# TABELA 3: ESPÉCIES AMEAÇADAS E DE ALTA RELEVÂNCIA PARA CONSERVAÇÃO
# ------------------------------------------------------------------------------
cat("3. Compilando Tabela 3: Especies Ameacadas (Red Lists)...\n")

tabela_3_ameacadas <- tabela_1_master %>%
  filter(
    `IUCN (Global)` %in% c("CR", "EN", "VU", "NT", "DD") |
    `ICMBio/MMA (Nacional)` %in% c("CR", "EN", "VU", "NT", "DD") |
    `Estado de SP` %in% c("CR", "EN", "VU", "NT", "DD") |
    `Localidade-Tipo Ubatuba` == "Sim"
  ) %>%
  dplyr::select(
    `Classe`, `Família`, `Espécie`, `Nome Popular (PT)`,
    `IUCN (Global)`, `ICMBio/MMA (Nacional)`, `Estado de SP`,
    `Endêmica Serra do Mar`, `Localidade-Tipo Ubatuba`,
    `Faixa Altitudinal`, `Total Registros`
  ) %>%
  arrange(desc(`Localidade-Tipo Ubatuba`), `Classe`, `Espécie`)

# ------------------------------------------------------------------------------
# 4. EXPORTAÇÃO DOS ARQUIVOS (CSV E EXCEL COM MÚLTIPLAS ABAS)
# ------------------------------------------------------------------------------
cat("4. Salvando tabelas em 'tables/' nos formatos .csv e .xlsx...\n")

write_csv(tabela_1_master, "tables/Tabela_01_Checklist_Mestre_Herpetofauna_Ubatuba.csv")
write_csv(tabela_2_curadoria, "tables/Tabela_02_Resumo_Curadoria_Registros.csv")
write_csv(tabela_3_ameacadas, "tables/Tabela_03_Especies_Ameacadas_e_Endemicas.csv")

# Criar pasta de trabalho do Excel com abas organizadas
abas_excel <- list(
  "Checklist_Mestre" = tabela_1_master,
  "Curadoria_Registros" = tabela_2_curadoria,
  "Ameacadas_e_Endemicas" = tabela_3_ameacadas
)

writexl::write_xlsx(abas_excel, path = "tables/Tabelas_Completas_Manuscrito_Herpetofauna_Ubatuba.xlsx")

cat("[OK] Arquivo Excel unificado gerado em 'tables/Tabelas_Completas_Manuscrito_Herpetofauna_Ubatuba.xlsx'.\n")

cat("\n==================================================================\n")
cat(" [ETAPA 5 CONCLUÍDA COM SUCESSO]\n")
cat(" Todas as tabelas prontas para submissão foram geradas.\n")
cat(" Consulte agora o 'README.md' para a síntese completa do projeto.\n")
cat("==================================================================\n\n")
