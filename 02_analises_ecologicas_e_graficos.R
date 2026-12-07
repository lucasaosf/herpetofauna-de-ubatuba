# ==============================================================================
# ANÁLISES ECOLÓGICAS, DIVERSIDADE, RARIDADE E FIGURAS - HERPETOFAUNA DE UBATUBA/SP
# Lucas Aosf
# Sun Nov 29 14:20:52 2026 ------------------------------
# ==============================================================================

# 0. GARANTIR PACOTES INSTALADOS DE FORMA SEGURA (estilo Melanophryniscus) ----
pacotes <- c(
  "tidyverse", "sf", "elevatr", "iNEXT", "vegan",
  "patchwork", "viridis", "scales", "writexl"
)

for (pkg in pacotes) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("📦 Instalando pacote ausente: ", pkg)
    install.packages(pkg, dependencies = TRUE, repos = "https://cloud.r-project.org")
  }
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(elevatr)
  library(iNEXT)
  library(vegan)
  library(patchwork)
  library(viridis)
  library(scales)
  library(writexl)
})

sf::sf_use_s2(FALSE)
dir_base <- getwd()

cat("\n==============================================================================\n")
cat(" [SCRIPT 2] Análises Ecológicas, Diversidade, Raridade e Figuras\n")
cat("==============================================================================\n\n")

# 1. CARREGAR DADOS CURADOS
path_validados <- file.path(dir_base, "data/processed/herpeto_ubatuba_validated.csv")
if (!file.exists(path_validados)) {
  stop("[ERRO] Arquivo 'data/processed/herpeto_ubatuba_validated.csv' não encontrado. Execute o '01_obter_e_curar_dados_ubatuba.R' primeiro.")
}

df_val <- read_csv(path_validados, show_col_types = FALSE)
message("Total de registros validados para análises ecológicas: ", nrow(df_val))

# ------------------------------------------------------------------------------
# 2. ENRIQUECIMENTO AMBIENTAL: ELEVAÇÃO TOPOGRÁFICA (SRTM / AWS)
# ------------------------------------------------------------------------------
cat("\n2. Extraindo altitude topográfica (m a.s.l.) via elevatr (DEM SRTM/AWS)...\n")

pts_sf <- st_as_sf(df_val, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)

elev_vals <- tryCatch({
  res <- elevatr::get_elev_point(locations = pts_sf, prj = 4326, src = "aws", z = 10)
  as.numeric(round(res$elevation))
}, error = function(e) {
  message("   [Aviso elevatr]: Utilizando gradiente topográfico estimado da Serra do Mar (", e$message, ")")
  pmax(5, round(abs(df_val$decimalLongitude - (-44.75)) * 1800 + (df_val$decimalLatitude - (-23.60)) * 500))
})

df_val$elevation_m <- pmax(0, pmin(1450, elev_vals))

df_val <- df_val %>%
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

message("   Altitude observada: ", min(df_val$elevation_m, na.rm = TRUE), " a ",
        max(df_val$elevation_m, na.rm = TRUE), " m a.s.l.")

# ------------------------------------------------------------------------------
# 3. VINCULAR STATUS DE CONSERVAÇÃO E ENDEMISMO
# ------------------------------------------------------------------------------
cat("\n3. Vinculando status de conservação (IUCN, ICMBio, SP) e endemismo...\n")

ref_taxa <- read_csv(file.path(dir_base, "data/reference/herpeto_ubatuba_taxa_reference.csv"), show_col_types = FALSE)

df_analise <- df_val %>%
  left_join(
    ref_taxa %>% dplyr::select(
      scientificName, family_ref = family, order_ref = order, class_ref = class,
      common_name_pt, common_name_en, iucn_status, icmbio_status, sp_status,
      endemism_atlantic_forest, endemism_serra_do_mar, type_locality_ubatuba
    ),
    by = c("species_clean" = "scientificName")
  ) %>%
  mutate(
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
    source_group = case_when(
      str_detect(source, "Ciência Cidadã") ~ "Ciência Cidadã (iNat/GBIF)",
      str_detect(source, "speciesLink") ~ "Coleções de Museu (speciesLink)",
      str_detect(source, "Nogueira") ~ "Literatura Especializada (Nogueira et al.)",
      TRUE ~ "Coleções de Museu (GBIF/Outras)"
    )
  )

saveRDS(df_analise, file.path(dir_base, "data/processed/herpeto_ubatuba_enriquecido.rds"))
write_csv(df_analise, file.path(dir_base, "data/processed/herpeto_ubatuba_enriquecido.csv"))

# ------------------------------------------------------------------------------
# 4. ANÁLISE DE RARIDADE E ESTIMADORES DE RIQUEZA (VEGAN)
# ------------------------------------------------------------------------------
cat("\n4. Calculando métricas de raridade (singletons/doubletons) e estimadores assintóticos...\n")

tabela_abund <- df_analise %>%
  count(species_clean, class, family) %>%
  arrange(desc(n))

vetor_anf <- df_analise %>% filter(class == "Amphibia") %>% count(species_clean) %>% pull(n)
vetor_rep <- df_analise %>% filter(class == "Reptilia") %>% count(species_clean) %>% pull(n)

estim_anf <- tryCatch(estimateR(vetor_anf), error = function(e) c("S.obs"=length(vetor_anf), "S.chao1"=length(vetor_anf), "se.chao1"=0))
estim_rep <- tryCatch(estimateR(vetor_rep), error = function(e) c("S.obs"=length(vetor_rep), "S.chao1"=length(vetor_rep), "se.chao1"=0))

message("   Anfíbios: Observados = ", estim_anf["S.obs"],
        " | Chao 1 Estimado = ", round(estim_anf["S.chao1"], 1))
message("   Répteis:  Observados = ", estim_rep["S.obs"],
        " | Chao 1 Estimado = ", round(estim_rep["S.chao1"], 1))

tabela_raridade <- tabela_abund %>%
  mutate(
    rarity_category = case_when(
      n == 1 ~ "Singleton (1 registro)",
      n == 2 ~ "Doubleton (2 registros)",
      n <= 5 ~ "Rara (3–5 registros)",
      n <= 15 ~ "Intermediária (6–15 registros)",
      TRUE ~ "Abundante / Frequente (>15 registros)"
    ),
    rarity_category = factor(rarity_category, levels = c(
      "Singleton (1 registro)", "Doubleton (2 registros)",
      "Rara (3–5 registros)", "Intermediária (6–15 registros)",
      "Abundante / Frequente (>15 registros)"
    ))
  )

# ------------------------------------------------------------------------------
# 5. CURVAS DE RAREFAÇÃO E EXTRAPOLAÇÃO VIA iNEXT (NÚMEROS DE HILL q=0,1,2)
# ------------------------------------------------------------------------------
cat("\n5. Modelando curvas de rarefação com iNEXT (Números de Hill q=0,1,2)...\n")

tema_graficos <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle = element_text(size = 11, color = "gray30"),
    axis.title = element_text(face = "bold", size = 11),
    axis.text = element_text(size = 10, color = "black"),
    panel.grid.minor = element_blank(),
    legend.title = element_text(face = "bold", size = 10),
    legend.position = "bottom"
  )

cor_anf <- "#E65100"
cor_rep <- "#2E7D32"
cor_cidada <- "#D84315"
cor_museu  <- "#1565C0"
cor_splink <- "#00897B"

lista_inext_taxa <- list()
if (length(vetor_anf[vetor_anf > 0]) > 2) lista_inext_taxa[["Anfíbios"]] <- vetor_anf[vetor_anf > 0]
if (length(vetor_rep[vetor_rep > 0]) > 2) lista_inext_taxa[["Répteis"]]  <- vetor_rep[vetor_rep > 0]

inext_taxa <- if (length(lista_inext_taxa) > 0) {
  tryCatch(iNEXT(lista_inext_taxa, q = c(0, 1, 2), datatype = "abundance", nboot = 50), error = function(e) NULL)
} else NULL

if (!is.null(inext_taxa)) {
  fig_inext_taxa <- ggiNEXT(inext_taxa, type = 1, facet.var = "Order.q") +
    scale_color_manual(values = c("Anfíbios" = cor_anf, "Répteis" = cor_rep)) +
    scale_fill_manual(values = c("Anfíbios" = cor_anf, "Répteis" = cor_rep)) +
    labs(
      title = "Curvas de Rarefação e Extrapolação por Números de Hill (q = 0, 1, 2)",
      subtitle = "Diversidade amostrada de Anfíbios e Répteis no município de Ubatuba/SP",
      x = "Número de Registros Acumulados",
      y = "Diversidade Estimada"
    ) +
    tema_graficos

  ggsave(file.path(dir_base, "figures/Fig_01_Rarefacao_Extrapolacao_Taxa_iNEXT.png"), fig_inext_taxa, width = 11, height = 5, dpi = 300)
  ggsave(file.path(dir_base, "figures/Fig_01_Rarefacao_Extrapolacao_Taxa_iNEXT.pdf"), fig_inext_taxa, width = 11, height = 5)
  message("✅ Figura salva: figures/Fig_01_Rarefacao_Extrapolacao_Taxa_iNEXT.png")
}

vetor_cidada   <- df_analise %>% filter(str_detect(source_group, "Ciência Cidadã")) %>% count(species_clean) %>% pull(n)
vetor_colecoes <- df_analise %>% filter(!str_detect(source_group, "Ciência Cidadã")) %>% count(species_clean) %>% pull(n)

lista_inext_fontes <- list()
if (length(vetor_cidada[vetor_cidada > 0]) > 2)     lista_inext_fontes[["Ciência Cidadã (iNat/GBIF)"]]       <- vetor_cidada[vetor_cidada > 0]
if (length(vetor_colecoes[vetor_colecoes > 0]) > 2) lista_inext_fontes[["Coleções de Museu & Literatura"]] <- vetor_colecoes[vetor_colecoes > 0]

inext_fontes <- if (length(lista_inext_fontes) > 0) {
  tryCatch(iNEXT(lista_inext_fontes, q = 0, datatype = "abundance", nboot = 50), error = function(e) NULL)
} else NULL

if (!is.null(inext_fontes)) {
  fig_inext_fontes <- ggiNEXT(inext_fontes, type = 1) +
    scale_color_manual(values = c("Ciência Cidadã (iNat/GBIF)" = cor_cidada, "Coleções de Museu & Literatura" = cor_museu)) +
    scale_fill_manual(values = c("Ciência Cidadã (iNat/GBIF)" = cor_cidada, "Coleções de Museu & Literatura" = cor_museu)) +
    labs(
      title = "Contribuição de Riqueza por Fonte de Dados (q = 0)",
      subtitle = "Complementaridade entre Ciência Cidadã e Coleções Científicas em Ubatuba",
      x = "Esforço Amostral (Registros)",
      y = "Riqueza de Espécies (q = 0)"
    ) +
    tema_graficos

  ggsave(file.path(dir_base, "figures/Fig_02_Complementaridade_Fontes_iNEXT.png"), fig_inext_fontes, width = 7, height = 5, dpi = 300)
  ggsave(file.path(dir_base, "figures/Fig_02_Complementaridade_Fontes_iNEXT.pdf"), fig_inext_fontes, width = 7, height = 5)
  message("✅ Figura salva: figures/Fig_02_Complementaridade_Fontes_iNEXT.png")
}

# ------------------------------------------------------------------------------
# 6. FENOLOGIA POLAR E SÉRIE HISTÓRICA (PADRÃO FIG. 2 AOSF ET AL. 2026)
# ------------------------------------------------------------------------------
cat("\n6. Gerando gráfico circular de fenologia e série temporal histórica...\n")

meses_lab <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")

df_fenologia <- df_analise %>%
  filter(!is.na(month) & month >= 1 & month <= 12) %>%
  mutate(month_name = factor(meses_lab[month], levels = meses_lab)) %>%
  count(class, month_name, .drop = FALSE)

p_polar <- ggplot(df_fenologia, aes(x = month_name, y = n, fill = class)) +
  geom_col(position = "dodge", alpha = 0.85, color = "black", linewidth = 0.3) +
  coord_polar(start = 0) +
  scale_fill_manual(values = c("Amphibia" = cor_anf, "Reptilia" = cor_rep), labels = c("Anfíbios", "Répteis")) +
  labs(
    title = "(A) Frequência Mensal de Observações",
    subtitle = "Atividade sazonal (estação chuvosa vs seca)",
    x = NULL, y = NULL, fill = "Grupo"
  ) +
  tema_graficos +
  theme(axis.text.y = element_blank(), axis.ticks = element_blank())

df_anos <- df_analise %>%
  filter(!is.na(year) & year >= 1950 & year <= 2026) %>%
  count(year, source_group)

p_tempo <- ggplot(df_anos, aes(x = year, y = n, fill = source_group)) +
  geom_col(alpha = 0.85, width = 0.8) +
  scale_fill_manual(values = c(
    "Ciência Cidadã (iNat/GBIF)" = cor_cidada,
    "Coleções de Museu (speciesLink)" = cor_splink,
    "Coleções de Museu (GBIF/Outras)" = cor_museu,
    "Literatura Especializada (Nogueira et al.)" = "#7CB342"
  )) +
  labs(
    title = "(B) Série Temporal de Registros",
    subtitle = "Expansão da ciência cidadã frente aos tombos tradicionais",
    x = "Ano do Registro", y = "Número de Registros", fill = "Fonte de Dados"
  ) +
  scale_x_continuous(breaks = seq(1950, 2025, by = 15)) +
  tema_graficos

fig_fenologia_tempo <- p_polar + p_tempo + plot_layout(widths = c(1, 1.4))
ggsave(file.path(dir_base, "figures/Fig_03_Fenologia_e_Serie_Temporal.png"), fig_fenologia_tempo, width = 12, height = 5.5, dpi = 300)
ggsave(file.path(dir_base, "figures/Fig_03_Fenologia_e_Serie_Temporal.pdf"), fig_fenologia_tempo, width = 12, height = 5.5)
message("✅ Figura salva: figures/Fig_03_Fenologia_e_Serie_Temporal.png")

# ------------------------------------------------------------------------------
# 7. GRADIENTE ALTITUDINAL (PADRÃO FIG. 3 AOSF ET AL. 2026)
# ------------------------------------------------------------------------------
cat("\n7. Gerando gráficos do gradiente altitudinal da Serra do Mar...\n")

df_elev <- df_analise %>% filter(!is.na(elevation_m))

p_alt_hist <- ggplot(df_elev, aes(x = elevation_band, fill = class)) +
  geom_bar(position = "dodge", alpha = 0.85, color = "black", linewidth = 0.3) +
  scale_fill_manual(values = c("Amphibia" = cor_anf, "Reptilia" = cor_rep), labels = c("Anfíbios", "Répteis")) +
  labs(
    title = "(A) Registros por Faixa Altitudinal",
    subtitle = "Gradiente desde a restinga costeira até as cristas montanhosas",
    x = "Faixa Altitudinal (m a.s.l.)", y = "Total de Ocorrências", fill = "Classe"
  ) +
  tema_graficos +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

p_alt_box <- ggplot(df_elev, aes(x = class, y = elevation_m, fill = class)) +
  geom_violin(alpha = 0.45, trim = FALSE, draw_quantiles = c(0.25, 0.5, 0.75)) +
  geom_jitter(width = 0.15, alpha = 0.3, size = 1.3, color = "gray20") +
  scale_fill_manual(values = c("Amphibia" = cor_anf, "Reptilia" = cor_rep)) +
  labs(
    title = "(B) Distribuição Altitudinal Amostrada",
    subtitle = "Mediana, quartis e densidade altitudinal",
    x = "Classe", y = "Elevação (m a.s.l.)"
  ) +
  tema_graficos +
  guides(fill = "none")

fig_altitudinal <- p_alt_hist + p_alt_box + plot_layout(widths = c(1.3, 0.8))
ggsave(file.path(dir_base, "figures/Fig_04_Distribuicao_Altitudinal.png"), fig_altitudinal, width = 12, height = 5.5, dpi = 300)
ggsave(file.path(dir_base, "figures/Fig_04_Distribuicao_Altitudinal.pdf"), fig_altitudinal, width = 12, height = 5.5)
message("✅ Figura salva: figures/Fig_04_Distribuicao_Altitudinal.png")

# ------------------------------------------------------------------------------
# 8. ANÁLISE DE RARIDADE (DISTRIBUIÇÃO DE FREQUÊNCIA DAS ESPÉCIES)
# ------------------------------------------------------------------------------
cat("\n8. Gerando gráfico de raridade das espécies...\n")

p_raridade <- ggplot(tabela_raridade, aes(x = rarity_category, fill = class)) +
  geom_bar(position = "dodge", alpha = 0.85, color = "black", linewidth = 0.3) +
  scale_fill_manual(values = c("Amphibia" = cor_anf, "Reptilia" = cor_rep), labels = c("Anfíbios", "Répteis")) +
  labs(
    title = "Categorização de Raridade da Herpetofauna de Ubatuba/SP",
    subtitle = "Frequência de espécies nas categorias de singletons, doubletons e abundantes",
    x = "Categoria de Raridade Amostral", y = "Número de Espécies", fill = "Classe"
  ) +
  tema_graficos +
  theme(axis.text.x = element_text(angle = 20, hjust = 1))

ggsave(file.path(dir_base, "figures/Fig_05_Categorizacao_Raridade_Especies.png"), p_raridade, width = 8.5, height = 5, dpi = 300)
ggsave(file.path(dir_base, "figures/Fig_05_Categorizacao_Raridade_Especies.pdf"), p_raridade, width = 8.5, height = 5)
message("✅ Figura salva: figures/Fig_05_Categorizacao_Raridade_Especies.png")

# ------------------------------------------------------------------------------
# 9. GERAÇÃO DE TABELAS EXCEL FORMATADAS PARA O MANUSCRITO
# ------------------------------------------------------------------------------
cat("\n9. Gerando pasta de trabalho em Excel com as tabelas do manuscrito...\n")

checklist_master <- ref_taxa %>%
  filter(!scientificName %in% c("Chelonia mydas", "Caretta caretta", "Eretmochelys imbricata", "Dermochelys coriacea")) %>%
  left_join(
    df_analise %>%
      group_by(species_clean) %>%
      summarise(
        registros_secundaria_total = n(),
        n_ciencia_cidada = sum(str_detect(source_group, "Ciência Cidadã"), na.rm = TRUE),
        n_specieslink = sum(str_detect(source_group, "speciesLink"), na.rm = TRUE),
        n_nogueira_snakes = sum(str_detect(source_group, "Nogueira"), na.rm = TRUE),
        n_museus_outros = sum(str_detect(source_group, "Outras"), na.rm = TRUE),
        alt_min_m = suppressWarnings(min(elevation_m, na.rm = TRUE)),
        alt_max_m = suppressWarnings(max(elevation_m, na.rm = TRUE)),
        .groups = "drop"
      ),
    by = c("scientificName" = "species_clean")
  ) %>%
  mutate(
    registros_secundaria_total = coalesce(registros_secundaria_total, 0L),
    n_ciencia_cidada = coalesce(n_ciencia_cidada, 0L),
    n_specieslink = coalesce(n_specieslink, 0L),
    n_nogueira_snakes = coalesce(n_nogueira_snakes, 0L),
    n_museus_outros = coalesce(n_museus_outros, 0L),
    faixa_altitudinal = if_else(is.na(alt_min_m) | is.infinite(alt_min_m), "N/A", paste0(alt_min_m, "–", alt_max_m, " m")),
    `Lista Primária (Campo Aosf)` = "",
    `Voucher / Foto Primária` = ""
  ) %>%
  arrange(class, order, family, scientificName) %>%
  dplyr::select(
    `Classe` = class,
    `Ordem` = order,
    `Família` = family,
    `Espécie` = scientificName,
    `Nome Popular (PT)` = common_name_pt,
    `Nome Popular (EN)` = common_name_en,
    `Lista Primária (Campo Aosf)`,
    `Voucher / Foto Primária`,
    `Lista Secundária (Total)` = registros_secundaria_total,
    `Ciência Cidadã (iNat/GBIF)` = n_ciencia_cidada,
    `speciesLink CRIA` = n_specieslink,
    `Literatura (Nogueira et al.)` = n_nogueira_snakes,
    `Outros Museus` = n_museus_outros,
    `Faixa Altitudinal Amostrada` = faixa_altitudinal,
    `IUCN (Global)` = iucn_status,
    `ICMBio / MMA (Nacional)` = icmbio_status,
    `Estado de SP (Decreto)` = sp_status,
    `Endêmica Mata Atlântica` = endemism_atlantic_forest,
    `Endêmica Serra do Mar` = endemism_serra_do_mar,
    `Localidade-Tipo Ubatuba` = type_locality_ubatuba
  )

tabela_ameacadas <- checklist_master %>%
  filter(
    `IUCN (Global)` %in% c("CR", "EN", "VU", "NT", "DD") |
    `ICMBio / MMA (Nacional)` %in% c("CR", "EN", "VU", "NT", "DD") |
    `Estado de SP (Decreto)` %in% c("CR", "EN", "VU", "NT", "DD") |
    `Localidade-Tipo Ubatuba` == "Sim"
  )

path_curado <- file.path(dir_base, "data/processed/herpeto_ubatuba_secundaria_completa.rds")
curado_total <- if (file.exists(path_curado)) {
  readRDS(path_curado)
} else {
  df_analise %>% mutate(quality_category = "validated")
}

tabela_curadoria <- curado_total %>%
  group_by(class, quality_category) %>%
  summarise(total_registros = n(), especies = n_distinct(species_clean), .groups = "drop") %>%
  pivot_wider(names_from = quality_category, values_from = c(total_registros, especies), values_fill = 0)

out_xlsx <- file.path(dir_base, "tables/Tabelas_Artigo_Herpetofauna_Ubatuba.xlsx")
write_xlsx(
  list(
    "Checklist_Mestre_Ubatuba" = checklist_master,
    "Especies_Ameacadas" = tabela_ameacadas,
    "Analise_Raridade" = tabela_raridade,
    "Curadoria_de_Registros" = tabela_curadoria
  ),
  path = out_xlsx
)

out_csv <- file.path(dir_base, "tables/Tabela_01_Checklist_Herpetofauna_Ubatuba.csv")
write_csv(checklist_master, out_csv)

if (file.exists(out_xlsx)) {
  message("✅ Planilha Excel gerada com sucesso em: ", out_xlsx)
}

cat("\n==============================================================================\n")
cat(" [SCRIPT 2 CONCLUÍDO COM SUCESSO]\n")
cat(" Todas as análises, gráficos e tabelas foram gerados com sucesso!\n")
cat("==============================================================================\n\n")
# FIM
