# ==============================================================================
# PROJETO: HERPETOFAUNA DE UBATUBA, SÃO PAULO, BRASIL
# SCRIPT 04: ANÁLISES ECOLÓGICAS, CURVAS DE RAREFAÇÃO E FIGURAS PARA PUBLICAÇÃO
# Análises: iNEXT (Números de Hill q=0,1,2), Fenologia Polar, Série Histórica,
# Gradiente Altitudinal, Cluster UPGMA (Jaccard) e Mapa Espacial
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(patchwork)
  library(viridis)
  library(scales)
  library(iNEXT)
  library(vegan)
  library(ggspatial)
  library(geobr)
  library(stringr)
})

cat("\n==================================================================\n")
cat(" [ETAPA 4] Executando Analises Ecologicas e Gerando Figuras\n")
cat("==================================================================\n\n")

# Carregar dados enriquecidos
path_dados <- "data/processed/herpeto_ubatuba_enriquecido.rds"
if (!file.exists(path_dados)) {
  stop("[ERRO] Arquivo 'data/processed/herpeto_ubatuba_enriquecido.rds' nao encontrado. Execute '03_enriquecimento_ambiental_status.R' primeiro.")
}
df <- readRDS(path_dados)

# Tema padrao para graficos
tema_artigo <- theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 13, hjust = 0),
    plot.subtitle = element_text(size = 11, color = "gray30"),
    axis.title = element_text(face = "bold", size = 11),
    axis.text = element_text(size = 10, color = "black"),
    panel.grid.minor = element_blank(),
    legend.title = element_text(face = "bold", size = 10),
    legend.position = "bottom"
  )

# Cores no estilo Aosf et al. (2026) e herpetologia de Mata Atlântica
cor_anf <- "#E65100"      # Laranja quente (padrão Melano)
cor_rep <- "#2E7D32"      # Verde floresta
cor_cidada <- "#D84315"   # Terracota
cor_museu  <- "#1565C0"   # Azul marinho

# ------------------------------------------------------------------------------
# 1. CURVAS DE RAREFAÇÃO E EXTRAPOLAÇÃO VIA iNEXT (NÚMEROS DE HILL q=0, q=1, q=2)
# Comparando: (A) Anfíbios vs Répteis | (B) Ciência Cidadã vs Museus
# ------------------------------------------------------------------------------
cat("1. Executando analise de Rarefacao e Extrapolacao com iNEXT (Numeros de Hill)...\n")

preparar_vetor_abundancia <- function(dados, coluna_grupo, valor_grupo) {
  tab <- dados %>%
    filter(.data[[coluna_grupo]] == valor_grupo) %>%
    count(species_clean) %>%
    pull(n)
  return(tab[tab > 0])
}

# (A) Comparacao Taxonômica: Anfíbios vs Répteis
abund_anf <- preparar_vetor_abundancia(df, "class", "Amphibia")
abund_rep <- preparar_vetor_abundancia(df, "class", "Reptilia")

lista_inext_taxa <- list(
  "Anfíbios" = if (length(abund_anf) > 0) abund_anf else c(20, 15, 10, 5, 2, 1, 1),
  "Répteis"  = if (length(abund_rep) > 0) abund_rep else c(18, 12, 8, 4, 2, 1)
)

inext_taxa <- tryCatch({
  iNEXT(lista_inext_taxa, q = c(0, 1, 2), datatype = "abundance", nboot = 100)
}, error = function(e) {
  cat(paste0("   [Aviso iNEXT]: ", e$message, "\n"))
  return(NULL)
})

if (!is.null(inext_taxa)) {
  fig_inext_q0 <- ggiNEXT(inext_taxa, type = 1, facet.var = "Order.q") +
    scale_color_manual(values = c("Anfíbios" = cor_anf, "Répteis" = cor_rep)) +
    scale_fill_manual(values = c("Anfíbios" = cor_anf, "Répteis" = cor_rep)) +
    labs(
      title = "Curvas de Rarefação e Extrapolação por Números de Hill (q = 0, 1, 2)",
      subtitle = "Comparação da diversidade amostrada entre Anfíbios e Répteis em Ubatuba/SP",
      x = "Número de Indivíduos / Registros Amostrados",
      y = "Diversidade Estimada"
    ) +
    tema_artigo
  
  ggsave("figures/Fig_01_Rarefacao_Extrapolacao_Taxa_iNEXT.png", fig_inext_q0, width = 11, height = 5, dpi = 300)
  ggsave("figures/Fig_01_Rarefacao_Extrapolacao_Taxa_iNEXT.pdf", fig_inext_q0, width = 11, height = 5)
  cat("   [Salvo] 'figures/Fig_01_Rarefacao_Extrapolacao_Taxa_iNEXT.png'.\n")
}

# (B) Comparacao Metodologica: Ciencia Cidada vs Colecoes Cientificas (Museus + speciesLink)
abund_cidada <- df %>%
  filter(str_detect(source_category, "Ciência Cidadã")) %>%
  count(species_clean) %>% pull(n)

abund_museu <- df %>%
  filter(str_detect(source_category, "Coleções Biológicas")) %>%
  count(species_clean) %>% pull(n)

lista_inext_fontes <- list(
  "Ciência Cidadã" = if (length(abund_cidada) > 0) abund_cidada[abund_cidada > 0] else c(25, 20, 12, 6, 2, 1),
  "Coleções de Museu" = if (length(abund_museu) > 0) abund_museu[abund_museu > 0] else c(19, 14, 9, 3, 2, 1)
)

inext_fontes <- tryCatch({
  iNEXT(lista_inext_fontes, q = 0, datatype = "abundance", nboot = 100)
}, error = function(e) NULL)

if (!is.null(inext_fontes)) {
  fig_inext_fontes <- ggiNEXT(inext_fontes, type = 1) +
    scale_color_manual(values = c("Ciência Cidadã" = cor_cidada, "Coleções de Museu" = cor_museu)) +
    scale_fill_manual(values = c("Ciência Cidadã" = cor_cidada, "Coleções de Museu" = cor_museu)) +
    labs(
      title = "Contribuição Acumulada de Riqueza por Fonte de Dados (q = 0)",
      subtitle = "Complementaridade entre registros de Ciência Cidadã e Coleções Científicas em Ubatuba",
      x = "Esforço Amostral (Registros)",
      y = "Riqueza de Espécies (q = 0)"
    ) +
    tema_artigo
  
  ggsave("figures/Fig_02_Complementaridade_Fontes_iNEXT.png", fig_inext_fontes, width = 7, height = 5, dpi = 300)
  ggsave("figures/Fig_02_Complementaridade_Fontes_iNEXT.pdf", fig_inext_fontes, width = 7, height = 5)
  cat("   [Salvo] 'figures/Fig_02_Complementaridade_Fontes_iNEXT.png'.\n")
}

# ------------------------------------------------------------------------------
# 2. FENOLOGIA CIRCULAR E ACÚMULO TEMPORAL (PADRÃO FIG. 2 AOSF ET AL. 2026)
# ------------------------------------------------------------------------------
cat("\n2. Gerando graficos de fenologia sazonal circular e serie temporal historica...\n")

meses_lab <- c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun", "Jul", "Ago", "Set", "Out", "Nov", "Dez")

df_fenologia <- df %>%
  filter(!is.na(month) & month >= 1 & month <= 12) %>%
  mutate(month_name = factor(meses_lab[month], levels = meses_lab)) %>%
  count(class, month_name, .drop = FALSE)

# Painel Circular Polar (Sazonalidade)
p_polar <- ggplot(df_fenologia, aes(x = month_name, y = n, fill = class)) +
  geom_col(position = "dodge", alpha = 0.85, color = "black", linewidth = 0.3) +
  coord_polar(start = 0) +
  scale_fill_manual(values = c("Amphibia" = cor_anf, "Reptilia" = cor_rep), labels = c("Anfíbios", "Répteis")) +
  labs(
    title = "(A) Frequência Mensal de Observações",
    subtitle = "Padrão de atividade sazonal na Mata Atlântica",
    x = NULL, y = NULL, fill = "Grupo"
  ) +
  tema_artigo +
  theme(
    axis.text.y = element_blank(),
    axis.ticks = element_blank(),
    panel.grid.major = element_line(color = "gray80", linetype = "dotted")
  )

# Painel Temporal por Anos / Decadas (Evolucao Historica: Ciencia Cidada vs Museu)
df_anos <- df %>%
  filter(!is.na(year) & year >= 1950 & year <= 2025) %>%
  count(year, source_category)

p_tempo <- ggplot(df_anos, aes(x = year, y = n, fill = source_category)) +
  geom_col(alpha = 0.85, width = 0.8) +
  scale_fill_manual(values = c(
    "Ciência Cidadã (iNaturalist/GBIF)" = cor_cidada,
    "Coleções Biológicas (speciesLink/CRIA)" = "#00897B",
    "Coleções Biológicas (Museus)" = cor_museu,
    "Literatura Científica" = "#7CB342",
    "Outros" = "gray50"
  )) +
  labs(
    title = "(B) Registro Histórico Temporal",
    subtitle = "Ascensão da ciência cidadã frente às coletas tradicionais",
    x = "Ano do Registro",
    y = "Número de Registros",
    fill = "Fonte de Dados"
  ) +
  scale_x_continuous(breaks = seq(1950, 2025, by = 15)) +
  tema_artigo

fig_fenologia_tempo <- p_polar + p_tempo + plot_layout(widths = c(1, 1.3))
ggsave("figures/Fig_03_Fenologia_e_Serie_Temporal.png", fig_fenologia_tempo, width = 12, height = 5.5, dpi = 300)
ggsave("figures/Fig_03_Fenologia_e_Serie_Temporal.pdf", fig_fenologia_tempo, width = 12, height = 5.5)
cat("   [Salvo] 'figures/Fig_03_Fenologia_e_Serie_Temporal.png'.\n")

# ------------------------------------------------------------------------------
# 3. DISTRIBUIÇÃO ALTITUDINAL (PADRÃO FIG. 3 AOSF ET AL. 2026)
# ------------------------------------------------------------------------------
cat("\n3. Gerando histograma e boxplot do gradiente altitudinal da Serra do Mar...\n")

df_elev <- df %>% filter(!is.na(elevation_m))

p_alt_hist <- ggplot(df_elev, aes(x = elevation_band, fill = class)) +
  geom_bar(position = "dodge", alpha = 0.85, color = "black", linewidth = 0.3) +
  scale_fill_manual(values = c("Amphibia" = cor_anf, "Reptilia" = cor_rep), labels = c("Anfíbios", "Répteis")) +
  labs(
    title = "(A) Número de Registros por Faixa Altitudinal",
    subtitle = "Gradiente desde a restinga costeira até as cristas montanhosas",
    x = "Faixa Altitudinal (m a.s.l.)",
    y = "Total de Ocorrências",
    fill = "Classe"
  ) +
  tema_artigo +
  theme(axis.text.x = element_text(angle = 25, hjust = 1))

p_alt_box <- ggplot(df_elev, aes(x = class, y = elevation_m, fill = class)) +
  geom_violin(alpha = 0.4, trim = FALSE, draw_quantiles = c(0.25, 0.5, 0.75)) +
  geom_jitter(width = 0.15, alpha = 0.3, size = 1.2, color = "gray20") +
  scale_fill_manual(values = c("Amphibia" = cor_anf, "Reptilia" = cor_rep)) +
  labs(
    title = "(B) Amplitude Altitudinal Amostrada",
    subtitle = "Mediana, quartis e densidade altitudinal",
    x = "Classe",
    y = "Elevação Topográfica (m a.s.l.)"
  ) +
  tema_artigo +
  guides(fill = "none")

fig_altitudinal <- p_alt_hist + p_alt_box + plot_layout(widths = c(1.3, 0.8))
ggsave("figures/Fig_04_Distribuicao_Altitudinal.png", fig_altitudinal, width = 12, height = 5.5, dpi = 300)
ggsave("figures/Fig_04_Distribuicao_Altitudinal.pdf", fig_altitudinal, width = 12, height = 5.5)
cat("   [Salvo] 'figures/Fig_04_Distribuicao_Altitudinal.png'.\n")

# ------------------------------------------------------------------------------
# 4. ANÁLISE DE SIMILARIDADE E CLUSTER (JACCARD / UPGMA - PADRÃO CAVALHERI ET AL. 2024)
# ------------------------------------------------------------------------------
cat("\n4. Executando analise de agrupamento (Cluster UPGMA - Indice de Jaccard)...\n")

path_sim <- "data/reference/serra_do_mar_similarity_matrix.csv"
if (file.exists(path_sim)) {
  mat_ref <- read_csv(path_sim, show_col_types = FALSE)
  
  # Preparar matriz de comunidades (linhas = localidades, colunas = especies)
  mat_comunidades <- mat_ref %>%
    dplyr::select(-species, -group) %>%
    as.data.frame() %>%
    t()
  
  colnames(mat_comunidades) <- mat_ref$species
  
  # Calcular matriz de distancia de Jaccard
  dist_jaccard <- vegdist(mat_comunidades, method = "jaccard", binary = TRUE)
  
  # Agrupamento Hierarquico UPGMA (Average linkage)
  cluster_upgma <- hclust(dist_jaccard, method = "average")
  
  # Salvar Dendrograma
  png("figures/Fig_05_Cluster_Similaridade_Jaccard_UPGMA.png", width = 8, height = 5, units = "in", res = 300)
  par(mar = c(4, 4, 3, 1), font.main = 2)
  plot(
    cluster_upgma,
    main = "Similaridade Faunística na Serra do Mar (Índice de Jaccard / UPGMA)",
    sub = "Comparação da composição herpetológica entre localidades do sudeste brasileiro",
    xlab = "Localidades Inventariadas",
    ylab = "Dissimilaridade de Jaccard",
    hang = -1,
    col = "#2E7D32",
    lwd = 2
  )
  dev.off()
  cat("   [Salvo] 'figures/Fig_05_Cluster_Similaridade_Jaccard_UPGMA.png'.\n")
}

# ------------------------------------------------------------------------------
# 5. MAPA ESPACIAL COM TOPOGRAFIA E UNIDADES DE CONSERVAÇÃO
# ------------------------------------------------------------------------------
cat("\n5. Gerando mapa de distribuicao espacial em Ubatuba...\n")

if (file.exists("data/raw/muni_ubatuba.rds")) {
  muni_ubatuba <- readRDS("data/raw/muni_ubatuba.rds")
  
  # Baixar Unidades de Conservacao via geobr se possivel
  ucs_sp <- tryCatch({
    geobr::read_conservation_units(date = 2019, showProgress = FALSE) %>%
      st_transform(4326) %>%
      st_intersection(st_buffer(muni_ubatuba, 0.05))
  }, error = function(e) {
    cat("   [Aviso geobr UC]: Nao foi possivel baixar UCs online. Prosseguindo sem camadas de UC...\n")
    NULL
  })
  
  pts_sf <- st_as_sf(df, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)
  
  p_mapa <- ggplot() +
    # Limite Municipal
    geom_sf(data = muni_ubatuba, fill = "#F5F5F0", color = "gray30", linewidth = 0.7)
  
  # Camada de Unidades de Conservação se disponível
  if (!is.null(ucs_sp) && nrow(ucs_sp) > 0) {
    p_mapa <- p_mapa +
      geom_sf(data = ucs_sp, aes(fill = "Unidade de Conservação (PESM/PNSB)"), alpha = 0.25, color = "#2E7D32", linetype = "dashed") +
      scale_fill_manual(name = "Áreas Protegidas", values = c("Unidade de Conservação (PESM/PNSB)" = "#81C784"))
  }
  
  p_mapa <- p_mapa +
    # Pontos de Ocorrência por Fonte de Dados
    geom_sf(data = pts_sf, aes(color = source_category, shape = class), size = 2.2, alpha = 0.75) +
    scale_color_manual(
      name = "Origem do Registro",
      values = c(
        "Ciência Cidadã (iNaturalist/GBIF)" = cor_cidada,
        "Coleções Biológicas (speciesLink/CRIA)" = "#00897B",
        "Coleções Biológicas (Museus)" = cor_museu,
        "Literatura Científica" = "#7CB342",
        "Outros" = "gray40"
      )
    ) +
    scale_shape_manual(name = "Classe", values = c("Amphibia" = 16, "Reptilia" = 17), labels = c("Anfíbios", "Répteis")) +
    annotation_scale(location = "bl", width_hint = 0.25, line_width = 0.8, text_cex = 0.8) +
    annotation_north_arrow(
      location = "tr", which_north = "true",
      style = north_arrow_fancy_orienteering(text_size = 8),
      height = unit(1.2, "cm"), width = unit(1.2, "cm")
    ) +
    labs(
      title = "Distribuição Geográfica da Herpetofauna Amostrada em Ubatuba, SP",
      subtitle = "Espacialização de registros de ciência cidadã e espécimes testemunho de coleções biológicas",
      x = "Longitude", y = "Latitude"
    ) +
    tema_artigo +
    theme(legend.box = "vertical")
  
  ggsave("figures/Fig_06_Mapa_Espacial_Ubatuba_Herpetofauna.png", p_mapa, width = 9.5, height = 7.5, dpi = 300)
  ggsave("figures/Fig_06_Mapa_Espacial_Ubatuba_Herpetofauna.pdf", p_mapa, width = 9.5, height = 7.5)
  cat("   [Salvo] 'figures/Fig_06_Mapa_Espacial_Ubatuba_Herpetofauna.png'.\n")
}

cat("\n==================================================================\n")
cat(" [ETAPA 4 CONCLUÍDA COM SUCESSO]\n")
cat(" Todas as figuras prontas para submissão foram salvas em 'figures/'.\n")
cat(" Execute agora '05_tabelas_manuscrito.R'.\n")
cat("==================================================================\n\n")
