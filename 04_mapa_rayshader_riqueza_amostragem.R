# ==============================================================================
# MAPA 3D DE CONTAGEM / RIQUEZA DE ESPÉCIES NAS ÁREAS DE AMOSTRAGEM (RAYSHADER)
# Para rodar apos consolidar a Lista Primaria de campo + Lista Secundaria
# Lucas Aosf
# Sat Dec 05 17:35:00 2026 ------------------------------
# ==============================================================================

# 0. GARANTIR PACOTES INSTALADOS DE FORMA SEGURA (estilo Melanophryniscus) ----
pacotes <- c(
  "tidyverse", "sf", "terra", "elevatr", "rayshader",
  "viridis", "magick", "rgl", "png"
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
  library(terra)
  library(elevatr)
  library(rayshader)
  library(viridis)
  library(magick)
  library(rgl)
})

sf::sf_use_s2(FALSE)
dir_base <- getwd()
dir_figs <- file.path(dir_base, "figures")
if (!dir.exists(dir_figs)) dir.create(dir_figs, recursive = TRUE)

cat("\n==============================================================================\n")
cat(" [MAPA 2 - RAYSHADER] Riqueza de Especies por Area de Amostragem - Ubatuba/SP\n")
cat("==============================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARREGAR POLÍGONO DE UBATUBA, DADOS SECUNDÁRIOS E ÁREAS PRIMÁRIAS
# ------------------------------------------------------------------------------
cat("1. Carregando poligono de Ubatuba e registros de especies...\n")

muni_ubatuba <- tryCatch({
  rds_path <- file.path(dir_base, "data/raw/muni_ubatuba.rds")
  if (file.exists(rds_path)) {
    readRDS(rds_path) %>% st_transform(4326) %>% st_make_valid()
  } else {
    ibge_url <- "https://servicodados.ibge.gov.br/api/v3/malhas/municipios/3555406?formato=application/vnd.geo+json"
    st_read(ibge_url, quiet = TRUE) %>% st_transform(4326) %>% st_make_valid()
  }
}, error = function(e) stop("[ERRO] Nao foi possivel carregar o poligono de Ubatuba."))

crs_utm <- 31983
muni_utm <- st_transform(muni_ubatuba, crs_utm)
muni_vect <- terra::vect(muni_utm)

# 1.1 Registros validados (Lista Secundaria do Script 1)
path_pts <- file.path(dir_base, "data/processed/herpeto_ubatuba_validated.csv")
if (!file.exists(path_pts)) {
  stop("[ERRO] Arquivo 'data/processed/herpeto_ubatuba_validated.csv' nao encontrado. Execute o Script 1 primeiro.")
}
df_sec <- read_csv(path_pts, show_col_types = FALSE) %>%
  filter(!is.na(decimalLatitude) & !is.na(decimalLongitude))

# 1.2 Opcional: Registros da Lista Primaria (cria template para voce preencher depois!)
path_prim <- file.path(dir_base, "data/raw/registros_primarios_campo_ubatuba.csv")
if (!file.exists(path_prim)) {
  template_prim <- tibble(
    species_clean    = c("Brachycephalus hermogenesi", "Hylodes phyllodes", "Bothrops jararacussu"),
    localidade_area  = c("Picinguaba", "Santa Virgínia", "Camburi"),
    decimalLatitude  = c(-23.3610, -23.3370, -23.3720),
    decimalLongitude = c(-44.8480, -45.1450, -44.7850),
    class            = c("Amphibia", "Amphibia", "Reptilia"),
    fonte_primaria   = "Campo_Lucas_Aosf"
  )
  write_csv(template_prim, path_prim)
  message("ℹ️ Template criado para seus registros primarios em: ", path_prim)
  df_prim <- tibble() # Nao mistura dados ficticios ate voce preencher os seus
} else {
  df_prim <- read_csv(path_prim, show_col_types = FALSE) %>%
    filter(!is.na(decimalLatitude) & !is.na(decimalLongitude))
  # Se ainda contiver exatamente as 3 linhas de exemplo iniciais, ignore ou use conforme quiser:
  message("   Registros primarios carregados: ", nrow(df_prim))
}

df_todos <- bind_rows(
  df_sec %>% dplyr::select(species_clean, class, decimalLatitude, decimalLongitude),
  if (nrow(df_prim) > 0) df_prim %>% dplyr::select(species_clean, class, decimalLatitude, decimalLongitude) else tibble()
)

pts_utm <- st_as_sf(df_todos, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326) %>%
  st_transform(crs_utm)

# ------------------------------------------------------------------------------
# 2. CONSTRUIR GRADE HEXAGONAL DE AMOSTRAGEM E CALCULAR RIQUEZA (ESPÉCIES / ÁREA)
# ------------------------------------------------------------------------------
cat("2. Calculando riqueza de especies (S) por celula hexagonal de 2 km...\n")

hex_grid <- st_make_grid(muni_utm, cellsize = 2000, square = FALSE) %>%
  st_sf(hex_id = seq_along(.)) %>%
  st_intersection(muni_utm) %>%
  st_make_valid()

# Cruzar pontos com hexagonos para contar especies unicas e registros
pts_hex <- st_join(pts_utm, hex_grid, join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(hex_id)) %>%
  group_by(hex_id) %>%
  summarise(
    riqueza_spp  = n_distinct(species_clean),
    n_registros  = n(),
    spp_anfibios = n_distinct(species_clean[class == "Amphibia"]),
    spp_repteis  = n_distinct(species_clean[class == "Reptilia"]),
    .groups      = "drop"
  )

hex_riqueza <- hex_grid %>%
  left_join(pts_hex, by = "hex_id") %>%
  mutate(
    riqueza_spp = coalesce(riqueza_spp, 0L),
    n_registros = coalesce(n_registros, 0L)
  )

hex_ativos <- hex_riqueza %>% filter(riqueza_spp > 0)
message("   Total de hexagonos amostrados: ", nrow(hex_ativos),
        " | Riqueza maxima por hexagono: ", max(hex_ativos$riqueza_spp), " spp.")

# ------------------------------------------------------------------------------
# 3. BASE TOPOGRÁFICA 3D RECORTADA E CORES DE RIQUEZA
# ------------------------------------------------------------------------------
cat("\n3. Preparando modelo topografico 3D e colunas proporcionais de riqueza...\n")

area_dl_wgs <- st_transform(st_as_sf(st_as_sfc(st_bbox(st_buffer(muni_utm, 1500)))), 4326)
dem_raw <- elevatr::get_elev_raster(locations = area_dl_wgs, z = 11, clip = "bbox")
dem_utm <- terra::rast(dem_raw) %>%
  terra::project(paste0("EPSG:", crs_utm), method = "bilinear") %>%
  terra::crop(muni_vect) %>%
  terra::mask(muni_vect)
dem_utm[dem_utm < 0] <- 0

elmat <- rayshader::raster_to_matrix(dem_utm)
res_m <- terra::res(dem_utm)[1]
z_escala <- res_m / 1.4

# Paleta de fundo clean (tons neutros/areia suave) para fazer as colunas de riqueza saltarem aos olhos
paleta_relevo_suave <- colorRampPalette(c("#EFECE6", "#DED9CE", "#C8C1B2", "#AEA696", "#8E8677"))(256)

mapa_fundo <- elmat %>%
  rayshader::height_shade(texture = paleta_relevo_suave) %>%
  rayshader::add_shadow(rayshader::ray_shade(elmat, zscale = z_escala, sunaltitude = 40, sunangle = 315), 0.45) %>%
  rayshader::add_shadow(rayshader::ambient_shade(elmat, zscale = z_escala), 0.35)

# Colorir hexagonos amostrados no solo conforme riqueza (paleta viridis / inferno ou verde-dourado)
pal_riq <- viridis::viridis(100, option = "D", direction = -1)
max_riq <- max(hex_ativos$riqueza_spp, 1)

hex_ativos <- hex_ativos %>%
  mutate(
    idx_cor = pmax(1, pmin(100, round((riqueza_spp / max_riq) * 99) + 1)),
    cor_hex = pal_riq[idx_cor]
  )

# Extrair elevacao media do terreno sob cada hexagono para apoiar as colunas 3D
centroides_hex <- st_centroid(hex_ativos)
elev_base <- terra::extract(dem_utm, terra::vect(centroides_hex))[, 2]
elev_base[is.na(elev_base)] <- 10

# Altura da coluna proporcional ao numero de especies (ate +1400 m visuais no topo maximo)
hex_ativos$elev_base <- elev_base
hex_ativos$elev_topo <- elev_base + (hex_ativos$riqueza_spp / max_riq) * 1400

# Overlay 2D suave dos hexagonos no relevo
overlay_hex <- rayshader::generate_polygon_overlay(
  geometry   = hex_ativos,
  extent     = terra::ext(dem_utm),
  heightmap  = elmat,
  palette    = pal_riq,
  data_column_fill = "riqueza_spp",
  linecolor  = "#FFFFFF",
  linewidth  = 0.8
)

mapa_combinado <- mapa_fundo %>%
  rayshader::add_overlay(overlay_hex, alphalayer = 0.78)

# ------------------------------------------------------------------------------
# 4. RENDERIZAR CENA 3D COM COLUNAS DE RIQUEZA E RÓTULOS DAS PRINCIPAIS ÁREAS
# ------------------------------------------------------------------------------
cat("\n4. Renderizando mapa 3D com contagem de especies por area amostrada...\n")

try(rgl::close3d(), silent = TRUE)

mapa_combinado %>%
  rayshader::plot_3d(
    heightmap   = elmat,
    zscale      = z_escala,
    fov         = 0,
    theta       = -22,
    phi         = 46,
    windowsize  = c(1500, 1400),
    zoom        = 0.65,
    solid       = FALSE,
    shadow      = TRUE,
    shadowdepth = -25,
    background  = "#FAF8F5"
  )

# Extrudar colunas 3D de riqueza de especies sobre os hexagonos amostrados
for (i in seq_len(nrow(hex_ativos))) {
  rayshader::render_polygons(
    polygon            = hex_ativos[i, ],
    extent             = terra::ext(dem_utm),
    data_column_top    = "elev_topo",
    data_column_bottom = "elev_base",
    color              = hex_ativos$cor_hex[i],
    scale_data         = 1 / z_escala,
    alpha              = 0.92,
    clear_previous     = FALSE
  )
}

# Destacar com rotulos (callouts) as 6 celulas mais ricas em especies
top_areas <- hex_ativos %>%
  arrange(desc(riqueza_spp)) %>%
  slice(1:min(6, n()))

top_coords <- st_coordinates(st_centroid(top_areas))
for (j in seq_len(nrow(top_areas))) {
  rayshader::render_label(
    heightmap     = elmat,
    lat           = top_coords[j, 2],
    long          = top_coords[j, 1],
    extent        = terra::ext(dem_utm),
    altitude      = top_areas$elev_topo[j] + 220,
    zscale        = z_escala,
    text          = paste0(top_areas$riqueza_spp[j], " spp."),
    textcolor     = "#111111",
    linecolor     = "#333333",
    textsize      = 1.2,
    linewidth     = 2,
    clear_previous = FALSE
  )
}

# Salvar captura inicial e compor barra de legenda editorial
arq_raw_riq <- tempfile(fileext = ".png")
arq_final_riq <- file.path(dir_figs, "Fig_Mapa_C_Riqueza_Amostragem_Ubatuba_3D.png")
rayshader::render_snapshot(filename = arq_raw_riq, clear = FALSE)

# Barra de legenda editorial
df_leg <- tibble(x = seq(0, max_riq, length.out = 100), y = 1, col = pal_riq)
p_leg <- ggplot(df_leg, aes(x = x, y = y, fill = col)) +
  geom_tile(height = 0.45) +
  scale_fill_identity() +
  scale_x_continuous(breaks = round(seq(0, max_riq, length.out = 5)), expand = c(0, 0)) +
  labs(title = "RIQUEZA DE ESPÉCIES POR HEXÁGONO (N)", x = NULL, y = NULL) +
  theme_void() +
  theme(
    plot.title  = element_text(family = "serif", size = 13, hjust = 0.5, margin = margin(b = 4)),
    axis.text.x = element_text(family = "serif", size = 12, margin = margin(t = 4)),
    plot.margin = margin(8, 18, 8, 18)
  )
arq_leg <- tempfile(fileext = ".png")
ggsave(arq_leg, p_leg, width = 4.2, height = 0.95, dpi = 300, bg = "transparent")

img_m <- magick::image_read(arq_raw_riq)
info <- magick::image_info(img_m)
w <- info$width; h <- info$height
img_l <- magick::image_read(arq_leg) %>% magick::image_scale(paste0(round(w * 0.28), "x"))
off_x <- round((w - magick::image_info(img_l)$width) / 2)

img_final <- magick::image_composite(img_m, img_l, offset = paste0("+", off_x, "+", round(h * 0.03))) %>%
  magick::image_annotate(
    text = "RIQUEZA HERPETOLÓGICA AMOSTRADA",
    gravity = "southeast",
    location = paste0("+", round(w * 0.045), "+", round(h * 0.145)),
    size = round(w * 0.017), font = "Georgia", color = "#2B2B2B"
  ) %>%
  magick::image_annotate(
    text = "UBATUBA",
    gravity = "southeast",
    location = paste0("+", round(w * 0.045), "+", round(h * 0.075)),
    size = round(w * 0.048), weight = 700, font = "Georgia", color = "#111111"
  ) %>%
  magick::image_annotate(
    text = "GRADE HEXAGONAL (2 KM) • CONTAGEM POR ÁREA DE AMOSTRAGEM\nLISTA PRIMÁRIA + SECUNDÁRIA • AOSF ET AL.",
    gravity = "southeast",
    location = paste0("+", round(w * 0.045), "+", round(h * 0.032)),
    size = round(w * 0.012), font = "Georgia", color = "#4A4A4A"
  )

magick::image_write(img_final, path = arq_final_riq, format = "png", density = "300")
message("✅ Mapa 3D de Riqueza por Amostragem salvo em: ", arq_final_riq)

cat("\n==============================================================================\n")
cat(" [SCRIPT 4 CONCLUÍDO]\n")
cat(" Arquivo salvo: figures/Fig_Mapa_C_Riqueza_Amostragem_Ubatuba_3D.png\n")
cat("==============================================================================\n\n")
# FIM
