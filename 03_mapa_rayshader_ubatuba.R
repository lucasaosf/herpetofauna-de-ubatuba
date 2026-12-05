# ==============================================================================
# MAPA 3D E RELEVO SOMBREADO DE UBATUBA/SP COM RAYSHADER (SERRA DO MAR E MATAS)
# Lucas Aosf
# Sat Dec 05 17:20:00 2026 ------------------------------
# ==============================================================================
# Este script gera dois mapas de alta resolucao para o manuscrito:
# 1) Mapa 3D em perspectiva (rayshader::plot_3d) destacando o paredao da Serra
#    do Mar, as grandes porcoes de Mata Atlantica (imagem de satelite + UCs)
#    dentro do limite municipal de Ubatuba e os pontos de encontro/coleta.
# 2) Mapa ortogonal 2D de publicacao (com legenda, escala e norte) integrando
#    o relevo sombreado do rayshader e os registros curados da herpetofauna.
# ==============================================================================

# 0. GARANTIR PACOTES INSTALADOS DE FORMA SEGURA (estilo Melanophryniscus) ----
pacotes <- c(
  "tidyverse", "sf", "terra", "elevatr", "rayshader",
  "maptiles", "geobr", "ggspatial", "magick", "rgl", "png"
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
  library(maptiles)
  library(geobr)
  library(ggspatial)
  library(magick)
  library(rgl)
})

sf::sf_use_s2(FALSE)
dir_base <- getwd()
dir_figs <- file.path(dir_base, "figures")
if (!dir.exists(dir_figs)) dir.create(dir_figs, recursive = TRUE)

cat("\n==============================================================================\n")
cat(" [SCRIPT 3] Geracao do Mapa 3D da Serra do Mar e Matas de Ubatuba (Rayshader)\n")
cat("==============================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. CARREGAR POLÍGONO EXATO DE UBATUBA, UNIDADES DE CONSERVAÇÃO E PONTOS
# ------------------------------------------------------------------------------
cat("1. Carregando limite oficial de Ubatuba, Unidades de Conservacao e pontos...\n")

# 1.1 Limite municipal exato (tenta API IBGE para garantir contorno detalhado)
muni_ubatuba <- tryCatch({
  ibge_url <- "https://servicodados.ibge.gov.br/api/v3/malhas/municipios/3555406?formato=application/vnd.geo+json"
  m <- st_read(ibge_url, quiet = TRUE) %>%
    st_transform(4326) %>%
    st_make_valid()
  saveRDS(m, file.path(dir_base, "data/raw/muni_ubatuba.rds"))
  m
}, error = function(e) {
  rds_path <- file.path(dir_base, "data/raw/muni_ubatuba.rds")
  if (file.exists(rds_path)) {
    readRDS(rds_path) %>% st_transform(4326) %>% st_make_valid()
  } else {
    stop("[ERRO] Nao foi possivel obter o poligono de Ubatuba.")
  }
})

# 1.2 Pontos validados da herpetofauna (gerados pelo Script 1)
path_pts <- file.path(dir_base, "data/processed/herpeto_ubatuba_validated.csv")
if (!file.exists(path_pts)) {
  stop("[ERRO] Arquivo 'data/processed/herpeto_ubatuba_validated.csv' nao encontrado. Execute o Script 1 primeiro.")
}

df_pts <- read_csv(path_pts, show_col_types = FALSE) %>%
  filter(!is.na(decimalLatitude) & !is.na(decimalLongitude)) %>%
  mutate(
    tipo_registro = case_when(
      str_detect(coalesce(source, ""), regex("Ciência Cidadã|iNaturalist|HumanObservation", ignore_case = TRUE)) ~
        "Ciência Cidadã (Encontros / iNaturalist)",
      str_detect(coalesce(source, ""), regex("Nogueira|Literatura", ignore_case = TRUE)) ~
        "Coleções / Literatura (Nogueira et al.)",
      TRUE ~ "Coleções Científicas (Museus / GBIF)"
    ),
    cor_ponto = case_when(
      tipo_registro == "Ciência Cidadã (Encontros / iNaturalist)" ~ "#FF6D00", # Laranja vibrante
      tipo_registro == "Coleções / Literatura (Nogueira et al.)"  ~ "#D500F9", # Magenta vivo
      TRUE ~ "#00E5FF"                                                         # Ciano brilhante
    )
  )

pts_sf <- st_as_sf(df_pts, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)

# 1.3 Unidades de Conservacao (PESM Picinguaba / Santa Virginia / PNSB)
ucs_sf <- tryCatch({
  message("   -> Baixando limites das Unidades de Conservacao (PESM / PNSB) via geobr...")
  geobr::read_conservation_units(date = 2019, showProgress = FALSE) %>%
    st_transform(4326) %>%
    st_make_valid() %>%
    st_crop(st_bbox(st_buffer(muni_ubatuba, 0.08)))
}, error = function(e) {
  message("   [Aviso UC]: Nao foi possivel carregar UCs online (", e$message, "). Seguindo apenas com imagem de mata + limite municipal.")
  NULL
})

# ------------------------------------------------------------------------------
# 2. PROJEÇÃO MÉTRICA (SIRGAS 2000 / UTM 23S - EPSG:31983) E MODELO DE ELEVAÇÃO
# ------------------------------------------------------------------------------
cat("\n2. Baixando Modelo Digital de Elevacao (DEM) da Serra do Mar via elevatr...\n")

crs_utm <- 31983
muni_utm <- st_transform(muni_ubatuba, crs_utm)
pts_utm  <- st_transform(pts_sf, crs_utm)
ucs_utm  <- if (!is.null(ucs_sf) && nrow(ucs_sf) > 0) st_transform(ucs_sf, crs_utm) else NULL

# Area expandida (buffer de 6 km) para mostrar toda a escarpa da Serra do Mar e o litoral
area_mapa_utm <- st_as_sf(st_as_sfc(st_bbox(st_buffer(muni_utm, 6000))))
area_mapa_wgs <- st_transform(area_mapa_utm, 4326)

# Zoom 11 (~40-60 m/pixel): excelente equilibrio entre nitidez da Serra do Mar e velocidade
dem_raw <- elevatr::get_elev_raster(locations = area_mapa_wgs, z = 11, clip = "bbox")
dem_terra <- terra::rast(dem_raw) %>%
  terra::project(paste0("EPSG:", crs_utm), method = "bilinear") %>%
  terra::crop(terra::vect(area_mapa_utm))

# Garantir nivel do mar em 0 m para destacar o contorno costeiro e ilhas (Anchieta, Couves, etc.)
dem_terra[dem_terra < 0] <- 0

# Extrair altitude exata para cada ponto de especie
pts_utm$elev_m <- terra::extract(dem_terra, terra::vect(pts_utm))[, 2]
pts_utm$elev_m[is.na(pts_utm$elev_m)] <- 5

# Converter DEM para matriz do rayshader
elmat <- rayshader::raster_to_matrix(dem_terra)
res_m <- terra::res(dem_terra)[1]
# Exagero vertical sutil (1.4x) para evidenciar os desfiladeiros da Serra do Mar
z_escala <- res_m / 1.4

message("   Resolucao do DEM: ", round(res_m, 1), " m | Dimensoes da matriz: ",
        nrow(elmat), " x ", ncol(elmat), " px | zscale = ", round(z_escala, 1))

# ------------------------------------------------------------------------------
# 3. IMAGEM DE SATÉLITE (GRANDES PORÇÕES DE MATA) + SOMBREAMENTO DO RAYSHADER
# ------------------------------------------------------------------------------
cat("\n3. Obtendo imagem de satelite (Esri World Imagery) para evidenciar a cobertura florestal...\n")

overlay_satelite <- tryCatch({
  tiles <- maptiles::get_tiles(
    x        = area_mapa_wgs,
    provider = "Esri.WorldImagery",
    zoom     = 12,
    crop     = TRUE
  )
  tiles_utm <- terra::project(tiles, dem_terra, method = "bilinear")
  tiles_utm[is.na(tiles_utm)] <- 0
  arr <- terra::as.array(terra::clamp(tiles_utm, 0, 255)) / 255
  if (length(dim(arr)) == 3 && dim(arr)[3] > 3) arr <- arr[, , 1:3]
  arr
}, error = function(e) {
  message("   [Aviso satelite]: ", e$message, " (usando textura hipsometrica de floresta)")
  NULL
})

# Construir mapa base sombreado do rayshader
paleta_mata <- colorRampPalette(c("#E8F5E9", "#81C784", "#388E3C", "#1B5E20", "#4E342E"))(256)

mapa_base <- elmat %>%
  rayshader::height_shade(texture = paleta_mata) %>%
  rayshader::add_shadow(rayshader::ray_shade(elmat, zscale = z_escala, sunaltitude = 35, sunangle = 315, lambert = TRUE), 0.45) %>%
  rayshader::add_shadow(rayshader::ambient_shade(elmat, zscale = z_escala), 0.35)

# Sobrepor imagem real de satelite (mostrando exatamente os macicos florestais da Serra do Mar)
if (!is.null(overlay_satelite)) {
  mapa_base <- mapa_base %>%
    rayshader::add_overlay(overlay_satelite, alphalayer = 0.82)
}

# Destacar Oceano Atlantico (agua com elevacao <= 0.5 m)
mapa_base <- mapa_base %>%
  rayshader::add_water(rayshader::detect_water(elmat, min_area = 400, cutoff = 0.5), color = "#1B4F72")

# Camada de Unidades de Conservacao (contorno verde-limao tracejado/suave se disponivel)
if (!is.null(ucs_utm) && nrow(ucs_utm) > 0) {
  overlay_uc <- rayshader::generate_line_overlay(
    geometry  = ucs_utm,
    extent    = terra::ext(dem_terra),
    heightmap = elmat,
    color     = "#AEEA00",
    linewidth = 2.5
  )
  mapa_base <- mapa_base %>% rayshader::add_overlay(overlay_uc, alphalayer = 0.75)
}

# Limite municipal oficial de Ubatuba em linha branca de alto contraste
overlay_muni <- rayshader::generate_line_overlay(
  geometry  = muni_utm,
  extent    = terra::ext(dem_terra),
  heightmap = elmat,
  color     = "#FFFFFF",
  linewidth = 4.5
)
mapa_base <- mapa_base %>% rayshader::add_overlay(overlay_muni, alphalayer = 0.95)

# ------------------------------------------------------------------------------
# 4. MAPA 3D INTERATIVO E RENDER DE PERSPECTIVA (FIGURA 3D PARA O MANUSCRITO)
# ------------------------------------------------------------------------------
cat("\n4. Renderizando cena 3D com os pontos sobre a Serra do Mar...\n")

# Fechar janelas 3D antigas caso existam
try(rgl::close3d(), silent = TRUE)

mapa_base %>%
  rayshader::plot_3d(
    heightmap      = elmat,
    zscale         = z_escala,
    fov            = 0,
    theta          = -28,     # Angulo olhando do oceano/sudeste para a escarpa da Serra do Mar
    phi            = 33,      # Inclinacao da camera
    windowsize     = c(1600, 1100),
    zoom           = 0.62,
    solid          = TRUE,
    solidcolor     = "#263238",
    solidlinecolor = "#37474F",
    shadow         = TRUE,
    shadowdepth    = -30,
    background     = "white"
  )

# Plotar os pontos de encontro e coleta em 3D acima do dossel florestal (+45 m)
coords_utm <- st_coordinates(pts_utm)

# Primeiro: pontos de Ciencia Cidada (laranja)
idx_cc <- pts_utm$tipo_registro == "Ciência Cidadã (Encontros / iNaturalist)"
if (any(idx_cc)) {
  rayshader::render_points(
    extent         = terra::ext(dem_terra),
    lat            = coords_utm[idx_cc, 2],
    long           = coords_utm[idx_cc, 1],
    altitude       = pts_utm$elev_m[idx_cc] + 45,
    zscale         = z_escala,
    color          = "#FF6D00",
    size           = 4.5,
    clear_previous = FALSE
  )
}

# Segundo: pontos de Colecoes de Museu / GBIF (ciano brilhante)
idx_mus <- pts_utm$tipo_registro == "Coleções Científicas (Museus / GBIF)"
if (any(idx_mus)) {
  rayshader::render_points(
    extent         = terra::ext(dem_terra),
    lat            = coords_utm[idx_mus, 2],
    long           = coords_utm[idx_mus, 1],
    altitude       = pts_utm$elev_m[idx_mus] + 65,
    zscale         = z_escala,
    color          = "#00E5FF",
    size           = 5.5,
    clear_previous = FALSE
  )
}

# Terceiro: pontos de Literatura / Nogueira et al. (magenta)
idx_lit <- pts_utm$tipo_registro == "Coleções / Literatura (Nogueira et al.)"
if (any(idx_lit)) {
  rayshader::render_points(
    extent         = terra::ext(dem_terra),
    lat            = coords_utm[idx_lit, 2],
    long           = coords_utm[idx_lit, 1],
    altitude       = pts_utm$elev_m[idx_lit] + 80,
    zscale         = z_escala,
    color          = "#D500F9",
    size           = 6.5,
    clear_previous = FALSE
  )
}

# Barra de escala 3D e rosa dos ventos no modelo
try(rayshader::render_scalebar(limits = c(0, 5, 10), label_unit = "km", position = "W", y = 30,
                               color_first = "white", color_second = "gray30", text_color = "black"), silent = TRUE)
try(rayshader::render_compass(position = "E", compass_radius = 60), silent = TRUE)

# Salvar captura 3D em alta resolucao (mantendo a janela aberta para voce girar/ajustar no RStudio!)
arq_3d <- file.path(dir_figs, "Fig_Mapa_3D_Rayshader_Ubatuba_Serra_do_Mar.png")
rayshader::render_snapshot(
  filename = arq_3d,
  title_text = "Herpetofauna de Ubatuba/SP — Relevo da Serra do Mar e Cobertura Florestal",
  title_color = "#1B2631",
  title_size = 24,
  title_font = "sans",
  clear = FALSE
)

if (file.exists(arq_3d)) {
  message("✅ Mapa 3D Rayshader salvo com sucesso em: ", arq_3d)
}

# DICA PARA USO INTERATIVO NO RSTUDIO:
# Se voce girar a cena 3D com o mouse na janela aberta para um angulo ainda melhor,
# basta rodar esta linha novamente no console para sobrescrever a imagem com o novo angulo:
# rayshader::render_snapshot("figures/Fig_Mapa_3D_Rayshader_Ubatuba_Serra_do_Mar.png", clear = FALSE)

# ------------------------------------------------------------------------------
# 5. MAPA 2D ORTOGONAL DE PUBLICAÇÃO (RELEVO SOMBREADO + LEGENDA CIENTÍFICA)
# ------------------------------------------------------------------------------
cat("\n5. Gerando mapa 2D ortogonal com relevo sombreado e legenda para o artigo...\n")

# Converter matriz de relevo em raster RGB para plotagem limpa via ggplot2 + ggspatial
arq_ortho_tmp <- tempfile(fileext = ".png")
rayshader::save_png(mapa_base, filename = arq_ortho_tmp)
img_ortho <- png::readPNG(arq_ortho_tmp)
r_ortho <- terra::rast(img_ortho * 255)
terra::ext(r_ortho) <- terra::ext(dem_terra)
terra::crs(r_ortho) <- paste0("EPSG:", crs_utm)

# Extrair dataframe RGB para ggplot2 (resolucao otimizada para renderizacao rapida e nitida)
r_agg <- terra::aggregate(r_ortho, fact = 2, fun = "mean")
df_rgb <- as.data.frame(r_agg, xy = TRUE)
names(df_rgb) <- c("x", "y", "r", "g", "b", "a")[1:ncol(df_rgb)]
df_rgb <- df_rgb %>%
  filter(!is.na(r), !is.na(g), !is.na(b)) %>%
  mutate(
    r = pmin(1, pmax(0, r / 255)),
    g = pmin(1, pmax(0, g / 255)),
    b = pmin(1, pmax(0, b / 255)),
    hex = rgb(r, g, b)
  )

p_mapa_pub <- ggplot() +
  geom_raster(data = df_rgb, aes(x = x, y = y, fill = hex)) +
  scale_fill_identity() +
  geom_sf(data = muni_utm, fill = NA, color = "white", linewidth = 0.9) +
  {
    if (!is.null(ucs_utm) && nrow(ucs_utm) > 0)
      geom_sf(data = ucs_utm, fill = NA, color = "#C6FF00", linetype = "dashed", linewidth = 0.7)
  } +
  geom_sf(
    data = pts_utm,
    aes(color = tipo_registro, shape = class),
    size = 2.1, alpha = 0.88, stroke = 0.4
  ) +
  scale_color_manual(
    name = "Fonte dos Registros",
    values = c(
      "Ciência Cidadã (Encontros / iNaturalist)" = "#FF6D00",
      "Coleções Científicas (Museus / GBIF)"     = "#00E5FF",
      "Coleções / Literatura (Nogueira et al.)"  = "#D500F9"
    )
  ) +
  scale_shape_manual(
    name = "Grupo Taxonômico",
    values = c("Amphibia" = 16, "Reptilia" = 17),
    labels = c("Anfíbios", "Répteis")
  ) +
  annotation_scale(location = "bl", width_hint = 0.25, bar_cols = c("black", "white"), text_col = "white") +
  annotation_north_arrow(
    location = "tr", which_north = "true",
    style = north_arrow_fancy_orienteering(text_col = "white", line_col = "white", fill = c("white", "gray30")),
    height = unit(1.3, "cm"), width = unit(1.3, "cm")
  ) +
  coord_sf(crs = crs_utm, expand = FALSE) +
  labs(
    title = "Distribuição da Herpetofauna de Ubatuba/SP sobre a Serra do Mar e Remanescentes Florestais",
    subtitle = "Relevo sombreado (Rayshader) + imagem orbital | Linha branca: limite municipal | Linha verde: Unidades de Conservação",
    x = "Coordenada Leste (UTM 23S - m)",
    y = "Coordenada Norte (UTM 23S - m)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title    = element_text(face = "bold", size = 12.5),
    plot.subtitle = element_text(size = 9.5, color = "gray30"),
    legend.position = "bottom",
    legend.box      = "vertical",
    legend.margin   = margin(t = 4, b = 2),
    panel.grid      = element_line(color = alpha("white", 0.15), linewidth = 0.2)
  )

arq_2d_png <- file.path(dir_figs, "Fig_Mapa_2D_Rayshader_Ubatuba_Publicacao.png")
arq_2d_pdf <- file.path(dir_figs, "Fig_Mapa_2D_Rayshader_Ubatuba_Publicacao.pdf")

ggsave(arq_2d_png, p_mapa_pub, width = 10, height = 8.5, dpi = 300)
ggsave(arq_2d_pdf, p_mapa_pub, width = 10, height = 8.5)

if (file.exists(arq_2d_png)) {
  message("✅ Mapa 2D de Publicacao salvo com sucesso em: ", arq_2d_png)
}

cat("\n==============================================================================\n")
cat(" [SCRIPT 3 CONCLUÍDO COM SUCESSO]\n")
cat(" Mapas salvos em 'figures/':\n")
cat("  1. Fig_Mapa_3D_Rayshader_Ubatuba_Serra_do_Mar.png (Cena 3D perspectiva)\n")
cat("  2. Fig_Mapa_2D_Rayshader_Ubatuba_Publicacao.png / .pdf (Pronto p/ Word)\n")
cat("==============================================================================\n\n")
# FIM
