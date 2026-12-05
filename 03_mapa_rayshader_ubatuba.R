# ==============================================================================
# MAPA 3D DE COBERTURA FLORESTAL E RELEVO (ESTILO FOREST COVER / RAYSHADER)
# Evidenciando as grandes porcoes de mata da Serra do Mar ate o litoral de Ubatuba
# + Versao B com pontos de encontro e coleta da herpetofauna
# Lucas Aosf
# Sat Dec 05 17:30:00 2026 ------------------------------
# ==============================================================================

# 0. GARANTIR PACOTES INSTALADOS DE FORMA SEGURA (estilo Melanophryniscus) ----
pacotes <- c(
  "tidyverse", "sf", "terra", "elevatr", "rayshader",
  "rayrender", "maptiles", "magick", "rgl", "png"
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
  library(magick)
  library(rgl)
})

sf::sf_use_s2(FALSE)
dir_base <- getwd()
dir_figs <- file.path(dir_base, "figures")
if (!dir.exists(dir_figs)) dir.create(dir_figs, recursive = TRUE)

cat("\n==============================================================================\n")
cat(" [MAPA 1 - RAYSHADER] Cobertura Florestal (Serra -> Mar) de Ubatuba/SP\n")
cat("==============================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. OBTER POLÍGONO EXATO DE UBATUBA (RECORTE OFICIAL DO IBGE - INCLUINDO ILHAS)
# ------------------------------------------------------------------------------
cat("1. Obtendo contorno oficial detalhado de Ubatuba (API IBGE 3555406)...\n")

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

crs_utm <- 31983 # SIRGAS 2000 / UTM 23S
muni_utm <- st_transform(muni_ubatuba, crs_utm)
muni_vect <- terra::vect(muni_utm)

# ------------------------------------------------------------------------------
# 2. MODELO DIGITAL DE ELEVAÇÃO (SERRA DO MAR -> PLANÍCIE COSTEIRA) RECORTADO
# ------------------------------------------------------------------------------
cat("2. Baixando DEM da Serra do Mar (zoom 12 - alta resolucao) e aplicando recorte...\n")

# Pequeno buffer apenas para o download, depois mascaramos exatamente no limite municipal
area_dl_wgs <- st_transform(st_as_sf(st_as_sfc(st_bbox(st_buffer(muni_utm, 1500)))), 4326)

dem_raw <- elevatr::get_elev_raster(locations = area_dl_wgs, z = 12, clip = "bbox")
dem_utm <- terra::rast(dem_raw) %>%
  terra::project(paste0("EPSG:", crs_utm), method = "bilinear") %>%
  terra::crop(muni_vect) %>%
  terra::mask(muni_vect)

# Garantir cota minima >= 0 na linha de costa
dem_utm[dem_utm < 0] <- 0

elmat <- rayshader::raster_to_matrix(dem_utm)
res_m <- terra::res(dem_utm)[1]
# Exagero vertical equilibrado (1.5x) para destacar toda a escarpa da Serra do Mar
z_escala <- res_m / 1.5

message("   Resolucao espacial: ", round(res_m, 1), " m | Matriz: ", nrow(elmat), " x ", ncol(elmat), " px")

# ------------------------------------------------------------------------------
# 3. ÍNDICE DE COBERTURA FLORESTAL (0-100%) E PALETA ESTILO FOREST COVER MAP
# ------------------------------------------------------------------------------
cat("3. Calculando cobertura florestal (0-100%) a partir de imagem orbital...\n")

# Baixar imagem de satelite Esri World Imagery (alta resolucao ~10-20 m)
tiles <- maptiles::get_tiles(
  x        = area_dl_wgs,
  provider = "Esri.WorldImagery",
  zoom     = 13,
  crop     = TRUE
)

tiles_utm <- terra::project(tiles, dem_utm, method = "bilinear") %>%
  terra::crop(muni_vect) %>%
  terra::mask(muni_vect)

# Calcular Indice de Folha Verde (GLI = (2G - R - B) / (2G + R + B))
# Valores altos = mata densa continua (Serra do Mar); baixos = areas urbanas/praias/afloramentos
r_band <- tiles_utm[[1]]
g_band <- tiles_utm[[2]]
b_band <- tiles_utm[[3]]

gli <- (2 * g_band - r_band - b_band) / (2 * g_band + r_band + b_band + 1e-6)

# Combinar GLI + brilho escuro de dossel (matas nativas densas tem verde mais escuro e rico)
brilho <- (r_band + g_band + b_band) / (3 * 255)
score_mata <- (gli * 1.4) + (1 - brilho) * 0.25

# Normalizar percentil 2%-98% para escala percentual de Cobertura Florestal (0 a 100%)
qs <- quantile(terra::values(score_mata), probs = c(0.03, 0.92), na.rm = TRUE)
cobertura_pct <- ((score_mata - qs[1]) / (qs[2] - qs[1])) * 100
cobertura_pct <- terra::clamp(cobertura_pct, 0, 100)

# Converter para matriz orientada para rayshader
fc_mat <- rayshader::raster_to_matrix(cobertura_pct)

# Paleta estilo Terence Teo / Forest Cover Map: Creme (0%) -> Ocre/Dourado (45%) -> Verde Floresta (100%)
paleta_forest_cover <- colorRampPalette(c(
  "#F5EFE2", # 0%   - Areia / Urbano / Solo exposto
  "#EADBB7", # 20%  - Areas abertas / Restinga rala
  "#C89D3C", # 45%  - Vegetacao secundaria / Capoeira / Transicao
  "#6B8E3D", # 70%  - Floresta em regeneracao / Encosta
  "#2F5D2B", # 88%  - Mata Atlantica densa
  "#1A3D1B"  # 100% - Floresta Ombrofila Densa primaria (Serra do Mar)
))(256)

# Criar textura RGB a partir da porcentagem de cobertura florestal
criar_textura_fc <- function(mat_pct, paleta) {
  idx <- round((mat_pct / 100) * 255) + 1
  idx[idx < 1] <- 1
  idx[idx > 256] <- 256
  cols_rgb <- col2rgb(paleta) / 255
  nr <- nrow(mat_pct)
  nc <- ncol(mat_pct)
  arr <- array(1, dim = c(nc, nr, 3)) # Nota: raster_to_matrix transpoe dimensoes
  mat_t <- t(idx)
  for (canal in 1:3) {
    v <- cols_rgb[canal, as.vector(mat_t)]
    v[is.na(v)] <- 1
    arr[, , canal] <- matrix(v, nrow = nc, ncol = nr)
  }
  arr
}

tex_floresta <- criar_textura_fc(fc_mat, paleta_forest_cover)

# Aplicar sombreamento topografico realista (ray_shade + ambient_shade) sobre o mapa de mata
mapa_floresta_3d <- tex_floresta %>%
  rayshader::add_shadow(
    rayshader::ray_shade(elmat, zscale = z_escala, sunaltitude = 38, sunangle = 315, lambert = TRUE),
    max_darken = 0.48
  ) %>%
  rayshader::add_shadow(
    rayshader::ambient_shade(elmat, zscale = z_escala, maxsearch = 30),
    max_darken = 0.42
  )

# ------------------------------------------------------------------------------
# 4. FUNÇÕES AUXILIARES PARA COMPOSIÇÃO EDITORIAL (LEGENDA + TÍTULO SERIFADO)
# ------------------------------------------------------------------------------
gerar_barra_legenda_fc <- function(paleta) {
  df_leg <- tibble(x = seq(0, 100, length.out = 256), y = 1, col = paleta)
  p_leg <- ggplot(df_leg, aes(x = x, y = y, fill = col)) +
    geom_tile(height = 0.45) +
    scale_fill_identity() +
    scale_x_continuous(breaks = c(0, 25, 50, 75, 100), expand = c(0, 0)) +
    labs(title = "COBERTURA FLORESTAL (%)", x = NULL, y = NULL) +
    theme_void() +
    theme(
      plot.title = element_text(family = "serif", size = 13, hjust = 0.5, face = "plain",
                                margin = margin(b = 4), color = "#1C1C1C"),
      axis.text.x = element_text(family = "serif", size = 12, color = "#1C1C1C",
                                 margin = margin(t = 4)),
      plot.margin = margin(8, 18, 8, 18)
    )
  arq_leg <- tempfile(fileext = ".png")
  ggsave(arq_leg, p_leg, width = 4.2, height = 0.95, dpi = 300, bg = "transparent")
  arq_leg
}

compor_layout_editorial <- function(arq_render, arq_final, subtitulo_extra = "SERRA DO MAR • MATA ATLÂNTICA") {
  img_mapa <- magick::image_read(arq_render)
  info <- magick::image_info(img_mapa)
  w <- info$width
  h <- info$height

  # 1) Colar barra de legenda centralizada no topo
  arq_leg <- gerar_barra_legenda_fc(paleta_forest_cover)
  img_leg <- magick::image_read(arq_leg) %>%
    magick::image_scale(paste0(round(w * 0.28), "x"))
  leg_info <- magick::image_info(img_leg)
  offset_x <- round((w - leg_info$width) / 2)
  img_out <- magick::image_composite(img_mapa, img_leg, offset = paste0("+", offset_x, "+", round(h * 0.03)))

  # 2) Tipografia editorial serifada no canto inferior direito (estilo Terence Teo)
  img_out <- img_out %>%
    magick::image_annotate(
      text = "MAPA DE COBERTURA FLORESTAL",
      gravity = "southeast",
      location = paste0("+", round(w * 0.045), "+", round(h * 0.145)),
      size = round(w * 0.017),
      font = "Georgia",
      color = "#2B2B2B"
    ) %>%
    magick::image_annotate(
      text = "UBATUBA",
      gravity = "southeast",
      location = paste0("+", round(w * 0.045), "+", round(h * 0.075)),
      size = round(w * 0.048),
      weight = 700,
      font = "Georgia",
      color = "#111111"
    ) %>%
    magick::image_annotate(
      text = paste0(subtitulo_extra, "\nHERPETOFAUNA TERRESTRE • AOSF ET AL."),
      gravity = "southeast",
      location = paste0("+", round(w * 0.045), "+", round(h * 0.032)),
      size = round(w * 0.0125),
      font = "Georgia",
      color = "#4A4A4A"
    )

  magick::image_write(img_out, path = arq_final, format = "png", density = "300")
  message("✅ Mapa editorial salvo em: ", arq_final)
}

# ------------------------------------------------------------------------------
# 5. RENDER 1: MAPA LIMPO DE COBERTURA FLORESTAL (SERRA DO MAR ATÉ O MAR)
# ------------------------------------------------------------------------------
cat("\n4. Renderizando Mapa A (Cobertura Florestal e Relevo Serra-Mar em recorte 3D)...\n")

try(rgl::close3d(), silent = TRUE)

mapa_floresta_3d %>%
  rayshader::plot_3d(
    heightmap   = elmat,
    zscale      = z_escala,
    fov         = 0,
    theta       = -14,    # Leve rotacao para exibir todo o paredao da Serra do Mar ate o litoral
    phi         = 58,     # Angulo elegante tipo "cutout" flutuante (como o mapa do Brasil)
    windowsize  = c(1400, 1400),
    zoom        = 0.64,
    solid       = FALSE,  # Recorte limpo sem caixa cinza ao redor!
    shadow      = TRUE,
    shadowdepth = -25,
    background  = "#FAF8F5"
  )

arq_raw_A <- tempfile(fileext = ".png")
arq_final_A <- file.path(dir_figs, "Fig_Mapa_A_Cobertura_Florestal_Ubatuba_3D.png")

# Tentar render_highquality (raytracing suave com sombras no fundo branco); fallback para render_snapshot
ok_hq <- tryCatch({
  rayshader::render_highquality(
    filename       = arq_raw_A,
    lightdirection = 305,
    lightaltitude  = 48,
    lightintensity = 650,
    samples        = 128, # Aumente para 256 ou 512 na versao final de submissao!
    width          = 2000,
    height         = 2000,
    interactive    = FALSE,
    clear          = FALSE
  )
  TRUE
}, error = function(e) {
  message("   [Info render_highquality]: Usando render_snapshot() (", e$message, ")")
  rayshader::render_snapshot(filename = arq_raw_A, clear = FALSE)
  FALSE
})

compor_layout_editorial(arq_raw_A, arq_final_A, subtitulo_extra = "SERRA DO MAR E PLANÍCIE COSTEIRA • MATA ATLÂNTICA")

# ------------------------------------------------------------------------------
# 6. RENDER 2: MESMO MODELO 3D + PONTOS DE ENCONTRO E COLETA DA HERPETOFAUNA
# ------------------------------------------------------------------------------
path_pts <- file.path(dir_base, "data/processed/herpeto_ubatuba_validated.csv")

if (file.exists(path_pts)) {
  cat("\n5. Adicionando pontos de encontro e coleta sobre o relevo para o Mapa B...\n")

  df_pts <- read_csv(path_pts, show_col_types = FALSE) %>%
    filter(!is.na(decimalLatitude) & !is.na(decimalLongitude)) %>%
    mutate(
      tipo_registro = case_when(
        str_detect(coalesce(source, ""), regex("Ciência Cidadã|iNaturalist|HumanObservation", ignore_case = TRUE)) ~ "Ciência Cidadã",
        str_detect(coalesce(source, ""), regex("Nogueira|Literatura", ignore_case = TRUE)) ~ "Literatura / Atlas",
        TRUE ~ "Coleções / Museus"
      )
    )

  pts_utm <- st_as_sf(df_pts, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326) %>%
    st_transform(crs_utm)
  pts_utm$elev_m <- terra::extract(dem_utm, terra::vect(pts_utm))[, 2]
  pts_utm <- pts_utm %>% filter(!is.na(elev_m))
  coords_utm <- st_coordinates(pts_utm)

  # Adicionar pontos na cena 3D (Laranja: Ciencia Cidada | Ciano: Museus | Magenta: Nogueira et al.)
  idx_cc  <- pts_utm$tipo_registro == "Ciência Cidadã"
  idx_mus <- pts_utm$tipo_registro == "Coleções / Museus"
  idx_lit <- pts_utm$tipo_registro == "Literatura / Atlas"

  if (any(idx_cc)) {
    rayshader::render_points(
      extent = terra::ext(dem_utm), lat = coords_utm[idx_cc, 2], long = coords_utm[idx_cc, 1],
      altitude = pts_utm$elev_m[idx_cc] + 40, zscale = z_escala, color = "#FF6D00", size = 4.5, clear_previous = FALSE
    )
  }
  if (any(idx_mus)) {
    rayshader::render_points(
      extent = terra::ext(dem_utm), lat = coords_utm[idx_mus, 2], long = coords_utm[idx_mus, 1],
      altitude = pts_utm$elev_m[idx_mus] + 60, zscale = z_escala, color = "#00E5FF", size = 5.5, clear_previous = FALSE
    )
  }
  if (any(idx_lit)) {
    rayshader::render_points(
      extent = terra::ext(dem_utm), lat = coords_utm[idx_lit, 2], long = coords_utm[idx_lit, 1],
      altitude = pts_utm$elev_m[idx_lit] + 75, zscale = z_escala, color = "#D500F9", size = 6.5, clear_previous = FALSE
    )
  }

  arq_raw_B <- tempfile(fileext = ".png")
  arq_final_B <- file.path(dir_figs, "Fig_Mapa_B_Floresta_e_Pontos_Herpetofauna_3D.png")
  rayshader::render_snapshot(filename = arq_raw_B, clear = FALSE)

  compor_layout_editorial(
    arq_raw_B,
    arq_final_B,
    subtitulo_extra = "REGISTROS VALIDADOS: LARANJA = CIÊNCIA CIDADÃ | CIANO/MAGENTA = COLEÇÕES"
  )
}

cat("\n==============================================================================\n")
cat(" [MAPAS RAYSHADER CONCLUÍDOS]\n")
cat(" Arquivos gerados em 'figures/':\n")
cat("  - Fig_Mapa_A_Cobertura_Florestal_Ubatuba_3D.png\n")
cat("  - Fig_Mapa_B_Floresta_e_Pontos_Herpetofauna_3D.png\n")
cat("==============================================================================\n\n")
# FIM
