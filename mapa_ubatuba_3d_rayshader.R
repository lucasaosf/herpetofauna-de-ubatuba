# ==============================================================================
# MAPA 3D FOTORREALISTA DE UBATUBA/SP (RAYSHADER + SATÉLITE + DEM)
# Script autossuficiente para gerar exclusivamente:
#   Fig_Mapa_A_Cobertura_Florestal_Ubatuba_3D.png
# Recursos: Ortofoto Esri.WorldImagery (z=13), DEM elevatr (z=12),
#           Oceano Atlantico continuo, Escala Metrica real e Rosa dos Ventos 3D
# Lucas Aosf
# Sun Dec 06 14:46:00 2026 ------------------------------
# ==============================================================================

# 0. GARANTIR PACOTES INSTALADOS DE FORMA SEGURA -------------------------------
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
dir_base  <- getwd()
dir_cache <- file.path(dir_base, "cache_ibge")
dir_figs  <- file.path(dir_base, "figures")
if (!dir.exists(dir_cache)) dir.create(dir_cache, recursive = TRUE)
if (!dir.exists(dir_figs))  dir.create(dir_figs, recursive = TRUE)

cat("\n==============================================================================\n")
cat(" [MAPA 3D - RAYSHADER] Ubatuba/SP + Oceano Atlantico + Escala + Norte\n")
cat("==============================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. POLÍGONO EXATO DE UBATUBA E MUNICÍPIOS VIZINHOS (API IBGE)
# ------------------------------------------------------------------------------
cat("1. Carregando contorno oficial de Ubatuba e divisas vizinhas (IBGE)...\n")

baixar_muni_ibge <- function(cod_ibge) {
  u <- paste0("https://servicodados.ibge.gov.br/api/v3/malhas/municipios/", cod_ibge, "?formato=application/vnd.geo+json")
  st_read(u, quiet = TRUE) %>% st_transform(4326) %>% st_make_valid()
}

muni_path <- file.path(dir_cache, "muni_ubatuba.rds")
muni_ubatuba <- tryCatch({
  if (file.exists(muni_path)) {
    readRDS(muni_path) %>% st_transform(4326) %>% st_make_valid()
  } else {
    m <- baixar_muni_ibge("3555406")
    saveRDS(m, muni_path)
    m
  }
}, error = function(e) {
  m <- baixar_muni_ibge("3555406")
  saveRDS(m, muni_path)
  m
})

# Municipios vizinhos (Caraguatatuba, Natividade da Serra, Sao Luiz, Cunha, Paraty)
# Usados para recortar a terra vizinha e deixar o mar 100% continuo ate a costa
vizinhos_path <- file.path(dir_cache, "muni_vizinhos_ubatuba.rds")
muni_vizinhos <- tryCatch({
  if (file.exists(vizinhos_path)) {
    readRDS(vizinhos_path)
  } else {
    cods <- c("3510500", "3532306", "3550001", "3513603", "3303807")
    lista_v <- purrr::map(cods, baixar_muni_ibge)
    v <- dplyr::bind_rows(lista_v) %>% st_union() %>% st_make_valid()
    saveRDS(v, vizinhos_path)
    v
  }
}, error = function(e) NULL)

crs_utm   <- 31983 # SIRGAS 2000 / UTM 23S
muni_utm  <- st_transform(muni_ubatuba, crs_utm)
muni_vect <- terra::vect(muni_utm)
viz_utm   <- if (!is.null(muni_vizinhos)) st_transform(muni_vizinhos, crs_utm) else NULL

# ------------------------------------------------------------------------------
# 2. DEM DA SERRA DO MAR + FAIXA CONTÍNUA DO OCEANO ATLÂNTICO
# ------------------------------------------------------------------------------
cat("2. Baixando DEM + batimetria costeira via elevatr e delimitando faixa marinha...\n")

hull_suave_utm <- st_buffer(st_convex_hull(st_union(muni_utm)), dist = 3200)
area_dl_wgs    <- st_transform(st_as_sf(st_as_sfc(st_bbox(st_buffer(hull_suave_utm, 1500)))), 4326)

dem_raw <- elevatr::get_elev_raster(locations = area_dl_wgs, z = 12, clip = "bbox")
dem_full <- terra::rast(dem_raw) %>%
  terra::project(paste0("EPSG:", crs_utm), method = "bilinear") %>%
  terra::crop(terra::vect(hull_suave_utm))

if (max(dim(dem_full)[1:2]) > 1250) {
  fator_agg <- ceiling(max(dim(dem_full)[1:2]) / 1250)
  dem_full <- terra::aggregate(dem_full, fact = fator_agg, fun = "mean", na.rm = TRUE)
}

muni_rast <- terra::rasterize(muni_vect, dem_full, field = 1, background = NA)
hull_rast <- terra::rasterize(terra::vect(hull_suave_utm), dem_full, field = 1, background = NA)
viz_rast  <- if (!is.null(viz_utm)) terra::rasterize(terra::vect(viz_utm), dem_full, field = 1, background = NA) else NULL

eh_terra_ubatuba <- !is.na(muni_rast)

if (!is.null(viz_rast)) {
  patches_viz <- terra::patches(viz_rast, directions = 8, zeroAsNA = TRUE)
  freq_viz <- terra::freq(patches_viz)
  viz_continente <- viz_rast
  if (!is.null(freq_viz) && nrow(freq_viz) > 0) {
    ilhotas_viz <- freq_viz$value[freq_viz$count < 400]
    if (length(ilhotas_viz) > 0) {
      viz_continente[patches_viz %in% ilhotas_viz] <- NA
    }
  }
  cand_mar <- is.na(muni_rast) & is.na(viz_continente) & (!is.na(hull_rast))
} else {
  cand_mar <- is.na(muni_rast) & (!is.na(hull_rast)) & (dem_full <= 1.5)
}

patches_mar <- terra::patches(cand_mar, directions = 8, zeroAsNA = TRUE)
freq_mar <- terra::freq(patches_mar)
if (!is.null(freq_mar) && nrow(freq_mar) > 0) {
  maior_patch <- freq_mar$value[which.max(freq_mar$count)]
  eh_mar <- patches_mar == maior_patch
  eh_mar[is.na(eh_mar)] <- FALSE
} else {
  eh_mar <- cand_mar
  eh_mar[is.na(eh_mar)] <- FALSE
}

dominio_valido <- eh_terra_ubatuba | eh_mar
dominio_valido[!dominio_valido] <- NA

dem_cena <- dem_full
dem_cena[eh_terra_ubatuba & dem_cena < 0] <- 0
dem_cena[eh_mar] <- 0
dem_cena <- terra::mask(dem_cena, dominio_valido)

prof_mar <- terra::mask(dem_full, eh_mar)

elmat <- rayshader::raster_to_matrix(dem_cena)
res_m <- terra::res(dem_cena)[1]
z_escala <- res_m / 1.55

message("   Resolucao espacial: ", round(res_m, 1), " m | Matriz: ", nrow(elmat), " x ", ncol(elmat), " px")

# ------------------------------------------------------------------------------
# 3. COBERTURA FLORESTAL (0-100%, ESTILO VERDE/OCRE/CREME) + OCEANO ATUAL
# ------------------------------------------------------------------------------
cat("3. Calculando cobertura florestal (0-100% em todo municipio) e oceano...\n")

tiles <- maptiles::get_tiles(
  x        = area_dl_wgs,
  provider = "Esri.WorldImagery",
  zoom     = 13,
  crop     = TRUE
)

tiles_utm <- terra::project(tiles, dem_cena, method = "bilinear") %>%
  terra::mask(muni_vect)

r_band <- tiles_utm[[1]]
g_band <- tiles_utm[[2]]
b_band <- tiles_utm[[3]]

gli <- (2 * g_band - r_band - b_band) / (2 * g_band + r_band + b_band + 1e-6)
brilho <- (r_band + g_band + b_band) / (3 * 255)
score_mata <- (gli * 1.4) + (1 - brilho) * 0.25

qs <- quantile(terra::values(score_mata), probs = c(0.03, 0.90), na.rm = TRUE)
cobertura_pct <- ((score_mata - qs[1]) / (qs[2] - qs[1])) * 100
cobertura_pct <- terra::clamp(cobertura_pct, 0, 100)

cobertura_pct[eh_terra_ubatuba & is.na(cobertura_pct)] <- 0

# Cidadezinha simulada em 3D nas areas urbanas da planicie costeira
decliv <- terra::terrain(dem_cena, v = "slope", unit = "degrees")
eh_urbano <- eh_terra_ubatuba & (cobertura_pct < 28) & (dem_cena >= 1.5) & (dem_cena <= 60) & (decliv < 14)
eh_urbano[is.na(eh_urbano)] <- FALSE

urb_px <- terra::as.matrix(eh_urbano, wide = TRUE); urb_px[is.na(urb_px)] <- FALSE
nr <- nrow(urb_px); nc <- ncol(urb_px)
urb_dens <- terra::focal(terra::ifel(eh_urbano, 1, 0), w = 7, fun = "mean", na.rm = TRUE)
dens_px  <- terra::as.matrix(urb_dens, wide = TRUE); dens_px[is.na(dens_px)] <- 0

set.seed(2026)
rr <- matrix(seq_len(nr), nrow = nr, ncol = nc)
cc <- matrix(seq_len(nc), nrow = nr, ncol = nc, byrow = TRUE)
eh_rua   <- ((rr %% 3) == 0) | ((cc %% 3) == 0)
eh_bloco <- urb_px & (!eh_rua)
eh_bloco[eh_bloco] <- runif(sum(eh_bloco)) > 0.16

alt_urb_px <- matrix(0, nrow = nr, ncol = nc)
idx_b <- which(eh_bloco)
alt_urb_px[idx_b] <- runif(length(idx_b), 24, 58) * (0.72 + 0.60 * dens_px[idx_b])

urb_add_rast <- terra::rast(dem_cena)
terra::values(urb_add_rast) <- as.vector(t(alt_urb_px))
dem_urb_cena <- dem_cena + urb_add_rast
elmat <- rayshader::raster_to_matrix(dem_urb_cena)

dist_costa <- terra::distance(muni_rast) %>% terra::mask(eh_mar)
dist_suave <- terra::focal(dist_costa, w = 13, fun = "mean", na.rm = TRUE) %>% terra::mask(eh_mar)
dist_norm  <- terra::clamp(dist_suave / 9000, 0, 1)
prof_norm  <- terra::clamp(abs(prof_mar) / 50, 0, 1)
prof_norm[is.na(prof_norm)] <- 0

paleta_forest_cover <- colorRampPalette(c(
  "#F5EFE2", "#EADBB7", "#C89D3C", "#6B8E3D", "#2F5D2B", "#173818"
))(256)

paleta_mar <- colorRampPalette(c(
  "#4D8AA6",
  "#2F6A8A",
  "#1B4A68",
  "#0F324B"
))(256)

fc_mat    <- rayshader::raster_to_matrix(cobertura_pct)
tex_terra <- rayshader::height_shade(fc_mat, texture = paleta_forest_cover, range = c(0, 100))

mar_mat <- rayshader::raster_to_matrix(terra::ifel(eh_mar, (dist_norm * 0.85 + prof_norm * 0.15) * 100, NA))
tex_mar <- rayshader::height_shade(mar_mat, texture = paleta_mar, range = c(0, 100))

mar_px <- terra::as.matrix(eh_mar, wide = TRUE); mar_px[is.na(mar_px)] <- FALSE
tex_combinada <- tex_terra
for (ch in 1:3) {
  plano_t <- tex_combinada[, , ch]
  plano_m <- tex_mar[, , ch]
  plano_t[mar_px] <- plano_m[mar_px]
  tex_combinada[, , ch] <- plano_t
}

eh_rua_urb <- urb_px & (!eh_bloco)
tex_combinada[, , 1][eh_rua_urb] <- 0.56
tex_combinada[, , 2][eh_rua_urb] <- 0.55
tex_combinada[, , 3][eh_rua_urb] <- 0.52

pal_tetos <- col2rgb(c("#EFEAE0", "#DDD4C4", "#C89578", "#B4BAC0", "#E3DACB")) / 255
idx_t <- sample(1:5, length(idx_b), replace = TRUE, prob = c(0.32, 0.25, 0.16, 0.14, 0.13))
tex_combinada[, , 1][idx_b] <- pal_tetos[1, idx_t]
tex_combinada[, , 2][idx_b] <- pal_tetos[2, idx_t]
tex_combinada[, , 3][idx_b] <- pal_tetos[3, idx_t]

if (dim(tex_combinada)[3] == 4) {
  dom_px <- terra::as.matrix(!is.na(dominio_valido), wide = TRUE); dom_px[is.na(dom_px)] <- FALSE
  tex_combinada[, , 4] <- ifelse(dom_px, 1, 0)
}

cat("   Aplicando sombreamento topografico 3D (ray_shade + ambient_shade)...\n")
ray_mat <- rayshader::ray_shade(elmat, zscale = z_escala, sunaltitude = 36, sunangle = 312, lambert = TRUE, multicore = FALSE)
amb_mat <- rayshader::ambient_shade(elmat, zscale = z_escala, maxsearch = 18, multicore = FALSE)

mapa_oficial_3d <- tex_combinada %>%
  rayshader::add_shadow(ray_mat, max_darken = 0.52) %>%
  rayshader::add_shadow(amb_mat, max_darken = 0.46)

overlay_muni <- rayshader::generate_line_overlay(
  geometry  = muni_utm,
  extent    = terra::ext(dem_cena),
  heightmap = elmat,
  color     = "#FFFFFF",
  linewidth = 0.9
)
mapa_oficial_3d <- mapa_oficial_3d %>% rayshader::add_overlay(overlay_muni, alphalayer = 0.20)

# ------------------------------------------------------------------------------
# 4. CALIBRAÇÃO CARTOGRÁFICA EXATA (ESCALA EM KM + NORTE VERDADEIRO 3D)
# ------------------------------------------------------------------------------
cat("\n4. Calibrando escala metrica (0-5-10 km) e direcao exata do Norte Verdadeiro...\n")

theta_cam <- -36
phi_cam   <- 17
fov_cam   <- 20
zoom_cam  <- 0.39
win_w     <- 960
win_h     <- 800

bb_utm <- sf::st_bbox(muni_utm)
cx <- mean(c(bb_utm["xmin"], bb_utm["xmax"]))
cy <- mean(c(bb_utm["ymin"], bb_utm["ymax"]))

p_orig_utm <- c(cx + 1500, cy - 2500)
p_orig_wgs <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(p_orig_utm), crs = crs_utm), 4326))
lon0 <- p_orig_wgs[1]; lat0 <- p_orig_wgs[2]

ang_rad <- theta_cam * pi / 180
p_10km  <- c(p_orig_utm[1] + 10000 * cos(ang_rad), p_orig_utm[2] + 10000 * sin(ang_rad))
p_norte <- as.numeric(sf::st_coordinates(sf::st_transform(
  sf::st_sfc(sf::st_point(c(lon0, lat0 + 10000 / 110750)), crs = 4326), crs_utm
)))
p_leste <- as.numeric(sf::st_coordinates(sf::st_transform(
  sf::st_sfc(sf::st_point(c(lon0 + 10000 / (111320 * cos(lat0 * pi / 180)), lat0)), crs = 4326), crs_utm
)))

elmat_flat <- elmat
elmat_flat[!is.na(elmat_flat)] <- 0
tex_flat <- rayshader::height_shade(elmat_flat)

try(rgl::close3d(), silent = TRUE)
tex_flat %>%
  rayshader::plot_3d(
    heightmap = elmat_flat, zscale = z_escala, fov = fov_cam,
    theta = theta_cam, phi = phi_cam,
    windowsize = c(win_w, win_h), zoom = zoom_cam,
    solid = FALSE, shadow = FALSE, background = "#FFFFFF"
  )

medir_pixel_ponto <- function(lon_x, lat_y) {
  rayshader::render_points(
    extent = terra::ext(dem_cena), lat = lat_y, long = lon_x,
    altitude = 15, zscale = z_escala, color = "#FF0000", size = 18, clear_previous = TRUE
  )
  f_tmp <- tempfile(fileext = ".png")
  rayshader::render_highquality(
    filename = f_tmp, samples = 4, width = 660, height = 550,
    light = FALSE, interactive = FALSE, clear = FALSE
  )
  img <- png::readPNG(f_tmp)
  mask <- (img[, , 1] > 0.70) & (img[, , 2] < 0.25) & (img[, , 3] < 0.25)
  rc <- which(mask, arr.ind = TRUE)
  c(x = mean(rc[, 2]), y = mean(rc[, 1]), w_img = ncol(img))
}

px_A <- medir_pixel_ponto(p_orig_utm[1], p_orig_utm[2])
px_B <- medir_pixel_ponto(p_10km[1], p_10km[2])
px_N <- medir_pixel_ponto(p_norte[1], p_norte[2])
px_E <- medir_pixel_ponto(p_leste[1], p_leste[2])

frac_10km <- sqrt((px_B["x"] - px_A["x"])^2 + (px_B["y"] - px_A["y"])^2) / px_A["w_img"]

vec_N_px <- c(px_N["x"] - px_A["x"], px_A["y"] - px_N["y"])
vec_E_px <- c(px_E["x"] - px_A["x"], px_A["y"] - px_E["y"])
len_E_px <- sqrt(sum(vec_E_px^2))

vE_dir <- as.numeric(vec_E_px / len_E_px)
vN_dir <- as.numeric(vec_N_px / len_E_px)

angulo_norte_deg <- atan2(vec_N_px[1], vec_N_px[2]) * 180 / pi
angulo_leste_deg <- atan2(vec_E_px[1], vec_E_px[2]) * 180 / pi

message("   Calibracao real (render_highquality 6:5): 10 km = ", round(frac_10km * 100, 1),
        "% da largura | Norte = ", round(angulo_norte_deg, 1),
        " graus | Leste = ", round(angulo_leste_deg, 1), " graus")

try(rgl::close3d(), silent = TRUE)

# ------------------------------------------------------------------------------
# 5. COMPONENTES GRÁFICOS EDITORIAIS (ESCALA REAL E ROSA DOS VENTOS 3D)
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
      plot.title  = element_text(family = "serif", size = 13, hjust = 0.5, margin = margin(b = 4), color = "#1C1C1C"),
      axis.text.x = element_text(family = "serif", size = 12, color = "#1C1C1C", margin = margin(t = 4)),
      plot.margin = margin(8, 18, 8, 18)
    )
  arq_leg <- tempfile(fileext = ".png")
  ggsave(arq_leg, p_leg, width = 4.2, height = 0.95, dpi = 300, bg = "transparent")
  arq_leg
}

gerar_barra_escala_editorial <- function(largura_10km_px) {
  df_seg <- tibble(
    xmin = c(0, 5), xmax = c(5, 10),
    ymin = 0, ymax = 0.22,
    fill = c("#1C1C1C", "#FAF8F5")
  )
  df_lbl <- tibble(x = c(0, 5, 10), lab = c("0", "5", "10 km"), hjust = c(0.5, 0.5, 0.26))

  p_esc <- ggplot() +
    geom_rect(data = df_seg, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
              color = "#1C1C1C", linewidth = 0.50) +
    scale_fill_identity() +
    geom_text(data = df_lbl, aes(x = x, y = -0.32, label = lab, hjust = hjust),
              family = "serif", size = 3.8, color = "#1C1C1C") +
    coord_cartesian(xlim = c(-0.8, 14.5), ylim = c(-0.78, 0.42), clip = "off") +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))

  arq_esc <- tempfile(fileext = ".png")
  larg_total_px <- round(largura_10km_px / (10 / 15.3))
  ggsave(arq_esc, p_esc, width = larg_total_px / 300, height = (larg_total_px * 0.20) / 300,
         dpi = 300, bg = "transparent")
  arq_esc
}

gerar_rosa_ventos_editorial <- function(vN, vE) {
  tr <- function(u, v) {
    tibble(x = u * vE[1] + v * vN[1], y = u * vE[2] + v * vN[2])
  }

  p_n_esq <- tr(c(0, -0.15, 0), c(1.0, 0.15, 0))
  p_n_dir <- tr(c(0,  0.15, 0), c(1.0, 0.15, 0))
  p_s_esq <- tr(c(0, -0.15, 0), c(-0.90, -0.15, 0))
  p_s_dir <- tr(c(0,  0.15, 0), c(-0.90, -0.15, 0))
  p_e_sup <- tr(c(0.85, 0.15, 0), c(0,  0.15, 0))
  p_e_inf <- tr(c(0.85, 0.15, 0), c(0, -0.15, 0))
  p_w_sup <- tr(c(-0.85, -0.15, 0), c(0,  0.15, 0))
  p_w_inf <- tr(c(-0.85, -0.15, 0), c(0, -0.15, 0))

  pos_N <- tr(0, 1.32)
  pos_S <- tr(0, -1.18)
  pos_E <- tr(1.06, 0)
  pos_W <- tr(-1.06, 0)

  p_rosa <- ggplot() +
    geom_polygon(data = p_n_esq, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_n_dir, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_s_dir, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_s_esq, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_e_sup, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_e_inf, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_w_inf, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_w_sup, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    annotate("text", x = pos_N$x, y = pos_N$y, label = "N", family = "serif", fontface = "bold", size = 5.8, color = "#111111") +
    annotate("text", x = pos_S$x, y = pos_S$y, label = "S", family = "serif", size = 3.8, color = "#444444") +
    annotate("text", x = pos_E$x, y = pos_E$y, label = "L", family = "serif", size = 3.8, color = "#444444") +
    annotate("text", x = pos_W$x, y = pos_W$y, label = "O", family = "serif", size = 3.8, color = "#444444") +
    coord_equal(xlim = c(-1.45, 1.45), ylim = c(-0.95, 0.95), clip = "off") +
    theme_void()

  arq_rosa <- tempfile(fileext = ".png")
  ggsave(arq_rosa, p_rosa, width = 2.4, height = 1.65, dpi = 300, bg = "transparent")
  arq_rosa
}

compor_layout_oficial <- function(arq_render, arq_final) {
  img_mapa <- magick::image_read(arq_render)
  info <- magick::image_info(img_mapa)
  w <- info$width
  h <- info$height

  arq_leg <- gerar_barra_legenda_fc(paleta_forest_cover)
  img_leg <- magick::image_read(arq_leg) %>%
    magick::image_scale(paste0(round(w * 0.28), "x"))
  leg_info <- magick::image_info(img_leg)
  img_out <- magick::image_composite(
    img_mapa, img_leg,
    offset = paste0("+", round((w - leg_info$width) / 2), "+", round(h * 0.024))
  )

  arq_rosa <- gerar_rosa_ventos_editorial(vN_dir, vE_dir)
  img_rosa <- magick::image_read(arq_rosa) %>%
    magick::image_scale(paste0(round(w * 0.145), "x"))
  img_out <- magick::image_composite(
    img_out, img_rosa,
    offset = paste0("+", round(w * 0.040), "+", round(h * 0.042))
  )

  larg_10km <- round(w * frac_10km)
  arq_esc <- gerar_barra_escala_editorial(larg_10km)
  img_esc <- magick::image_read(arq_esc)
  img_out <- magick::image_composite(
    img_out, img_esc,
    gravity = "southwest",
    offset = paste0("+", round(w * 0.042), "+", round(h * 0.025))
  )

  img_out <- img_out %>%
    magick::image_annotate(
      text     = "Oceano Atlântico",
      gravity  = "center",
      location = paste0("+", round(w * 0.145), "+", round(h * 0.115)),
      degrees  = -33,
      size     = round(w * 0.0145),
      style    = "Italic",
      font     = "Georgia",
      color    = "#EDF6FB"
    )

  img_out <- img_out %>%
    magick::image_annotate(
      text     = "MAPA DE COBERTURA FLORESTAL",
      gravity  = "southeast",
      location = paste0("+", round(w * 0.045), "+", round(h * 0.145)),
      size     = round(w * 0.017), font = "Georgia", color = "#2B2B2B"
    ) %>%
    magick::image_annotate(
      text     = "UBATUBA",
      gravity  = "southeast",
      location = paste0("+", round(w * 0.045), "+", round(h * 0.075)),
      size     = round(w * 0.048), weight = 700, font = "Georgia", color = "#111111"
    ) %>%
    magick::image_annotate(
      text     = "SERRA DO MAR E PLANÍCIE COSTEIRA • MATA ATLÂNTICA",
      gravity  = "southeast",
      location = paste0("+", round(w * 0.045), "+", round(h * 0.036)),
      size     = round(w * 0.012), font = "Georgia", color = "#4A4A4A"
    )

  img_out <- magick::image_strip(img_out)
  magick::image_write(img_out, path = arq_final, format = "png", density = "300", compression = "Zip")

  for (fator in c(0.92, 0.85, 0.78)) {
    if (file.info(arq_final)[["size"]] <= 1950000) break
    img_red <- magick::image_scale(img_out, paste0(round(w * fator), "x"))
    magick::image_write(img_red, path = arq_final, format = "png", density = "300", compression = "Zip")
  }
  message("✅ Mapa 3D salvo em: ", arq_final, " (", file.info(arq_final)[["size"]], " bytes)")
}

# ------------------------------------------------------------------------------
# 6. RENDER FINAL EM ALTA QUALIDADE (RAYSHADER + RAYRENDER)
# ------------------------------------------------------------------------------
cat("\n5. Renderizando Mapa 3D fotorrealista (render_highquality)...\n")

mapa_oficial_3d %>%
  rayshader::plot_3d(
    heightmap   = elmat,
    zscale      = z_escala,
    fov         = fov_cam,
    theta       = theta_cam,
    phi         = phi_cam,
    windowsize  = c(win_w, win_h),
    zoom        = zoom_cam,
    solid       = FALSE,
    shadow      = TRUE,
    shadowdepth = -40,
    background  = "#FAF8F5"
  )

arq_raw_A   <- tempfile(fileext = ".png")
arq_final_A <- file.path(dir_figs, "Fig_Mapa_A_Cobertura_Florestal_Ubatuba_3D.png")

tryCatch({
  rayshader::render_highquality(
    filename       = arq_raw_A,
    lightdirection = c(308, 130),
    lightaltitude  = c(36, 65),
    lightintensity = c(680, 190),
    lightcolor     = c("#FFF5E6", "#CCE3F8"),
    min_variance   = 1e-6,
    samples        = 80,
    width          = 1320,
    height         = 1100,
    interactive    = FALSE,
    clear          = TRUE
  )
}, error = function(e) {
  message("   [Info]: Usando render_snapshot() (", e$message, ")")
  rayshader::render_snapshot(filename = arq_raw_A, clear = TRUE)
})

compor_layout_oficial(arq_raw_A, arq_final_A)

cat("\n==============================================================================\n")
cat(" [MAPA 3D DE UBATUBA CONCLUÍDO COM SUCESSO]\n")
cat("==============================================================================\n\n")
# FIM
