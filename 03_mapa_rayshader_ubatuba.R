# ==============================================================================
# MAPA OFICIAL DO MANUSCRITO (RAYSHADER 3D - ESTILO FOREST COVER)
# Ubatuba/SP: Todas as areas dentro do limite municipal (com e sem mata),
# Serra do Mar, Oceano Atlantico continuo, Escala Calibrada e Rosa dos Ventos
# + Versao B com pontos de encontro e coleta da herpetofauna
# Lucas Aosf
# Sat Dec 05 18:28:00 2026 ------------------------------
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
cat(" [MAPA OFICIAL - RAYSHADER] Ubatuba/SP + Oceano Atlantico + Escala + Norte\n")
cat("==============================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. POLÍGONO EXATO DE UBATUBA E MUNICÍPIOS VIZINHOS (API IBGE)
# ------------------------------------------------------------------------------
cat("1. Carregando contorno oficial de Ubatuba e divisas vizinhas (IBGE)...\n")

baixar_muni_ibge <- function(cod_ibge) {
  u <- paste0("https://servicodados.ibge.gov.br/api/v3/malhas/municipios/", cod_ibge, "?formato=application/vnd.geo+json")
  st_read(u, quiet = TRUE) %>% st_transform(4326) %>% st_make_valid()
}

muni_ubatuba <- tryCatch({
  m <- baixar_muni_ibge("3555406")
  saveRDS(m, file.path(dir_base, "data/raw/muni_ubatuba.rds"))
  m
}, error = function(e) {
  readRDS(file.path(dir_base, "data/raw/muni_ubatuba.rds")) %>%
    st_transform(4326) %>% st_make_valid()
})

# Municipios vizinhos (Caraguatatuba, Natividade da Serra, Sao Luiz, Cunha, Paraty)
# Usados para recortar exatamente a terra vizinha e deixar o mar 100% continuo ate a costa
vizinhos_path <- file.path(dir_base, "data/raw/muni_vizinhos_ubatuba.rds")
muni_vizinhos <- tryCatch({
  cods <- c("3510500", "3532306", "3550001", "3513603", "3303807")
  lista_v <- purrr::map(cods, baixar_muni_ibge)
  v <- dplyr::bind_rows(lista_v) %>% st_union() %>% st_make_valid()
  saveRDS(v, vizinhos_path)
  v
}, error = function(e) {
  if (file.exists(vizinhos_path)) readRDS(vizinhos_path) else NULL
})

crs_utm    <- 31983 # SIRGAS 2000 / UTM 23S
muni_utm   <- st_transform(muni_ubatuba, crs_utm)
muni_vect  <- terra::vect(muni_utm)
viz_utm    <- if (!is.null(muni_vizinhos)) st_transform(muni_vizinhos, crs_utm) else NULL

# ------------------------------------------------------------------------------
# 2. DEM DA SERRA DO MAR + FAIXA CONTÍNUA DO OCEANO ATLÂNTICO
# ------------------------------------------------------------------------------
cat("2. Baixando DEM + batimetria costeira via elevatr e delimitando faixa marinha...\n")

# Envoltoria convexa suavizada (+3,2 km) para mostrar faixa oceanica limpa sem lobulos
hull_suave_utm <- st_buffer(st_convex_hull(st_union(muni_utm)), dist = 3200)
area_dl_wgs    <- st_transform(st_as_sf(st_as_sfc(st_bbox(st_buffer(hull_suave_utm, 1500)))), 4326)

dem_raw <- elevatr::get_elev_raster(locations = area_dl_wgs, z = 11, clip = "bbox")
dem_full <- terra::rast(dem_raw) %>%
  terra::project(paste0("EPSG:", crs_utm), method = "bilinear") %>%
  terra::crop(terra::vect(hull_suave_utm))

if (max(dim(dem_full)[1:2]) > 1100) {
  fator_agg <- ceiling(max(dim(dem_full)[1:2]) / 1100)
  dem_full <- terra::aggregate(dem_full, fact = fator_agg, fun = "mean", na.rm = TRUE)
}

# Rasterizacao precisa: Terra de Ubatuba vs Terra de Municipios Vizinhos vs Oceano Atlantico
muni_rast <- terra::rasterize(muni_vect, dem_full, field = 1, background = NA)
hull_rast <- terra::rasterize(terra::vect(hull_suave_utm), dem_full, field = 1, background = NA)
viz_rast  <- if (!is.null(viz_utm)) terra::rasterize(terra::vect(viz_utm), dem_full, field = 1, background = NA) else NULL

eh_terra_ubatuba <- !is.na(muni_rast)

# Tudo dentro do hull que NAO e terra de Ubatuba e NAO e terra de municipios vizinhos = Oceano Atlantico!
# (Caso falhe download de vizinhos, usa fallback por elevacao <= 1.5 m)
if (!is.null(viz_rast)) {
  cand_mar <- is.na(muni_rast) & is.na(viz_rast) & (!is.na(hull_rast))
} else {
  cand_mar <- is.na(muni_rast) & (!is.na(hull_rast)) & (dem_full <= 1.5)
}

# Manter apenas o oceano principal (elimina eventuais 1-2 pixeis de foz em divisa terrestre)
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

# Dominio final: 100% de Ubatuba (com e sem vegetacao) + Oceano Atlantico continuo
dominio_valido <- eh_terra_ubatuba | eh_mar
dominio_valido[!dominio_valido] <- NA

dem_cena <- dem_full
dem_cena[eh_terra_ubatuba & dem_cena < 0] <- 0
dem_cena[eh_mar] <- 0
dem_cena <- terra::mask(dem_cena, dominio_valido)

prof_mar <- terra::mask(dem_full, eh_mar)

elmat <- rayshader::raster_to_matrix(dem_cena)
res_m <- terra::res(dem_cena)[1]
z_escala <- res_m / 1.85

message("   Resolucao espacial: ", round(res_m, 1), " m | Matriz: ", nrow(elmat), " x ", ncol(elmat), " px")

# ------------------------------------------------------------------------------
# 3. COBERTURA FLORESTAL (0-100%, TODA ÁREA DE UBATUBA) + OCEANO EM PALETA ÚNICA
# ------------------------------------------------------------------------------
cat("3. Calculando cobertura florestal (0-100% em todo municipio) e batimetria...\n")

tiles <- maptiles::get_tiles(
  x        = area_dl_wgs,
  provider = "Esri.WorldImagery",
  zoom     = 12,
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

qs <- quantile(terra::values(score_mata), probs = c(0.03, 0.92), na.rm = TRUE)
cobertura_pct <- ((score_mata - qs[1]) / (qs[2] - qs[1])) * 100
cobertura_pct <- terra::clamp(cobertura_pct, 0, 100)

# Garantir que 100% dos pixeis dentro de Ubatuba (inclusive areas sem vegetacao/urbanas/praias) sejam exibidos (0%)
cobertura_pct[eh_terra_ubatuba & is.na(cobertura_pct)] <- 0

# Batimetria suavizada + distancia da costa para o Oceano Atlantico (sem manchas)
dist_costa <- terra::distance(muni_rast) %>% terra::mask(eh_mar)
dist_suave <- terra::focal(dist_costa, w = 9, fun = "mean", na.rm = TRUE) %>% terra::mask(eh_mar)
dist_norm  <- terra::clamp(dist_suave / 5500, 0, 1)
prof_norm  <- terra::clamp(abs(prof_mar) / 40, 0, 1)
prof_norm[is.na(prof_norm)] <- 0
indice_mar <- 101 + terra::clamp((dist_norm * 0.90 + prof_norm * 0.10) * 99, 0, 99)

paleta_forest_cover <- colorRampPalette(c(
  "#F5EFE2", "#EADBB7", "#C89D3C", "#6B8E3D", "#2F5D2B", "#1A3D1B"
))(256)

paleta_mar <- colorRampPalette(c(
  "#84B8CE", # Aguas rasas junto as praias e ilhas
  "#578FAD", # Enseadas e baias
  "#346988", # Plataforma costeira media
  "#1E4964"  # Oceano Atlantico aberto
))(256)

fc_mat <- rayshader::raster_to_matrix(cobertura_pct)

# Passo A: Textura terrestre pura (creme -> ocre -> verde floresta intenso)
tex_terra <- rayshader::height_shade(fc_mat, texture = paleta_forest_cover, range = c(0, 100))

# Passo B: Textura batimetrica pura e suave do Oceano Atlantico
mar_mat <- rayshader::raster_to_matrix(terra::ifel(eh_mar, (dist_norm * 0.90 + prof_norm * 0.10) * 100, NA))
tex_mar <- rayshader::height_shade(mar_mat, texture = paleta_mar, range = c(0, 100))

# Combinar pixel-a-pixel na mesma orientacao nativa (row, col) sem interpolacao cruzada
mar_px <- terra::as.matrix(eh_mar, wide = TRUE)
mar_px[is.na(mar_px)] <- FALSE
tex_combinada <- tex_terra
for (ch in 1:3) {
  plano_t <- tex_combinada[, , ch]
  plano_m <- tex_mar[, , ch]
  plano_t[mar_px] <- plano_m[mar_px]
  tex_combinada[, , ch] <- plano_t
}

if (dim(tex_combinada)[3] == 4) {
  dom_px <- terra::as.matrix(!is.na(dominio_valido), wide = TRUE)
  dom_px[is.na(dom_px)] <- FALSE
  tex_combinada[, , 4] <- ifelse(dom_px, 1, 0)
}

cat("   Aplicando sombreamento topografico 3D (ray_shade + ambient_shade)...\n")
mapa_oficial_3d <- tex_combinada %>%
  rayshader::add_shadow(
    rayshader::ray_shade(elmat, zscale = z_escala, sunaltitude = 38, sunangle = 315, lambert = TRUE, multicore = TRUE),
    max_darken = 0.48
  ) %>%
  rayshader::add_shadow(
    rayshader::ambient_shade(elmat, zscale = z_escala, maxsearch = 25, multicore = TRUE),
    max_darken = 0.40
  )

# Linha sutil demarcando limite municipal de Ubatuba
overlay_muni <- rayshader::generate_line_overlay(
  geometry  = muni_utm,
  extent    = terra::ext(dem_cena),
  heightmap = elmat,
  color     = "#FFFFFF",
  linewidth = 1.1
)
mapa_oficial_3d <- mapa_oficial_3d %>% rayshader::add_overlay(overlay_muni, alphalayer = 0.25)

# ------------------------------------------------------------------------------
# 4. CALIBRAÇÃO CARTOGRÁFICA EXATA (ESCALA EM KM + NORTE VERDADEIRO)
# ------------------------------------------------------------------------------
cat("\n4. Calibrando escala metrica (0-5-10 km) e direcao exata do Norte Verdadeiro...\n")

theta_cam <- -36
phi_cam   <- 17
fov_cam   <- 20
zoom_cam  <- 0.37
win_w     <- 1500
win_h     <- 1250

bb_utm <- sf::st_bbox(muni_utm)
cx <- mean(c(bb_utm["xmin"], bb_utm["xmax"]))
cy <- mean(c(bb_utm["ymin"], bb_utm["ymax"]))

ang_rad <- theta_cam * pi / 180
p_orig  <- c(cx, cy)
p_10km  <- c(cx + 10000 * cos(ang_rad), cy + 10000 * sin(ang_rad))
p_norte <- c(cx, cy + 10000)

try(rgl::close3d(), silent = TRUE)
mapa_oficial_3d %>%
  rayshader::plot_3d(
    heightmap = elmat, zscale = z_escala, fov = fov_cam,
    theta = theta_cam, phi = phi_cam,
    windowsize = c(win_w, win_h), zoom = zoom_cam,
    solid = FALSE, shadow = FALSE, background = "#FFFFFF"
  )

medir_pixel_ponto <- function(lon_x, lat_y) {
  rayshader::render_points(
    extent = terra::ext(dem_cena), lat = lat_y, long = lon_x,
    altitude = 1400, zscale = z_escala, color = "#FF0000", size = 14, clear_previous = TRUE
  )
  f_tmp <- tempfile(fileext = ".png")
  rayshader::render_snapshot(filename = f_tmp, clear = FALSE)
  img <- png::readPNG(f_tmp)
  mask <- (img[, , 1] > 0.85) & (img[, , 2] < 0.20) & (img[, , 3] < 0.20)
  rc <- which(mask, arr.ind = TRUE)
  c(x = mean(rc[, 2]), y = mean(rc[, 1]), w_img = ncol(img))
}

px_A <- medir_pixel_ponto(p_orig[1], p_orig[2])
px_B <- medir_pixel_ponto(p_10km[1], p_10km[2])
px_N <- medir_pixel_ponto(p_norte[1], p_norte[2])

frac_10km <- sqrt((px_B["x"] - px_A["x"])^2 + (px_B["y"] - px_A["y"])^2) / px_A["w_img"]
dx_norte  <- px_N["x"] - px_A["x"]
dy_norte  <- px_A["y"] - px_N["y"]
angulo_norte_deg <- atan2(dx_norte, dy_norte) * 180 / pi

message("   Calibracao: 10 km = ", round(frac_10km * 100, 1),
        "% da largura | Norte = ", round(angulo_norte_deg, 1), " graus")

try(rgl::close3d(), silent = TRUE)

# ------------------------------------------------------------------------------
# 5. COMPONENTES GRÁFICOS EDITORIAIS (BARRA DE LEGENDA, ESCALA SEM CORTE E ROSA)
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
    ymin = 0, ymax = 0.30,
    fill = c("#1C1C1C", "#FAF8F5")
  )
  df_lbl <- tibble(x = c(0, 5, 10), lab = c("0", "5", "10 km"), hjust = c(0.5, 0.5, 0.28))

  p_esc <- ggplot() +
    geom_rect(data = df_seg, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
              color = "#1C1C1C", linewidth = 0.55) +
    scale_fill_identity() +
    geom_text(data = df_lbl, aes(x = x, y = -0.35, label = lab, hjust = hjust),
              family = "serif", size = 4.0, color = "#1C1C1C") +
    coord_cartesian(xlim = c(-0.8, 14.5), ylim = c(-0.85, 0.50), clip = "off") +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))

  arq_esc <- tempfile(fileext = ".png")
  larg_total_px <- round(largura_10km_px / (10 / 15.3))
  ggsave(arq_esc, p_esc, width = larg_total_px / 300, height = (larg_total_px * 0.24) / 300,
         dpi = 300, bg = "transparent")
  arq_esc
}

gerar_rosa_ventos_editorial <- function(angulo_deg = 0) {
  ang <- (-angulo_deg) * pi / 180
  rot <- function(x, y) {
    xr <- x * cos(ang) - y * sin(ang)
    yr <- x * sin(ang) + y * cos(ang)
    tibble(x = xr, y = yr)
  }

  p_n_esq <- rot(c(0, -0.16, 0), c(1.0, 0.16, 0))
  p_n_dir <- rot(c(0,  0.16, 0), c(1.0, 0.16, 0))
  p_s_esq <- rot(c(0, -0.13, 0), c(-0.78, -0.13, 0))
  p_s_dir <- rot(c(0,  0.13, 0), c(-0.78, -0.13, 0))
  p_e_sup <- rot(c(0.75, 0.13, 0), c(0,  0.13, 0))
  p_e_inf <- rot(c(0.75, 0.13, 0), c(0, -0.13, 0))
  p_w_sup <- rot(c(-0.75, -0.13, 0), c(0,  0.13, 0))
  p_w_inf <- rot(c(-0.75, -0.13, 0), c(0, -0.13, 0))

  pos_N <- rot(0, 1.24)
  pos_S <- rot(0, -0.98)
  pos_E <- rot(0.95, 0)
  pos_W <- rot(-0.95, 0)

  p_rosa <- ggplot() +
    geom_polygon(data = p_n_esq, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_n_dir, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_s_dir, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_s_esq, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_e_sup, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_e_inf, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_w_inf, aes(x, y), fill = "#1C1C1C", color = "#1C1C1C", linewidth = 0.35) +
    geom_polygon(data = p_w_sup, aes(x, y), fill = "#FAF8F5", color = "#1C1C1C", linewidth = 0.35) +
    annotate("text", x = pos_N$x, y = pos_N$y, label = "N", family = "serif", fontface = "bold", size = 5.2, color = "#111111") +
    annotate("text", x = pos_S$x, y = pos_S$y, label = "S", family = "serif", size = 3.2, color = "#444444") +
    annotate("text", x = pos_E$x, y = pos_E$y, label = "L", family = "serif", size = 3.2, color = "#444444") +
    annotate("text", x = pos_W$x, y = pos_W$y, label = "O", family = "serif", size = 3.2, color = "#444444") +
    coord_equal(xlim = c(-1.45, 1.45), ylim = c(-1.45, 1.45), clip = "off") +
    theme_void()

  arq_rosa <- tempfile(fileext = ".png")
  ggsave(arq_rosa, p_rosa, width = 2.0, height = 2.0, dpi = 300, bg = "transparent")
  arq_rosa
}

compor_layout_oficial <- function(arq_render, arq_final, subtitulo_extra = "SERRA DO MAR E PLANÍCIE COSTEIRA • MATA ATLÂNTICA") {
  img_mapa <- magick::image_read(arq_render)
  info <- magick::image_info(img_mapa)
  w <- info$width
  h <- info$height

  # 1) Barra de Cobertura Florestal centralizada no topo
  arq_leg <- gerar_barra_legenda_fc(paleta_forest_cover)
  img_leg <- magick::image_read(arq_leg) %>%
    magick::image_scale(paste0(round(w * 0.28), "x"))
  leg_info <- magick::image_info(img_leg)
  img_out <- magick::image_composite(
    img_mapa, img_leg,
    offset = paste0("+", round((w - leg_info$width) / 2), "+", round(h * 0.028))
  )

  # 2) Rosa dos Ventos minimalista no canto superior esquerdo
  arq_rosa <- gerar_rosa_ventos_editorial(angulo_norte_deg)
  img_rosa <- magick::image_read(arq_rosa) %>%
    magick::image_scale(paste0(round(w * 0.11), "x"))
  img_out <- magick::image_composite(
    img_out, img_rosa,
    offset = paste0("+", round(w * 0.045), "+", round(h * 0.045))
  )

  # 3) Barra de Escala metrica calibrada (0 - 5 - 10 km) no canto inferior esquerdo
  larg_10km <- round(w * frac_10km)
  arq_esc <- gerar_barra_escala_editorial(larg_10km)
  img_esc <- magick::image_read(arq_esc)
  img_out <- magick::image_composite(
    img_out, img_esc,
    gravity = "southwest",
    offset = paste0("+", round(w * 0.045), "+", round(h * 0.042))
  )

  # 4) Rotulo discreto do Oceano Atlantico centralizado dentro da faixa azul marinha (visao diagonal 3D)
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

  # 5) Bloco editorial serifado no canto inferior direito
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
      text     = paste0(subtitulo_extra, "\nHERPETOFAUNA TERRESTRE • AOSF ET AL."),
      gravity  = "southeast",
      location = paste0("+", round(w * 0.045), "+", round(h * 0.032)),
      size     = round(w * 0.012), font = "Georgia", color = "#4A4A4A"
    )

  magick::image_strip(img_out) %>%
    magick::image_write(path = arq_final, format = "png", density = "300", compression = "Zip")
  message("✅ Mapa oficial salvo em: ", arq_final)
}

# ------------------------------------------------------------------------------
# 6. RENDER FINAL A: MAPA OFICIAL LIMPO (COBERTURA FLORESTAL + MAR + ESCALA + NORTE)
# ------------------------------------------------------------------------------
cat("\n5. Renderizando Mapa Oficial A em alta qualidade (render_highquality)...\n")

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
    shadowdepth = -25,
    background  = "#FAF8F5"
  )

arq_raw_A   <- tempfile(fileext = ".png")
arq_final_A <- file.path(dir_figs, "Fig_Mapa_A_Cobertura_Florestal_Ubatuba_3D.png")

tryCatch({
  rayshader::render_highquality(
    filename       = arq_raw_A,
    lightdirection = 305,
    lightaltitude  = 48,
    lightintensity = 650,
    samples        = 64,
    width          = 1560,
    height         = 1300,
    interactive    = FALSE,
    clear          = FALSE
  )
}, error = function(e) {
  message("   [Info]: Usando render_snapshot() (", e$message, ")")
  rayshader::render_snapshot(filename = arq_raw_A, clear = FALSE)
})

compor_layout_oficial(
  arq_raw_A,
  arq_final_A,
  subtitulo_extra = "SERRA DO MAR E PLANÍCIE COSTEIRA • MATA ATLÂNTICA"
)

# ------------------------------------------------------------------------------
# 7. RENDER FINAL B: MESMO MAPA OFICIAL + PONTOS DE ENCONTRO E COLETA (HIGH QUALITY)
# ------------------------------------------------------------------------------
path_pts <- file.path(dir_base, "data/processed/herpeto_ubatuba_validated.csv")

if (file.exists(path_pts)) {
  cat("\n6. Renderizando Mapa Oficial B com pontos da herpetofauna...\n")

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
  pts_utm$elev_m <- terra::extract(dem_cena, terra::vect(pts_utm))[, 2]
  pts_utm <- pts_utm %>% filter(!is.na(elev_m))
  coords_utm <- st_coordinates(pts_utm)

  idx_cc  <- pts_utm$tipo_registro == "Ciência Cidadã"
  idx_mus <- pts_utm$tipo_registro == "Coleções / Museus"
  idx_lit <- pts_utm$tipo_registro == "Literatura / Atlas"

  if (any(idx_cc)) {
    rayshader::render_points(
      extent = terra::ext(dem_cena), lat = coords_utm[idx_cc, 2], long = coords_utm[idx_cc, 1],
      altitude = pts_utm$elev_m[idx_cc] + 40, zscale = z_escala, color = "#FF6D00", size = 3.2, clear_previous = FALSE
    )
  }
  if (any(idx_mus)) {
    rayshader::render_points(
      extent = terra::ext(dem_cena), lat = coords_utm[idx_mus, 2], long = coords_utm[idx_mus, 1],
      altitude = pts_utm$elev_m[idx_mus] + 60, zscale = z_escala, color = "#00E5FF", size = 4.2, clear_previous = FALSE
    )
  }
  if (any(idx_lit)) {
    rayshader::render_points(
      extent = terra::ext(dem_cena), lat = coords_utm[idx_lit, 2], long = coords_utm[idx_lit, 1],
      altitude = pts_utm$elev_m[idx_lit] + 75, zscale = z_escala, color = "#D500F9", size = 4.8, clear_previous = FALSE
    )
  }

  arq_raw_B   <- tempfile(fileext = ".png")
  arq_final_B <- file.path(dir_figs, "Fig_Mapa_B_Floresta_e_Pontos_Herpetofauna_3D.png")
  tryCatch({
    rayshader::render_highquality(
      filename       = arq_raw_B,
      lightdirection = 305,
      lightaltitude  = 48,
      lightintensity = 650,
      samples        = 64,
      width          = 1560,
      height         = 1300,
      interactive    = FALSE,
      clear          = FALSE
    )
  }, error = function(e) {
    rayshader::render_snapshot(filename = arq_raw_B, clear = FALSE)
  })

  compor_layout_oficial(
    arq_raw_B,
    arq_final_B,
    subtitulo_extra = "REGISTROS VALIDADOS: LARANJA = CIÊNCIA CIDADÃ | CIANO/MAGENTA = COLEÇÕES"
  )
}

cat("\n==============================================================================\n")
cat(" [MAPAS OFICIAIS CONCLUÍDOS COM SUCESSO]\n")
cat("==============================================================================\n\n")
# FIM
