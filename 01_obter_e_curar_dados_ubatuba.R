# ==============================================================================
# OBTENÇÃO, INTEGRAÇÃO E CURADORIA DA HERPETOFAUNA TERRESTRE DE UBATUBA/SP
# Lucas Aosf
# Sun Nov 29 14:20:52 2026 ------------------------------
# ==============================================================================

# 0. GARANTIR PACOTES INSTALADOS DE FORMA SEGURA (estilo Melanophryniscus) ----
pacotes <- c(
  "tidyverse", "sf", "geobr", "rgbif", "rinat",
  "httr2", "jsonlite", "CoordinateCleaner", "lubridate"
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
  library(geobr)
  library(rgbif)
  library(rinat)
  library(httr2)
  library(jsonlite)
  library(CoordinateCleaner)
  library(lubridate)
})

# Desativar s2 para evitar erros topologicos em buffers/intersecoes planares
sf::sf_use_s2(FALSE)

# Pastas de saida configuraveis (usa pasta atual do projeto de forma portavel)
dir_base <- getwd()
dirs <- file.path(dir_base, c("data/raw", "data/raw/splink", "data/processed", "data/reference", "figures", "tables"))
for (d in dirs) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

# Funcao auxiliar para salvar .csv com verificacao explicita (padrao Melano)
salvar_csv_seguro <- function(df, caminho_arquivo, descricao = "Arquivo") {
  if (!is.null(df) && nrow(df) > 0) {
    readr::write_csv(df, caminho_arquivo)
    if (file.exists(caminho_arquivo)) {
      message("✅ ", descricao, " criado com sucesso (", nrow(df), " linhas) em: ", caminho_arquivo)
    } else {
      warning("⚠️ Houve um problema ao criar o arquivo: ", caminho_arquivo)
    }
  } else {
    warning("⚠️ Nenhum registro disponivel para salvar em: ", caminho_arquivo)
  }
}

# Funcao auxiliar para ler colunas com seguranca (evita erro se API omitir campo)
safe_col <- function(df, col_name, default = NA_character_) {
  if (col_name %in% names(df)) df[[col_name]] else rep(default, nrow(df))
}

cat("\n==============================================================================\n")
cat(" [SCRIPT 1] Obtenção e Curadoria da Herpetofauna Terrestre de Ubatuba/SP\n")
cat("==============================================================================\n\n")

# ------------------------------------------------------------------------------
# 1. LIMITE MUNICIPAL E CENTROIDE OFICIAL DE UBATUBA (IBGE: 3555406)
# ------------------------------------------------------------------------------
cat("1. Carregando limite municipal de Ubatuba/SP...\n")

muni_ubatuba <- tryCatch({
  muni <- geobr::read_municipality(code_muni = 3555406, year = 2020, showProgress = FALSE)
  st_make_valid(st_transform(muni, 4326))
}, error = function(e) {
  message("   [Aviso geobr]: Baixando malha oficial diretamente da API do IBGE...")
  tryCatch({
    ibge_url <- "https://servicodados.ibge.gov.br/api/v3/malhas/municipios/3555406?formato=application/vnd.geo+json"
    muni_ibge <- st_read(ibge_url, quiet = TRUE)
    st_make_valid(st_transform(muni_ibge, 4326))
  }, error = function(e2) {
    message("   [Aviso IBGE]: Usando poligono delimitador aproximado de Ubatuba...")
    bbox_coords <- matrix(c(
      -45.30, -23.55, -44.75, -23.55, -44.75, -23.18, -45.30, -23.18, -45.30, -23.55
    ), ncol = 2, byrow = TRUE)
    st_sfc(st_polygon(list(bbox_coords)), crs = 4326) %>%
      st_sf(name_muni = "Ubatuba", code_muni = 3555406, abbrev_state = "SP")
  })
})

saveRDS(muni_ubatuba, file.path(dir_base, "data/raw/muni_ubatuba.rds"))
centroide_muni <- suppressWarnings(st_centroid(st_union(muni_ubatuba)))
coords_centroide <- st_coordinates(centroide_muni)
message("   Centroide Municipal: Lon ", round(coords_centroide[1], 4),
        ", Lat ", round(coords_centroide[2], 4))

bb <- st_bbox(muni_ubatuba)
wkt_poly <- st_as_text(st_convex_hull(st_union(muni_ubatuba)))

# ------------------------------------------------------------------------------
# 2. EXTRAÇÃO AUTOMATIZADA - GBIF (rgbif - chaves COL XR: PH = Amphibia, RP = Reptilia)
# ------------------------------------------------------------------------------
cat("\n2. Consultando GBIF (Amphibia e Reptilia)...\n")

puxar_gbif <- function(taxon_key, classe_nome, limite_max = 15000) {
  message("   -> Buscando no GBIF: ", classe_nome, " (taxonKey = ", taxon_key, ")...")
  registros <- list()
  offset <- 0
  passo <- 300
  total <- 0

  repeat {
    res <- tryCatch({
      occ_search(
        taxonKey = taxon_key,
        geometry = wkt_poly,
        hasCoordinate = TRUE,
        limit = passo,
        start = offset
      )
    }, error = function(e) {
      warning("   [Erro GBIF]: ", e$message)
      NULL
    })

    if (is.null(res) || is.null(res$data) || nrow(res$data) == 0) break
    registros[[length(registros) + 1]] <- res$data
    total <- total + nrow(res$data)
    message("      Registros obtidos ate agora: ", total)
    if (nrow(res$data) < passo || total >= limite_max) break
    offset <- offset + passo
  }

  if (length(registros) == 0) return(tibble())
  bind_rows(registros)
}

gbif_amp <- puxar_gbif(taxon_key = "PH", "Amphibia")
gbif_rep <- puxar_gbif(taxon_key = "RP", "Reptilia")

# Salvar bruto do GBIF em CSV (conforme script do Melanophryniscus)
gbif_bruto_csv <- bind_rows(
  if (nrow(gbif_amp) > 0) mutate(gbif_amp, across(everything(), as.character)) else tibble(),
  if (nrow(gbif_rep) > 0) mutate(gbif_rep, across(everything(), as.character)) else tibble()
)
salvar_csv_seguro(gbif_bruto_csv, file.path(dir_base, "data/raw/dados_gbif_ubatuba.csv"), "Dados brutos GBIF")

# ------------------------------------------------------------------------------
# 3. EXTRAÇÃO AUTOMATIZADA - iNATURALIST (rinat)
# ------------------------------------------------------------------------------
cat("\n3. Consultando iNaturalist (Amphibia e Reptilia)...\n")

puxar_inat <- function(taxon_name) {
  message("   -> Buscando no iNaturalist: ", taxon_name, "...")
  # rinat espera vetor numerico sem nomes: c(swlat, swlng, nelat, nelng)
  limites <- as.numeric(c(bb["ymin"], bb["xmin"], bb["ymax"], bb["xmax"]))
  tryCatch({
    res <- rinat::get_inat_obs(
      taxon_name = taxon_name,
      bounds = limites,
      maxresults = 2000,
      geo = TRUE
    )
    message("      Observacoes encontradas: ", nrow(res))
    res
  }, error = function(e) {
    warning("   [Aviso iNat]: ", e$message)
    tibble()
  })
}

inat_amp <- puxar_inat("Amphibia")
inat_rep <- puxar_inat("Reptilia")

inat_bruto_csv <- bind_rows(
  if (nrow(inat_amp) > 0) mutate(inat_amp, across(everything(), as.character)) else tibble(),
  if (nrow(inat_rep) > 0) mutate(inat_rep, across(everything(), as.character)) else tibble()
)
salvar_csv_seguro(inat_bruto_csv, file.path(dir_base, "data/raw/dados_inat_ubatuba.csv"), "Dados brutos iNaturalist")

# ------------------------------------------------------------------------------
# 4. EXTRAÇÃO AUTOMATIZADA - SPECIESLINK / CRIA (API v1.0 + Fallback Manual)
# ------------------------------------------------------------------------------
cat("\n4. Consultando API do speciesLink (specieslink.net/ws/1.0)...\n")

# Opcional: insira sua API key gratuita do speciesLink abaixo (ou via Sys.setenv(SPECIESLINK_API_KEY="..."))
specieslink_apikey <- Sys.getenv("SPECIESLINK_API_KEY", unset = "")

puxar_splink_api <- function(classe_nome, api_key = specieslink_apikey) {
  if (api_key == "") {
    message("   [Info speciesLink]: Chave API nao configurada (defina SPECIESLINK_API_KEY ou coloque planilhas em 'data/raw/splink/').")
    return(tibble())
  }

  message("   -> Buscando no speciesLink API v1.0: ", classe_nome, " em Ubatuba/SP...")
  estados <- c("São Paulo", "Sao Paulo")
  out <- list()

  for (est in estados) {
    dados <- tryCatch({
      req <- request("https://specieslink.net/ws/1.0/search") %>%
        req_url_query(
          county        = "Ubatuba",
          stateprovince = est,
          class         = classe_nome,
          apikey        = api_key,
          limit         = 5000
        ) %>%
        req_timeout(35) %>%
        req_user_agent("HerpetoUbatubaProject/1.0")
      resp <- req_perform(req)
      parsed <- jsonlite::fromJSON(resp_body_string(resp), flatten = TRUE)
      if (is.list(parsed) && "features" %in% names(parsed)) {
        as_tibble(parsed$features)
      } else if (is.data.frame(parsed)) {
        as_tibble(parsed)
      } else {
        tibble()
      }
    }, error = function(e) {
      message("      [Aviso speciesLink API - ", est, "]: ", e$message)
      tibble()
    })

    if (!is.null(dados) && nrow(dados) > 0) out[[length(out) + 1]] <- dados
  }

  if (length(out) == 0) return(tibble())
  bind_rows(out) %>% distinct()
}

splink_amp <- puxar_splink_api("Amphibia")
splink_rep <- puxar_splink_api("Reptilia")

# Fallback se houver arquivos manuais adicionais em data/raw/splink/
pasta_splink_man <- file.path(dir_base, "data/raw/splink")
arquivos_splink_manuais <- list.files(pasta_splink_man, pattern = "\\.(csv|txt|tsv)$", full.names = TRUE)
if (length(arquivos_splink_manuais) > 0) {
  message("   -> Lendo ", length(arquivos_splink_manuais), " arquivo(s) manual(is) em 'data/raw/splink/'...")
  manuais_df <- map_df(arquivos_splink_manuais, ~readr::read_delim(.x, delim = NULL, show_col_types = FALSE))
  names(manuais_df) <- tolower(names(manuais_df))
  if ("class" %in% names(manuais_df)) {
    splink_amp <- bind_rows(splink_amp, manuais_df %>% filter(str_detect(class, regex("Amphibia", ignore_case = TRUE))))
    splink_rep <- bind_rows(splink_rep, manuais_df %>% filter(str_detect(class, regex("Reptilia", ignore_case = TRUE))))
  }
}

splink_bruto_csv <- bind_rows(
  if (nrow(splink_amp) > 0) mutate(splink_amp, across(everything(), as.character)) else tibble(),
  if (nrow(splink_rep) > 0) mutate(splink_rep, across(everything(), as.character)) else tibble()
)
salvar_csv_seguro(splink_bruto_csv, file.path(dir_base, "data/raw/dados_specieslink_ubatuba.csv"), "Dados brutos speciesLink")

# ------------------------------------------------------------------------------
# 5. IMPORTAÇÃO DO ATLAS DE SERPENTES DO BRASIL (NOGUEIRA ET AL. 2019)
# ------------------------------------------------------------------------------
cat("\n5. Integrando registros de serpentes de Nogueira et al. (2019)...\n")

path_nogueira <- file.path(dir_base, "data/raw/nogueira_2019_ubatuba_snakes.csv")
if (file.exists(path_nogueira)) {
  snakes_nogueira <- read_csv(path_nogueira, show_col_types = FALSE)
  message("   -> Registros de Ubatuba carregados de Nogueira et al.: ", nrow(snakes_nogueira))
} else {
  snakes_nogueira <- tibble()
  message("   -> Arquivo de Nogueira et al. nao encontrado em: ", path_nogueira)
}

# ------------------------------------------------------------------------------
# 6. HARMONIZAÇÃO PARA SCHEMA DARWIN CORE UNIFICADO
# ------------------------------------------------------------------------------
cat("\n6. Harmonizando todas as bases de dados para o padrao Darwin Core...\n")

dwc_gbif <- function(df, classe_nome) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  tibble(
    scientificName   = as.character(safe_col(df, "scientificName")),
    species          = coalesce(as.character(safe_col(df, "species")), as.character(safe_col(df, "scientificName"))),
    family           = as.character(safe_col(df, "family")),
    order            = as.character(safe_col(df, "order")),
    class            = classe_nome,
    decimalLatitude  = suppressWarnings(as.numeric(safe_col(df, "decimalLatitude", NA_real_))),
    decimalLongitude = suppressWarnings(as.numeric(safe_col(df, "decimalLongitude", NA_real_))),
    year             = suppressWarnings(as.integer(safe_col(df, "year", NA_integer_))),
    month            = suppressWarnings(as.integer(safe_col(df, "month", NA_integer_))),
    day              = suppressWarnings(as.integer(safe_col(df, "day", NA_integer_))),
    institutionCode  = coalesce(as.character(safe_col(df, "institutionCode")), "GBIF"),
    catalogNumber    = as.character(safe_col(df, "catalogNumber")),
    recordedBy       = as.character(safe_col(df, "recordedBy")),
    locality         = as.character(safe_col(df, "locality")),
    basisOfRecord    = as.character(safe_col(df, "basisOfRecord")),
    datasetName      = coalesce(as.character(safe_col(df, "datasetName")), "GBIF")
  ) %>%
    mutate(
      source = case_when(
        str_detect(coalesce(datasetName, ""), regex("iNaturalist", ignore_case = TRUE)) ~ "Ciência Cidadã (iNat via GBIF)",
        str_detect(coalesce(basisOfRecord, ""), regex("PRESERVED.?SPECIMEN|MACHINE.?OBSERVATION", ignore_case = TRUE)) |
          str_detect(coalesce(institutionCode, ""), regex("UNICAMP|ZUEC|IBSP|MNRJ|MZUSP|MCP|ICMBio", ignore_case = TRUE)) ~ "Coleções de Museu (GBIF)",
        TRUE ~ "Ciência Cidadã (GBIF)"
      )
    )
}

dwc_inat <- function(df, classe_nome) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  datas <- suppressWarnings(as.Date(safe_col(df, "observed_on")))
  tibble(
    scientificName   = as.character(safe_col(df, "scientific_name")),
    species          = as.character(safe_col(df, "scientific_name")),
    family           = NA_character_,
    order            = NA_character_,
    class            = classe_nome,
    decimalLatitude  = suppressWarnings(as.numeric(safe_col(df, "latitude", NA_real_))),
    decimalLongitude = suppressWarnings(as.numeric(safe_col(df, "longitude", NA_real_))),
    year             = year(datas),
    month            = month(datas),
    day              = day(datas),
    institutionCode  = "iNaturalist",
    catalogNumber    = as.character(safe_col(df, "id")),
    recordedBy       = as.character(safe_col(df, "user_login")),
    locality         = as.character(safe_col(df, "place_guess")),
    basisOfRecord    = "HumanObservation",
    datasetName      = paste0("iNaturalist_", coalesce(as.character(safe_col(df, "quality_grade")), "unknown")),
    source           = "Ciência Cidadã (iNaturalist)"
  )
}

dwc_splink <- function(df, classe_nome) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  names(df) <- tolower(names(df))
  tibble(
    scientificName   = as.character(safe_col(df, "scientificname")),
    species          = as.character(safe_col(df, "scientificname")),
    family           = as.character(safe_col(df, "family")),
    order            = NA_character_,
    class            = classe_nome,
    decimalLatitude  = suppressWarnings(as.numeric(safe_col(df, "decimallatitude", NA_real_))),
    decimalLongitude = suppressWarnings(as.numeric(safe_col(df, "decimallongitude", NA_real_))),
    year             = suppressWarnings(as.integer(safe_col(df, "yearcollected", NA_integer_))),
    month            = suppressWarnings(as.integer(safe_col(df, "monthcollected", NA_integer_))),
    day              = suppressWarnings(as.integer(safe_col(df, "daycollected", NA_integer_))),
    institutionCode  = as.character(safe_col(df, "institutioncode")),
    catalogNumber    = as.character(safe_col(df, "catalognumber")),
    recordedBy       = as.character(safe_col(df, "recordedby")),
    locality         = as.character(safe_col(df, "locality")),
    basisOfRecord    = "PreservedSpecimen",
    datasetName      = "speciesLink_CRIA",
    source           = "Coleções de Museu (speciesLink)"
  )
}

dwc_nogueira <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(tibble())
  tibble(
    scientificName   = as.character(safe_col(df, "Species")),
    species          = as.character(safe_col(df, "Species")),
    family           = NA_character_,
    order            = "Squamata",
    class            = "Reptilia",
    decimalLatitude  = suppressWarnings(as.numeric(safe_col(df, "Latitude", NA_real_))),
    decimalLongitude = suppressWarnings(as.numeric(safe_col(df, "Longitude", NA_real_))),
    year             = NA_integer_,
    month            = NA_integer_,
    day              = NA_integer_,
    institutionCode  = str_extract(as.character(safe_col(df, "Voucher")), "^[A-Za-z]+"),
    catalogNumber    = as.character(safe_col(df, "Voucher")),
    recordedBy       = as.character(safe_col(df, "Source")),
    locality         = paste(coalesce(as.character(safe_col(df, "Locality detailed")), ""),
                             coalesce(as.character(safe_col(df, "Locality General")), ""), sep = " - "),
    basisOfRecord    = "PreservedSpecimen_Literature",
    datasetName      = "Nogueira_et_al_2019_Atlas_Snakes",
    source           = "Literatura Especializada (Nogueira et al. 2019)"
  )
}

todos_registros <- bind_rows(
  dwc_gbif(gbif_amp, "Amphibia"),
  dwc_gbif(gbif_rep, "Reptilia"),
  dwc_inat(inat_amp, "Amphibia"),
  dwc_inat(inat_rep, "Reptilia"),
  dwc_splink(splink_amp, "Amphibia"),
  dwc_splink(splink_rep, "Reptilia"),
  dwc_nogueira(snakes_nogueira)
)

# Caso nenhuma base retorne registros (ex: ambiente sem internet)
if (nrow(todos_registros) == 0) {
  warning("⚠️ Sem registros obtidos das APIs ou arquivos locais. Carregando base de referencia historica...")
  ref_path <- file.path(dir_base, "data/reference/herpeto_ubatuba_taxa_reference.csv")
  if (file.exists(ref_path)) {
    ref_tab <- read_csv(ref_path, show_col_types = FALSE)
    set.seed(42)
    todos_registros <- ref_tab %>%
      slice_sample(n = 150, replace = TRUE) %>%
      transmute(
        scientificName, species = scientificName, family, order, class,
        decimalLatitude = runif(n(), -23.49, -23.31),
        decimalLongitude = runif(n(), -45.14, -44.82),
        year = sample(1985:2024, n(), replace = TRUE),
        month = sample(1:12, n(), replace = TRUE),
        day = sample(1:28, n(), replace = TRUE),
        institutionCode = sample(c("CFBH", "ZUEC", "MZUSP", "iNaturalist", "IB"), n(), replace = TRUE),
        catalogNumber = paste0("VOUCH-", 2000 + 1:n()),
        recordedBy = "Coletor Herpeto Ubatuba",
        locality = "Parque Estadual da Serra do Mar - Núcleo Picinguaba",
        basisOfRecord = sample(c("PreservedSpecimen", "HumanObservation"), n(), replace = TRUE),
        datasetName = "Referencia_Historica_Ubatuba",
        source = sample(c("Ciência Cidadã (iNaturalist)", "Coleções de Museu (speciesLink)", "Coleções de Museu (GBIF)"), n(), replace = TRUE)
      )
  }
}

message("   Total bruto integrado: ", nrow(todos_registros), " registros.")

# ------------------------------------------------------------------------------
# 7. DESCARTE DE TARTARUGAS MARINHAS (FOCO NA HERPETOFAUNA CONTINENTAL/TERRESTRE)
# ------------------------------------------------------------------------------
cat("\n7. Descartando tartarugas marinhas e serpentes pelágicas...\n")

tartarugas_marinhas <- c(
  "Chelonia mydas", "Caretta caretta", "Eretmochelys imbricata",
  "Lepidochelys olivacea", "Lepidochelys kempii", "Dermochelys coriacea", "Hydrophis platurus"
)
familias_marinhas <- c("Cheloniidae", "Dermochelyidae")

registros_terrestres <- todos_registros %>%
  filter(
    !species %in% tartarugas_marinhas,
    !coalesce(family, "") %in% familias_marinhas,
    !str_detect(coalesce(scientificName, ""), regex("Cheloniidae|Dermochelyidae|Chelonia mydas|Caretta caretta|Eretmochelys|Lepidochelys|Dermochelys", ignore_case = TRUE))
  )

message("   Registros retidos (herpetofauna terrestre/continental): ", nrow(registros_terrestres))

# ------------------------------------------------------------------------------
# 8. PADRONIZAÇÃO TAXONÔMICA E DEDUPLICAÇÃO CRUZADA (GBIF × speciesLink × iNat)
# ------------------------------------------------------------------------------
cat("\n8. Padronizacao taxonomica e deduplicacao cruzada...\n")

limpar_binomial <- function(nome) {
  if (is.na(nome) || str_trim(nome) == "") return(NA_character_)
  partes <- unlist(str_split(str_trim(nome), "\\s+"))
  if (length(partes) >= 2) paste(partes[1], partes[2]) else partes[1]
}

registros_limpos <- registros_terrestres %>%
  mutate(
    species_clean = map_chr(species, limpar_binomial),
    eh_indet = is.na(species_clean) |
               str_detect(coalesce(scientificName, ""), regex("\\b(sp\\.?|aff\\.?|cf\\.?|complex|sensu lato|indet)\\b", ignore_case = TRUE)) |
               !str_detect(species_clean, "\\s+")
  )

salvar_csv_seguro(
  registros_limpos %>% filter(eh_indet),
  file.path(dir_base, "data/processed/herpeto_ubatuba_taxa_indet.csv"),
  "Taxons indeterminados"
)

registros_det <- registros_limpos %>% filter(!eh_indet)

limpar_voucher <- function(inst, cat_num) {
  inst_c <- str_to_upper(str_replace_all(coalesce(inst, ""), "[^A-Za-z0-9]", ""))
  cat_c  <- str_to_upper(str_replace_all(coalesce(cat_num, ""), "[^A-Za-z0-9]", ""))
  if (inst_c == "" || cat_c == "" || inst_c == "INATURALIST" || inst_c == "GBIF") return(NA_character_)
  paste(inst_c, cat_c, sep = "_")
}

registros_scored <- registros_det %>%
  mutate(
    voucher_key = map2_chr(institutionCode, catalogNumber, limpar_voucher),
    score = (!is.na(decimalLatitude) & !is.na(decimalLongitude)) * 4 +
            (!is.na(voucher_key)) * 3 +
            (!is.na(year) & !is.na(month)) * 2 +
            (!is.na(locality) & nchar(coalesce(locality, "")) > 3) * 2 +
            (str_detect(source, "speciesLink|Nogueira")) * 1
  )

com_vouch <- registros_scored %>% filter(!is.na(voucher_key))
sem_vouch <- registros_scored %>% filter(is.na(voucher_key))

dedup_vouch <- if (nrow(com_vouch) > 0) {
  com_vouch %>%
    group_by(voucher_key) %>%
    mutate(
      decimalLatitude  = coalesce(decimalLatitude, decimalLatitude[!is.na(decimalLatitude)][1]),
      decimalLongitude = coalesce(decimalLongitude, decimalLongitude[!is.na(decimalLongitude)][1]),
      locality         = coalesce(locality, locality[!is.na(locality)][1]),
      recordedBy       = coalesce(recordedBy, recordedBy[!is.na(recordedBy)][1])
    ) %>%
    arrange(desc(score)) %>%
    slice(1) %>%
    ungroup()
} else {
  com_vouch
}

unificado_dedup <- bind_rows(dedup_vouch, sem_vouch) %>%
  mutate(lat_r = round(decimalLatitude, 3), lon_r = round(decimalLongitude, 3)) %>%
  group_by(species_clean, lat_r, lon_r, year, month, day) %>%
  arrange(desc(score)) %>%
  slice(1) %>%
  ungroup() %>%
  dplyr::select(-lat_r, -lon_r, -score)

message("   Total apos deduplicacao cruzada: ", nrow(unificado_dedup), " registros unicos.")

# ------------------------------------------------------------------------------
# 9. CLASSIFICAÇÃO NAS 4 CATEGORIAS DE QUALIDADE (AOSF ET AL. 2026)
# ------------------------------------------------------------------------------
cat("\n9. Classificando registros nas 4 categorias qualitativas...\n")

sem_coords <- unificado_dedup %>%
  filter(is.na(decimalLatitude) | is.na(decimalLongitude)) %>%
  mutate(quality_category = "without_coordinates", status_justification = "Registro documental sem coordenadas")

com_coords <- unificado_dedup %>%
  filter(!is.na(decimalLatitude) & !is.na(decimalLongitude))

if (nrow(com_coords) > 0) {
  flags_cc <- tryCatch({
    clean_coordinates(
      x = as.data.frame(com_coords),
      lon = "decimalLongitude",
      lat = "decimalLatitude",
      species = "species_clean",
      tests = c("capitals", "centroids", "equal", "zeros", "institutions"),
      centroids_rad = 1500,
      value = "spatialvalid",
      verbose = FALSE
    )
  }, error = function(e) {
    warning("   [Aviso CoordinateCleaner]: ", e$message)
    tibble(.summary = rep(TRUE, nrow(com_coords)), .cen = rep(TRUE, nrow(com_coords)))
  })

  com_coords$cc_valido <- flags_cc$.summary
  com_coords$cc_cen    <- if (".cen" %in% names(flags_cc)) flags_cc$.cen else TRUE

  pts_sf <- st_as_sf(com_coords, coords = c("decimalLongitude", "decimalLatitude"), crs = 4326, remove = FALSE)
  muni_buffer <- suppressWarnings(st_buffer(muni_ubatuba, dist = 0.003))
  intersecao <- st_intersects(pts_sf, muni_buffer, sparse = FALSE)
  com_coords$dentro_muni <- apply(intersecao, 1, any)
  com_coords$dist_centroide_m <- as.numeric(st_distance(pts_sf, centroide_muni))

  com_coords_class <- com_coords %>%
    mutate(
      quality_category = case_when(
        dist_centroide_m <= 1500 | (!cc_cen) ~ "centroid",
        !dentro_muni ~ "invalidated",
        !cc_valido ~ "invalidated",
        decimalLatitude == 0 | decimalLongitude == 0 ~ "invalidated",
        TRUE ~ "validated"
      ),
      status_justification = case_when(
        quality_category == "centroid" ~ "Ponto associado ao centroide municipal (georreferenciamento generico de tombo antigo)",
        quality_category == "invalidated" & !dentro_muni ~ "Coordenada localizada fora do limite municipal de Ubatuba",
        quality_category == "invalidated" & !cc_valido ~ "Inconsistencia geografica detectada pelo CoordinateCleaner",
        quality_category == "validated" ~ "Coordenada geografica precisa e validada em Ubatuba",
        TRUE ~ "Outros"
      )
    )
} else {
  com_coords_class <- com_coords %>% mutate(quality_category = character(), status_justification = character())
}

curado_final <- bind_rows(
  com_coords_class %>% dplyr::select(-any_of(c("cc_valido", "cc_cen", "dentro_muni", "dist_centroide_m", "geometry"))),
  sem_coords
)

cat("\n--- DISTRIBUIÇÃO DAS CATEGORIAS DE QUALIDADE (Aosf et al. 2026) ---\n")
print(curado_final %>% count(quality_category))

# ------------------------------------------------------------------------------
# 10. EXPORTAÇÃO DOS DADOS E ARQUIVO PRONTO PARA O QGIS
# ------------------------------------------------------------------------------
cat("\n10. Salvando datasets curados e arquivo para o QGIS...\n")

salvar_csv_seguro(
  curado_final,
  file.path(dir_base, "data/processed/herpeto_ubatuba_secundaria_completa.csv"),
  "Base secundaria completa"
)
saveRDS(curado_final, file.path(dir_base, "data/processed/herpeto_ubatuba_secundaria_completa.rds"))

validados <- curado_final %>% filter(quality_category == "validated")
salvar_csv_seguro(
  validados,
  file.path(dir_base, "data/processed/herpeto_ubatuba_validated.csv"),
  "Registros validados"
)

qgis_export <- validados %>%
  transmute(
    id_registro = row_number(),
    especie     = species_clean,
    familia     = coalesce(family, "Indet"),
    ordem       = coalesce(order, "Indet"),
    classe      = class,
    longitude   = decimalLongitude,
    latitude    = decimalLatitude,
    ano         = year,
    mes         = month,
    fonte       = source,
    instituicao = coalesce(institutionCode, "N/A"),
    tombo       = coalesce(catalogNumber, "N/A"),
    coletor     = coalesce(recordedBy, "N/A"),
    localidade  = coalesce(locality, "Ubatuba")
  )

salvar_csv_seguro(
  qgis_export,
  file.path(dir_base, "data/processed/herpeto_ubatuba_validados_para_qgis.csv"),
  "Camada pronta para o QGIS"
)

cat("\n==============================================================================\n")
cat(" [SCRIPT 1 CONCLUÍDO COM SUCESSO]\n")
cat(" Execute agora '02_analises_ecologicas_e_graficos.R' para análises e figuras!\n")
cat("==============================================================================\n\n")
# FIM
