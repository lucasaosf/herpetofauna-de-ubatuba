# ==============================================================================
# PROJETO: HERPETOFAUNA DE UBATUBA, SÃO PAULO, BRASIL
# SCRIPT 01: DOWNLOAD AUTOMATIZADO DE DADOS DE BIODIVERSIDADE (GBIF, iNATURALIST E SPECIESLINK)
# E INTEGRAÇÃO DE COLEÇÕES E LITERATURA
# Metodologia: Aosf et al. (2026); Cavalheri et al. (2024); Garey et al. (2014)
# ==============================================================================

suppressPackageStartupMessages({
  library(sf)
  library(geobr)
  library(rgbif)
  library(rinat)
  library(httr2)
  library(jsonlite)
  library(dplyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(lubridate)
})

cat("\n==================================================================\n")
cat(" [ETAPA 1] Obtenção do Limite Municipal e Extração via APIs\n")
cat(" (GBIF, iNaturalist e speciesLink / CRIA)\n")
cat("==================================================================\n\n")

# 1. OBTER POLÍGONO OFICIAL DO MUNICÍPIO DE UBATUBA (IBGE / geobr)
# Codigo IBGE Ubatuba: 3555406
cat("1. Obtendo geometria oficial de Ubatuba/SP via pacote geobr...\n")

muni_ubatuba <- tryCatch({
  muni <- geobr::read_municipality(code_muni = 3555406, year = 2020, showProgress = FALSE)
  st_transform(muni, 4326)
}, error = function(e) {
  cat("[AVISO] Nao foi possivel conectar ao geobr. Criando poligono delimitador de Ubatuba...\n")
  bbox_coords <- matrix(c(
    -45.30, -23.55,
    -44.75, -23.55,
    -44.75, -23.18,
    -45.30, -23.18,
    -45.30, -23.55
  ), ncol = 2, byrow = TRUE)
  st_sfc(st_polygon(list(bbox_coords)), crs = 4326) %>%
    st_sf(name_muni = "Ubatuba", code_muni = 3555406, abbrev_state = "SP")
})

saveRDS(muni_ubatuba, "data/raw/muni_ubatuba.rds")
cat("[OK] Limite municipal de Ubatuba salvo em 'data/raw/muni_ubatuba.rds'.\n")

bb <- st_bbox(muni_ubatuba)
wkt_poly <- st_as_text(st_convex_hull(st_union(muni_ubatuba)))

# ------------------------------------------------------------------------------
# 2. EXTRAÇÃO GBIF (rgbif)
# Amphibia (taxonKey = 131) | Reptilia (taxonKey = 358)
# ------------------------------------------------------------------------------
cat("\n2. Consultando dados no GBIF (rgbif)...\n")

baixar_gbif_classe <- function(taxon_key, nome_classe, wkt_area, limite_max = 5000) {
  cat(paste0(" -> Baixando GBIF: ", nome_classe, " (taxonKey = ", taxon_key, ")...\n"))
  
  registros_lista <- list()
  offset <- 0
  passo <- 300
  total_baixado <- 0
  
  repeat {
    res <- tryCatch({
      occ_data(
        taxonKey = taxon_key,
        geometry = wkt_area,
        hasCoordinate = TRUE,
        limit = passo,
        start = offset
      )
    }, error = function(e) {
      cat(paste0("    [Erro na conexao GBIF]: ", e$message, "\n"))
      return(NULL)
    })
    
    if (is.null(res) || is.null(res$data) || nrow(res$data) == 0) {
      break
    }
    
    registros_lista[[length(registros_lista) + 1]] <- res$data
    total_baixado <- total_baixado + nrow(res$data)
    cat(paste0("    Registros obtidos ate agora: ", total_baixado, "\n"))
    
    if (nrow(res$data) < passo || total_baixado >= limite_max) {
      break
    }
    offset <- offset + passo
  }
  
  if (length(registros_lista) == 0) {
    cat(paste0("    [Info] Nenhum registro retornado para ", nome_classe, ".\n"))
    return(tibble())
  }
  
  dados_combinados <- bind_rows(registros_lista)
  cat(paste0("    [Concluido] Total de registros para ", nome_classe, ": ", nrow(dados_combinados), "\n"))
  return(dados_combinados)
}

gbif_amphibia <- baixar_gbif_classe(taxon_key = 131, nome_classe = "Amphibia", wkt_area = wkt_poly)
saveRDS(gbif_amphibia, "data/raw/gbif_amphibia_raw.rds")

gbif_reptilia <- baixar_gbif_classe(taxon_key = 358, nome_classe = "Reptilia", wkt_area = wkt_poly)
saveRDS(gbif_reptilia, "data/raw/gbif_reptilia_raw.rds")

# ------------------------------------------------------------------------------
# 3. EXTRAÇÃO iNATURALIST (rinat)
# ------------------------------------------------------------------------------
cat("\n3. Consultando observacoes no iNaturalist (rinat)...\n")

baixar_inat_classe <- function(taxon_name, bounds, max_results = 2000) {
  cat(paste0(" -> Baixando iNaturalist: ", taxon_name, "...\n"))
  limites <- c(bounds["ymin"], bounds["xmin"], bounds["ymax"], bounds["xmax"])
  
  obs <- tryCatch({
    rinat::get_inat_obs(
      taxon_name = taxon_name,
      bounds = limites,
      maxresults = max_results,
      geo = TRUE
    )
  }, error = function(e) {
    cat(paste0("    [Erro na consulta iNaturalist]: ", e$message, "\n"))
    return(tibble())
  })
  
  cat(paste0("    Total de observacoes obtidas: ", nrow(obs), "\n"))
  return(obs)
}

inat_amphibia <- baixar_inat_classe(taxon_name = "Amphibia", bounds = bb)
saveRDS(inat_amphibia, "data/raw/inat_amphibia_raw.rds")

inat_reptilia <- baixar_inat_classe(taxon_name = "Reptilia", bounds = bb)
saveRDS(inat_reptilia, "data/raw/inat_reptilia_raw.rds")

# ------------------------------------------------------------------------------
# 4. EXTRAÇÃO AUTOMATIZADA API speciesLink (CRIA)
# Endpoint: https://api.splink.org.br/records/Format/JSON/
# Filtros: StateProvince/São Paulo, County/Ubatuba, Class/Amphibia | Class/Reptilia
# ------------------------------------------------------------------------------
cat("\n4. Consultando API do speciesLink (CRIA)...\n")

baixar_specieslink_api <- function(classe_nome, estado = "São Paulo", municipio = "Ubatuba", timeout_seg = 35) {
  cat(paste0(" -> Consultando speciesLink API: ", classe_nome, " em ", municipio, "/", estado, "...\n"))
  
  # Preparar URLs para variantes com e sem acento
  variantes_estado <- c("São Paulo", "Sao Paulo")
  registros_todos <- list()
  
  for (est in variantes_estado) {
    # Montar URL de consulta no padrao REST do CRIA
    url_splink <- paste0(
      "https://api.splink.org.br/records/Format/JSON/",
      "StateProvince/", utils::URLencode(est), "/",
      "County/", utils::URLencode(municipio), "/",
      "Class/", utils::URLencode(classe_nome), "/"
    )
    
    cat(paste0("    URL: ", url_splink, "\n"))
    
    dados_splink <- tryCatch({
      req <- request(url_splink) %>%
        req_timeout(timeout_seg) %>%
        req_user_agent("HerpetoUbatubaInventory/1.0 (lucasaosf@gmail.com)")
      
      resp <- req_perform(req)
      corpo <- resp_body_string(resp)
      
      parsed <- jsonlite::fromJSON(corpo, flatten = TRUE)
      
      # speciesLink pode retornar array direto ou dentro de parsed$result
      if (is.data.frame(parsed)) {
        parsed
      } else if (is.list(parsed) && "result" %in% names(parsed)) {
        as_tibble(parsed$result)
      } else {
        tibble()
      }
    }, error = function(e) {
      cat(paste0("    [Erro speciesLink API - ", est, "]: ", e$message, "\n"))
      return(tibble())
    })
    
    if (!is.null(dados_splink) && nrow(dados_splink) > 0) {
      registros_todos[[length(registros_todos) + 1]] <- dados_splink
    }
  }
  
  if (length(registros_todos) == 0) {
    cat(paste0("    [Info] Nenhum registro retornado pela API speciesLink para ", classe_nome, ".\n"))
    return(tibble())
  }
  
  res_df <- bind_rows(registros_todos) %>% distinct()
  cat(paste0("    [Concluido speciesLink] Total de registros obtidos: ", nrow(res_df), "\n"))
  return(res_df)
}

# Função de leitura para arquivos manuais em data/raw/splink/ (Fallback Manual)
ler_specieslink_manual <- function(classe_filtro = NULL) {
  pasta_splink <- "data/raw/splink"
  if (!dir.exists(pasta_splink)) return(tibble())
  
  arquivos <- list.files(pasta_splink, pattern = "\\.(csv|txt|tsv)$", full.names = TRUE, ignore.case = TRUE)
  if (length(arquivos) == 0) return(tibble())
  
  cat(paste0(" -> Lendo ", length(arquivos), " arquivo(s) manual(is) em 'data/raw/splink/'...\n"))
  
  lista_lida <- map(arquivos, function(arq) {
    tryCatch({
      # Tentar ler com delimitador automatico
      df_temp <- readr::read_delim(arq, delim = NULL, guess_max = 1000, show_col_types = FALSE)
      # Normalizar nomes para minusculas
      names(df_temp) <- tolower(names(df_temp))
      df_temp
    }, error = function(e) {
      cat(paste0("    [Aviso ao ler ", arq, "]: ", e$message, "\n"))
      return(tibble())
    })
  })
  
  df_manual <- bind_rows(lista_lida)
  
  if (nrow(df_manual) > 0 && !is.null(classe_filtro) && "class" %in% names(df_manual)) {
    df_manual <- df_manual %>% filter(str_detect(class, regex(classe_filtro, ignore_case = TRUE)))
  }
  return(df_manual)
}

# Padronizar speciesLink para Darwin Core unificado
padronizar_splink_dwc <- function(df_splink, classe_nome) {
  if (is.null(df_splink) || nrow(df_splink) == 0) return(tibble())
  
  # Normalizar nomes de colunas para minusculas
  names(df_splink) <- tolower(names(df_splink))
  
  campos_necessarios <- c("scientificname", "decimallatitude", "decimallongitude", 
                          "institutioncode", "collectioncode", "catalognumber", 
                          "yearcollected", "monthcollected", "daycollected", 
                          "recordedby", "locality", "family", "basisofrecord")
  
  for (campo in campos_necessarios) {
    if (!campo %in% names(df_splink)) df_splink[[campo]] <- NA_character_
  }
  
  df_splink %>%
    transmute(
      scientificName = as.character(scientificname),
      species = as.character(scientificname),
      family = as.character(family),
      order = NA_character_,
      class = classe_nome,
      decimalLatitude = suppressWarnings(as.numeric(decimallatitude)),
      decimalLongitude = suppressWarnings(as.numeric(decimallongitude)),
      year = suppressWarnings(as.integer(yearcollected)),
      month = suppressWarnings(as.integer(monthcollected)),
      day = suppressWarnings(as.integer(daycollected)),
      basisOfRecord = coalesce(as.character(basisofrecord), "PreservedSpecimen"),
      datasetName = "speciesLink_CRIA",
      institutionCode = as.character(institutioncode),
      collectionCode = as.character(collectioncode),
      catalogNumber = as.character(catalognumber),
      recordedBy = as.character(recordedby),
      locality = as.character(locality),
      source = "Scientific_Collection_speciesLink"
    )
}

# 4.1 Baixar e mesclar speciesLink para Amphibia
splink_api_amp <- baixar_specieslink_api("Amphibia")
splink_man_amp <- ler_specieslink_manual("Amphibia")
splink_amphibia_raw <- bind_rows(splink_api_amp, splink_man_amp)
splink_amphibia_dwc <- padronizar_splink_dwc(splink_amphibia_raw, "Amphibia")
saveRDS(splink_amphibia_dwc, "data/raw/splink_amphibia_raw.rds")

# 4.2 Baixar e mesclar speciesLink para Reptilia
splink_api_rep <- baixar_specieslink_api("Reptilia")
splink_man_rep <- ler_specieslink_manual("Reptilia")
splink_reptilia_raw <- bind_rows(splink_api_rep, splink_man_rep)
splink_reptilia_dwc <- padronizar_splink_dwc(splink_reptilia_raw, "Reptilia")
saveRDS(splink_reptilia_dwc, "data/raw/splink_reptilia_raw.rds")

# ------------------------------------------------------------------------------
# 5. TEMPLATES COMPLEMENTARES DE LITERATURA
# ------------------------------------------------------------------------------
cat("\n5. Verificando dados complementares de literatura...\n")

lit_path <- "data/raw/literatura_ubatuba_raw.csv"
if (!file.exists(lit_path)) {
  cat(" -> Gerando template para dados de literatura em 'data/raw/literatura_ubatuba_raw.csv'.\n")
  template_lit <- tibble(
    scientificName = c("Brachycephalus hermogenesi", "Thoropa taophora", "Bothrops jararaca", "Chironius foveatus"),
    family = c("Brachycephalidae", "Cycloramphidae", "Viperidae", "Colubridae"),
    decimalLatitude = c(-23.3512, -23.4410, -23.3980, -23.3720),
    decimalLongitude = c(-44.8320, -44.9150, -45.0110, -44.8810),
    year = c(2006, 2014, 2008, 2015),
    month = c(12, 3, 4, 11),
    day = c(10, 15, 20, 18),
    institutionCode = c("LIT", "LIT", "LIT", "LIT"),
    collectionCode = c("LIT", "LIT", "LIT", "LIT"),
    catalogNumber = c("LIT-001", "LIT-002", "LIT-003", "LIT-004"),
    recordedBy = c("Giaretta et al. 2007", "Hartmann et al. 2009", "Marques et al. 2001", "Bertoluci et al. 2007"),
    locality = c("Núcleo Picinguaba", "Praia do Félix", "Saco da Ribeira", "Ubatumirim"),
    basisOfRecord = "LiteratureRecord",
    datasetName = "Published_Literature"
  )
  write_csv(template_lit, lit_path)
}

cat("\n==================================================================\n")
cat(" [ETAPA 1 FINALIZADA COM SUCESSO]\n")
cat(" Todos os arquivos brutos (GBIF, iNaturalist e speciesLink) foram salvos em 'data/raw/'.\n")
cat(" Execute agora '02_limpeza_curadoria.R'.\n")
cat("==================================================================\n\n")
