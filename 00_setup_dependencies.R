# ==============================================================================
# PROJETO: HERPETOFAUNA DE UBATUBA, SÃO PAULO, BRASIL
# SCRIPT 00: INSTALAÇÃO E CONFIGURAÇÃO DE PACOTES E DEPENDÊNCIAS
# Autoria: Lucas Aosf et al.
# ==============================================================================

cat("\n==================================================================\n")
cat(" [SETUP] Verificando e Instalando Dependencias do Pipeline em R\n")
cat("==================================================================\n\n")

# Lista completa de pacotes necessarios
pacotes_necessarios <- c(
  # Manipulacao e programacao funcional (tidyverse)
  "dplyr", "tidyr", "readr", "stringr", "lubridate", "purrr", "tibble", "forcats",
  # Analise espacial e SIG
  "sf", "geobr", "ggspatial", "rnaturalearth", "rnaturalearthdata",
  # Acesso a dados de biodiversidade e ciencia cidada
  "rgbif", "rinat", "httr2", "jsonlite",
  # Curadoria e limpeza de coordenadas geograficas
  "CoordinateCleaner",
  # Extracao de dados ambientais e elevacao
  "elevatr", "terra",
  # Ecologia quantitativa, rarefacao e diversidade
  "iNEXT", "vegan",
  # Visualizacao grafica de alta resolucao
  "ggplot2", "patchwork", "viridis", "scales", "ggrepel",
  # Exportacao de tabelas e relatorios
  "writexl"
)

# Identificar pacotes que ainda nao estao instalados
novos_pacotes <- pacotes_necessarios[!(pacotes_necessarios %in% installed.packages()[, "Package"])]

if (length(novos_pacotes) > 0) {
  cat(paste0("Instalando ", length(novos_pacotes), " pacote(s) ausente(s):\n"))
  print(novos_pacotes)
  install.packages(novos_pacotes, dependencies = TRUE, repos = "https://cloud.r-project.org")
} else {
  cat("[OK] Todos os pacotes necessarios ja estao instalados no sistema.\n")
}

# Verificacao de carregamento
cat("\nCarregando bibliotecas principais...\n")
sucesso <- sapply(pacotes_necessarios, function(p) {
  suppressPackageStartupMessages(require(p, character.only = TRUE))
})

if (all(sucesso)) {
  cat("\n[SUCESSO] Todas as bibliotecas foram carregadas corretamente!\n")
} else {
  pacotes_falhos <- names(sucesso)[!sucesso]
  cat(paste0("\n[AVISO] Nao foi possivel carregar: ", paste(pacotes_falhos, collapse = ", "), "\n"))
}

# Criar estrutura de diretorios caso nao exista
diretorios <- c("data/raw", "data/raw/splink", "data/processed", "data/reference", "figures", "tables")
for (d in diretorios) {
  if (!dir.exists(d)) {
    dir.create(d, recursive = TRUE)
    cat(paste0("Diretorio criado: ", d, "\n"))
  }
}

cat("\n[PRONTO] Ambiente configurado com sucesso. Prossiga para '01_download_dados.R'.\n\n")
