# ==============================================================================
# 00_setup.R — Instalación, carga de librerías y verificación de carpetas
# ==============================================================================

paquetes <- c(
  "tidyverse",
  "skimr",
  "patchwork",
  "isotree",
  "ranger",
  "lightgbm"
)

paquetes_faltantes <- paquetes[!(paquetes %in% installed.packages()[, "Package"])]

if (length(paquetes_faltantes) > 0) {
  install.packages(paquetes_faltantes)
}

invisible(lapply(paquetes, function(p) {
  suppressPackageStartupMessages(library(p, character.only = TRUE))
}))

# Asegurar que existen las carpetas de salida
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("submissions",    recursive = TRUE, showWarnings = FALSE)

message("Setup completado: librerías cargadas y carpetas verificadas.")
