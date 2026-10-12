# scripts/00_setup.R
# Este script instala (si es necesario) y carga todas las librerías del proyecto

# 1. Definimos la lista de paquetes que vamos a usar
paquetes <- 
  c("tidyverse", 
    "tidymodels", 
    "corrplot", 
    "skimr",
    "visdat",
    "SmartEDA",
    "caret",
    "mice",
    "missForest",
    "VIM",
    "inspectdf"
    )

# 2. Comprobamos cuáles de esos paquetes NO están instalados en el ordenador
paquetes_faltantes <- paquetes[!(paquetes %in% installed.packages()[,"Package"])]

# 3. Si falta alguno, se instala automáticamente
if (length(paquetes_faltantes) > 0) {
  install.packages(paquetes_faltantes)
}

# 4. Bucle para cargar todas las librerías de la lista
for (paquete in paquetes) {
  library(paquete, character.only = TRUE)
}

message("Librerías instaladas y cargadas correctamente.")
