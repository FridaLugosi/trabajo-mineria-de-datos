# scripts/01_base_de_datos.R

source("scripts/00_setup.R")

# 1. Carga y unificación de datos
train <- read_csv("data/raw/train.csv") %>% mutate(df_type = "train")
test  <- read_csv("data/raw/test.csv") %>% mutate(df_type = "test")

datos <- bind_rows(train, test)

# Exploración rápida (descomentar si es necesario)
# sum(duplicated(datos))
# table(datos$df_type)
# colSums(is.na(datos))

# 2. Data Wrangling (Limpieza estructural y tipos)
datos_limpios <- datos %>%
  select(-c(ANYO, MES)) %>% # Variable constante
  mutate(
    # Imputación de NAs estructurales
    across(
      c(starts_with("PAQ_"), starts_with("PAGO_"), starts_with("PPAL_"), 
        starts_with("ANT_"), starts_with("RESERV_"), LOW_COST, AVE, NESTR_PPAL, SITPROF), 
      ~replace_na(.x, "No aplica")
    ),
    across(starts_with("ACTI_"), ~replace_na(.x, "No")),
    across(starts_with("VIAJA_"), ~replace_na(as.character(.x), "No aplica")),
    FIDELIDAD_DEST = replace_na(as.character(FIDELIDAD_DEST), "NS/NC"),
    GRADO_SATISF = as.factor(GRADO_SATISF),
    GRADO_SATISF = fct_na_value_to_level(GRADO_SATISF, level = "NS/NC"),
    across(c(NIVELEST, RELAECON),                     
           ~replace_na(as.character(.x), "No aplica")),
    GASTO_PAQ = replace_na(GASTO_PAQ, "No aplica"),
    PAQUETE = replace_na(PAQUETE, "No aplica")
  ) %>%
  # Conversión a factores (ignorando IDs)
  mutate(across(where(is.character) & !c(ID, df_type), as.factor))

#Nueva variable del gasto
datos_limpios$log_gast_of_total <- log(datos_limpios$GASTOFI_TOTAL)

# Comprobación de missings restantes (NAs reales a tratar)
colSums(is.na(datos_limpios))

# 3. Exportación
write_csv(datos_limpios, "data/processed/datos_limpios.csv")
message("Datos limpios exportados a data/processed/datos_limpios.csv")
