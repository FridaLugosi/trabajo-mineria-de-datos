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
  mutate(
    # Imputación de NAs estructurales (Forzando as.character para evitar errores de tipo)
    across(
      c(starts_with("PAQ_"), starts_with("PAGO_"), starts_with("PPAL_"), 
        starts_with("ANT_"), starts_with("RESERV_"), LOW_COST, AVE, NESTR_PPAL, SITPROF, PAQUETE), 
      ~replace_na(as.character(.x), "No aplica")
    ),
    across(starts_with("ACTI_"), ~replace_na(as.character(.x), "No aplica")),
    across(starts_with("VIAJA_"), ~replace_na(as.character(.x), "No aplica")),
    across(c(NIVELEST, RELAECON), ~replace_na(as.character(.x), "No aplica")),
  ) %>%
  mutate(across(where(is.character) & !any_of(c("ID", "df_type")), as.factor))

#Nueva variable del gasto
datos_limpios <- datos_limpios %>%
  mutate(
    LOG_GAST_OF_TOTAL = if_else(df_type == "train", log1p(GASTOFI_TOTAL), NA_real_)
  )
datos_limpios$CCAA_RESIDENCIA <- factor(datos_limpios$CCAA_RESIDENCIA)


datos_limpios_conTODAS <- datos_limpios
datos_limpios_sin <- select(-c(ANYO, MES, MIEMV, DESTESP, GASTO_PAQ))


# Comprobación de missings restantes (NAs reales a tratar)
colSums(is.na(datos_limpios))

# 3. Exportación
write_csv(datos_limpios, "data/processed/datos_limpios_conTODAS.csv")
message("Datos limpios exportados a data/processed/datos_limpios_conTODAS.csv")
write_csv(datos_limpios, "data/processed/datos_limpios_sin.csv")
message("Datos limpios exportados a data/processed/datos_limpios_sin.csv")


