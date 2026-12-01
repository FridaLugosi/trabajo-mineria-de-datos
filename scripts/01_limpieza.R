# ==============================================================================
# 01_limpieza.R — Limpieza estructural (0 NAs) y exportación a .rds
# ==============================================================================

source("scripts/00_setup.R")

# ------------------------------------------------------------------------------
# 1. Carga y unificación temporal (solo para alinear reglas estructurales y factores)
# ------------------------------------------------------------------------------
na_strings <- c("", "NA", " ", "N/A")

train_raw <- read_csv("data/raw/train.csv", na = na_strings, show_col_types = FALSE) %>%
  mutate(df_type = "train")

test_raw <- read_csv("data/raw/test.csv", na = na_strings, show_col_types = FALSE) %>%
  mutate(df_type = "test")

datos <- bind_rows(train_raw, test_raw) %>%
  select(-any_of(c("ANYO", "MES"))) # Variables constantes

# ------------------------------------------------------------------------------
# 2. Imputación por lógica estructural del cuestionario INE
# ------------------------------------------------------------------------------
alojamientos_no_mercado <- c(
  "Vivienda en propiedad",
  "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
  "Viviendas de uso compartido (multipropiedad)",
  "Otros alojamientos no de mercado",
  "Viviendas intercambiadas"
)

datos <- datos %>%
  mutate(
    # Bloques omitidos completos -> Desconocido
    across(starts_with("VIAJA_"), ~ replace_na(.x, "Desconocido")),
    across(starts_with("ACTI_"),  ~ replace_na(.x, "Desconocido")),
    PAQUETE = replace_na(PAQUETE, "Desconocido"),
    
    # Variables condicionales directas -> No aplica
    NESTR_PPAL = replace_na(NESTR_PPAL, "No aplica"),
    LOW_COST   = replace_na(LOW_COST,   "No aplica"),
    AVE        = replace_na(AVE,        "No aplica"),
    across(starts_with("PAQ_"), ~ replace_na(.x, "No aplica")),
    
    # Quién paga el gasto (solo aplica a viajes laborales con desembolso)
    PAGO_ALOJA = case_when(
      !is.na(PAGO_ALOJA) ~ PAGO_ALOJA,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_ALOJA == "No" ~ "No aplica",
      is.na(PAGO_ALOJA) ~ "Desconocido"
    ),
    PAGO_TRANS = case_when(
      !is.na(PAGO_TRANS) ~ PAGO_TRANS,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_TRANS == "No" ~ "No aplica",
      is.na(PAGO_TRANS) ~ "Desconocido"
    ),
    PAGO_MANUT = case_when(
      !is.na(PAGO_MANUT) ~ PAGO_MANUT,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_BAREST == "No" ~ "No aplica",
      is.na(PAGO_MANUT) ~ "Desconocido"
    ),
    
    # Gasto en paquete turístico (no procede en desplazamientos rutinarios al trabajo)
    GASTO_PAQ = case_when(
      !is.na(GASTO_PAQ) ~ GASTO_PAQ,
      TIPOVIAJ == "Desplazamiento al centro de trabajo" ~ "No",
      is.na(GASTO_PAQ) ~ "Desconocido"
    ),
    
    # Antelación y modalidad de reserva de alojamiento
    ANT_ALOJA = case_when(
      !is.na(ANT_ALOJA) ~ ANT_ALOJA,
      NPERNOC == 0 ~ "No aplica",
      PAQ_ALOJA == "Sí" ~ "No aplica",
      ALOJAPRIN %in% alojamientos_no_mercado ~ "No aplica",
      is.na(ANT_ALOJA) ~ "Desconocido"
    ),
    RESERV_ALOJA = case_when(
      !is.na(RESERV_ALOJA) ~ RESERV_ALOJA,
      NPERNOC == 0 ~ "No aplica",
      PAQ_ALOJA == "Sí" ~ "No aplica",
      ALOJAPRIN %in% alojamientos_no_mercado ~ "No aplica",
      is.na(RESERV_ALOJA) ~ "Desconocido"
    ),
    
    # Componentes principales y reserva de transporte
    PPAL_TRANSP_PAQ = case_when(
      !is.na(PPAL_TRANSP_PAQ) ~ PPAL_TRANSP_PAQ,
      PAQ_TRANSP %in% c("No", "No aplica") ~ "No aplica",
      is.na(PPAL_TRANSP_PAQ) ~ "Desconocido"
    ),
    ANT_TRANSP = case_when(
      !is.na(ANT_TRANSP) ~ ANT_TRANSP,
      PAQ_TRANSP == "Sí" ~ "No aplica",
      TRANSPRIN == "Automóvil u otros vehículos particulares propios o cedidos" ~ "No aplica",
      is.na(ANT_TRANSP) ~ "Desconocido"
    ),
    RESERV_TRANSP = case_when(
      !is.na(RESERV_TRANSP) ~ RESERV_TRANSP,
      PAQ_TRANSP == "Sí" ~ "No aplica",
      TRANSPRIN == "Automóvil u otros vehículos particulares propios o cedidos" ~ "No aplica",
      is.na(RESERV_TRANSP) ~ "Desconocido"
    ),
    
    # Componentes principales y reserva de paquete
    PPAL_ALOJA_PAQ = case_when(
      !is.na(PPAL_ALOJA_PAQ) ~ PPAL_ALOJA_PAQ,
      NPERNOC == 0 ~ "No aplica",
      PAQUETE == "No" ~ "No aplica",
      PAQ_ALOJA %in% c("No", "No aplica") ~ "No aplica",
      is.na(PPAL_ALOJA_PAQ) ~ "Desconocido"
    ),
    ANT_PAQ = case_when(
      !is.na(ANT_PAQ) ~ ANT_PAQ,
      PAQUETE == "No" ~ "No aplica",
      is.na(ANT_PAQ) ~ "Desconocido"
    ),
    RESERV_PAQ = case_when(
      !is.na(RESERV_PAQ) ~ RESERV_PAQ,
      PAQUETE == "No" ~ "No aplica",
      is.na(RESERV_PAQ) ~ "Desconocido"
    ),
    
    # Fidelidad al destino y sociodemográficas
    FIDELIDAD_DEST = case_when(
      !is.na(FIDELIDAD_DEST) ~ FIDELIDAD_DEST,
      TIPOVIAJ == "Desplazamiento al centro de trabajo" ~ "No aplica",
      is.na(FIDELIDAD_DEST) ~ "Desconocido"
    ),
    NIVELEST = case_when(
      !is.na(NIVELEST) ~ NIVELEST,
      EDAD < 15 ~ "No aplica",
      is.na(NIVELEST) ~ "Desconocido"
    ),
    RELAECON = case_when(
      !is.na(RELAECON) ~ RELAECON,
      EDAD < 15 ~ "No aplica",
      is.na(RELAECON) ~ "Desconocido"
    ),
    # Nota: se mantiene exacto al modelo #1; probar añadir "No aplica" (menores) en CV futuro
    SITPROF = case_when(
      !is.na(SITPROF) ~ SITPROF,
      RELAECON %in% c("Jubilado", "Resto inactivos", "Parado") ~ "No aplica",
      is.na(SITPROF) ~ "Desconocido"
    )
  )

# ------------------------------------------------------------------------------
# 3. Imputación de GRADO_SATISF sin data leakage (mediana solo de train)
# ------------------------------------------------------------------------------
mediana_satisf_train <- median(
  datos$GRADO_SATISF[datos$df_type == "train"],
  na.rm = TRUE
)

datos <- datos %>%
  mutate(
    GRADO_SATISF_NA = if_else(is.na(GRADO_SATISF), 1L, 0L),
    GRADO_SATISF    = replace_na(GRADO_SATISF, mediana_satisf_train)
  )

# ------------------------------------------------------------------------------
# 4. Factorización conjunta, separación y exportación (.rds)
# ------------------------------------------------------------------------------
datos <- datos %>%
  mutate(
    across(where(is.character) & !all_of(c("ID", "df_type")), ~ replace_na(.x, "Desconocido")),
    across(where(is.character) & !all_of(c("ID", "df_type")), as.factor)
  )

train_limpio <- datos %>%
  filter(df_type == "train") %>%
  select(-df_type)

test_limpio <- datos %>%
  filter(df_type == "test") %>%
  select(-df_type, -GASTOFI_TOTAL)

stopifnot(sum(is.na(train_limpio)) == 0)
stopifnot(sum(is.na(test_limpio))  == 0)

saveRDS(train_limpio, "data/processed/datos_train_limpio.rds")
saveRDS(test_limpio,  "data/processed/datos_test_limpio.rds")

message(sprintf(
  "01_limpieza completado | Train: %d filas x %d cols | Test: %d filas x %d cols | 0 NAs",
  nrow(train_limpio), ncol(train_limpio),
  nrow(test_limpio),  ncol(test_limpio)
))