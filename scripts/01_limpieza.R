# ==============================================================================
# 01_limpieza.R — Limpieza estructural INE (0 NAs) y exportación a .rds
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
  select(-any_of(c("ANYO", "MES"))) # Variables constantes en train y test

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

motivos_sin_satisf_exactos <- c(
  "Desplazamiento al centro de trabajo",
  "Otros motivos de educación y formación",
  "Otros motivos personales*"
)

datos <- datos %>%
  mutate(
    # Auxiliares temporales de filtro estructural INE
    .es_commuting = TIPOVIAJ == "Desplazamiento al centro de trabajo",
    .es_salud     = coalesce(startsWith(MOTIV, "Tratamiento de salud"), FALSE),
    .sin_satisf   = MOTIV %in% motivos_sin_satisf_exactos |
      .es_salud |
      coalesce(startsWith(MOTIV, "Visitas a familiares o amigos"), FALSE),
    
    # Bloque acompañantes y paquete (134 NAs = 100% desplazamiento al trabajo)
    across(starts_with("VIAJA_"), ~ case_when(
      !is.na(.x)    ~ .x,
      .es_commuting ~ "No aplica",
      TRUE          ~ "Desconocido"
    )),
    PAQUETE = case_when(
      !is.na(PAQUETE) ~ PAQUETE,
      .es_commuting   ~ "No aplica",
      TRUE            ~ "Desconocido"
    ),
    
    # Bloque actividades (100% NA en desplazamiento al trabajo y salud)
    across(starts_with("ACTI_"), ~ case_when(
      !is.na(.x)               ~ .x,
      .es_commuting | .es_salud ~ "No aplica",
      TRUE                     ~ "Desconocido"
    )),
    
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
      TRUE ~ "Desconocido"
    ),
    PAGO_TRANS = case_when(
      !is.na(PAGO_TRANS) ~ PAGO_TRANS,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_TRANS == "No" ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    PAGO_MANUT = case_when(
      !is.na(PAGO_MANUT) ~ PAGO_MANUT,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_BAREST == "No" ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    
    # Gasto en paquete turístico (se mantiene binario Sí/No)
    GASTO_PAQ = case_when(
      !is.na(GASTO_PAQ) ~ GASTO_PAQ,
      .es_commuting     ~ "No",
      TRUE              ~ "Desconocido"
    ),
    
    # Antelación y modalidad de reserva de alojamiento ("No procede" queda intacto)
    ANT_ALOJA = case_when(
      !is.na(ANT_ALOJA) ~ ANT_ALOJA,
      .es_commuting     ~ "No aplica",
      PAQ_ALOJA == "Sí" ~ "No aplica",
      ALOJAPRIN %in% alojamientos_no_mercado ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    RESERV_ALOJA = case_when(
      !is.na(RESERV_ALOJA) ~ RESERV_ALOJA,
      .es_commuting        ~ "No aplica",
      PAQ_ALOJA == "Sí"    ~ "No aplica",
      ALOJAPRIN %in% alojamientos_no_mercado ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    
    # Componentes principales y reserva de transporte
    PPAL_TRANSP_PAQ = case_when(
      !is.na(PPAL_TRANSP_PAQ) ~ PPAL_TRANSP_PAQ,
      PAQ_TRANSP %in% c("No", "No aplica") ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    ANT_TRANSP = case_when(
      !is.na(ANT_TRANSP) ~ ANT_TRANSP,
      .es_commuting      ~ "No aplica",
      PAQ_TRANSP == "Sí" ~ "No aplica",
      TRANSPRIN == "Automóvil u otros vehículos particulares propios o cedidos" ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    RESERV_TRANSP = case_when(
      !is.na(RESERV_TRANSP) ~ RESERV_TRANSP,
      .es_commuting         ~ "No aplica",
      PAQ_TRANSP == "Sí"    ~ "No aplica",
      TRANSPRIN == "Automóvil u otros vehículos particulares propios o cedidos" ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    
    # Componentes principales y reserva de paquete
    PPAL_ALOJA_PAQ = case_when(
      !is.na(PPAL_ALOJA_PAQ) ~ PPAL_ALOJA_PAQ,
      PAQUETE %in% c("No", "No aplica")    ~ "No aplica",
      PAQ_ALOJA %in% c("No", "No aplica")  ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    ANT_PAQ = case_when(
      !is.na(ANT_PAQ)                   ~ ANT_PAQ,
      PAQUETE %in% c("No", "No aplica") ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    RESERV_PAQ = case_when(
      !is.na(RESERV_PAQ)                ~ RESERV_PAQ,
      PAQUETE %in% c("No", "No aplica") ~ "No aplica",
      TRUE ~ "Desconocido"
    ),
    
    # Fidelidad al destino (5 motivos con 100% NA estructural en INE)
    FIDELIDAD_DEST = case_when(
      !is.na(FIDELIDAD_DEST) ~ FIDELIDAD_DEST,
      .sin_satisf            ~ "No aplica",
      TRUE                   ~ "Desconocido"
    ),
    
    # Sociodemográficas: los 37 NAs corresponden exactamente a EDAD == 15
    NIVELEST = case_when(
      !is.na(NIVELEST) ~ NIVELEST,
      EDAD == 15       ~ "No aplica",
      TRUE             ~ "Desconocido"
    ),
    RELAECON = case_when(
      !is.na(RELAECON) ~ RELAECON,
      EDAD == 15       ~ "No aplica",
      TRUE             ~ "Desconocido"
    ),
    SITPROF = case_when(
      !is.na(SITPROF) ~ SITPROF,
      RELAECON %in% c("Jubilado", "Resto inactivos", "Parado", "No aplica") ~ "No aplica",
      TRUE ~ "Desconocido"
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
    GRADO_SATISF_ESTADO = case_when(
      !is.na(GRADO_SATISF) ~ "Informado",
      .sin_satisf          ~ "No aplica",
      TRUE                 ~ "Desconocido"
    ),
    GRADO_SATISF = replace_na(GRADO_SATISF, mediana_satisf_train)
  ) %>%
  select(-.es_commuting, -.es_salud, -.sin_satisf)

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

# Verificación rápida de residuales "Desconocido" en train
desc_resumen <- map_dfr(
  names(train_limpio)[sapply(train_limpio, is.factor)],
  ~ tibble(col = .x, n_desconocido = sum(train_limpio[[.x]] == "Desconocido"))
) %>%
  filter(n_desconocido > 0) %>%
  arrange(desc(n_desconocido))

cat("\nColumnas con casos residuales 'Desconocido' en train:\n")
print(desc_resumen, n = 35)

message(sprintf(
  "01_limpieza completado | Train: %d filas x %d cols | Test: %d filas x %d cols | 0 NAs",
  nrow(train_limpio), ncol(train_limpio),
  nrow(test_limpio),  ncol(test_limpio)
))