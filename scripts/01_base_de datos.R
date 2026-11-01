# scripts/01_base_de_datos.R

source("scripts/00_setup.R")

# 1. Carga y unificación de datos
train <- read_csv("data/raw/train.csv") %>% mutate(df_type = "train")
test  <- read_csv("data/raw/test.csv") %>% mutate(df_type = "test")

datos <- bind_rows(train, test)

# 2. Data Wrangling (Limpieza estructural y tipos)
datos_limpios <- datos %>%
  mutate(
    across(
      c(starts_with("PAQ_"), LOW_COST, AVE, NESTR_PPAL, SITPROF, PAQUETE, GASTO_PAQ), 
      ~replace_na(as.character(.x), "No aplica")
    ),
    across(starts_with("ACTI_"), ~replace_na(as.character(.x), "No aplica")),
    across(starts_with("VIAJA_"), ~replace_na(as.character(.x), "No aplica")),
    across(c(NIVELEST, RELAECON), ~replace_na(as.character(.x), "No aplica (menor de 16)")),
  ) %>%
  mutate(across(where(is.character) & !any_of(c("ID", "df_type")), as.factor))

datos_limpios <- datos_limpios %>%
  mutate(
    es_trabajo = TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo"),
    es_estudio = TIPOVIAJ == "Estudio",
    
    PAGO_ALOJA = case_when(
      !is.na(PAGO_ALOJA)           ~ as.character(PAGO_ALOJA),
      es_estudio                    ~ "No preguntado",
      !es_trabajo                   ~ "No aplica (viaje no laboral)",
      GASTO_ALOJA == "No"          ~ "No aplica (sin gasto)",
    ),
    across(
      c(PAGO_TRANS, PAGO_MANUT),
      ~ case_when(
        !is.na(.x)    ~ as.character(.x),
        es_estudio     ~ "No preguntado",
        !es_trabajo    ~ "No aplica (viaje no laboral)",
      )
    )
  ) %>%
  select(-es_trabajo, -es_estudio)


LAB_TRABAJO   <- "No aplica (desplazamiento al trabajo)"
LAB_PAQ_INCL  <- "No aplica (incluido en paquete)"
LAB_COCHE     <- "No aplica (vehículo propio)"
LAB_NOMERCADO <- "No aplica (alojamiento no de mercado)"
LAB_SIN_PAQ   <- "No aplica (sin paquete)"
LAB_PAQ_SINP  <- "No aplica (paquete sin componente principal)"
LAB_NO_PAQ    <- "No aplica (no incluido en paquete)"

alojamientos_no_mercado <- c(
  "Vivienda en propiedad",
  "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
  "Otros alojamientos no de mercado",
  "Viviendas de uso compartido (multipropiedad)"
)

datos_limpios <- datos_limpios %>%
  mutate(
    f_trabajo   = TIPOVIAJ == "Desplazamiento al centro de trabajo" ,
    f_paquete   = PAQUETE %in% "Sí",
    f_ppal_tr   = PPAL_TRANSP_PAQ %in% "Sí",
    f_ppal_al   = PPAL_ALOJA_PAQ %in% "Sí",
    f_paq_tr    = PAQ_TRANSP %in% "Sí",
    f_paq_al    = PAQ_ALOJA %in% "Sí",
    f_coche     = TRANSPRIN %in% "Automóvil u otros vehículos particulares propios o cedidos",
    f_nomercado = ALOJAPRIN %in% alojamientos_no_mercado,
    f_salud = MOTIV == "Tratamiento de salud"

  ) %>%
  mutate(
    across(
      c(ANT_TRANSP, RESERV_TRANSP),   # Transport: own vehicle, or transport is the main part of a package
      ~ case_when(
        !is.na(.x) ~ as.character(.x),
        f_trabajo  ~ LAB_TRABAJO,
        f_ppal_tr  ~ LAB_PAQ_INCL,
        f_coche    ~ LAB_COCHE,
        TRUE       ~ NA_character_
      )
    ),
    across(
      c(ANT_ALOJA, RESERV_ALOJA),     # Lodging: non-market lodging, or lodging is the main part of a package
      ~ case_when(
        !is.na(.x)    ~ as.character(.x),
        f_trabajo     ~ LAB_TRABAJO,
        f_ppal_al     ~ LAB_PAQ_INCL,
        f_nomercado   ~ LAB_NOMERCADO,
        TRUE          ~ NA_character_
      )
    ),
    across(
      c(ANT_PAQ, RESERV_PAQ),
      ~ case_when(
        !is.na(.x)                        ~ as.character(.x),
        f_trabajo                         ~ LAB_TRABAJO,
        !f_paquete                        ~ LAB_SIN_PAQ,
        f_paquete & !f_ppal_tr & !f_ppal_al ~ LAB_PAQ_SINP,
        TRUE                              ~ NA_character_
      )
    ),
    PPAL_TRANSP_PAQ = case_when(
      !is.na(PPAL_TRANSP_PAQ) ~ as.character(PPAL_TRANSP_PAQ),
      f_trabajo               ~ LAB_TRABAJO,
      !f_paq_tr               ~ LAB_NO_PAQ,
      TRUE                    ~ NA_character_
    ),
    PPAL_ALOJA_PAQ = case_when(
      !is.na(PPAL_ALOJA_PAQ)  ~ as.character(PPAL_ALOJA_PAQ),
      f_trabajo               ~ LAB_TRABAJO,
      f_paq_al & f_nomercado  ~ LAB_NOMERCADO,
      !f_paq_al               ~ LAB_NO_PAQ,
      TRUE                    ~ NA_character_
    ),
    across(
      starts_with("ACTI_"),
      ~ case_when(
        !is.na(.x) ~ as.character(.x),
        f_trabajo  ~ LAB_TRABAJO,
        f_salud    ~ "No aplica (tratamiento de salud)"
      )
    )
  ) %>%
  select(-starts_with("f_"))

#Nueva variable del gasto
datos_limpios <- datos_limpios %>%
  mutate(
    LOG_GAST_OF_TOTAL = if_else(df_type == "train", log1p(GASTOFI_TOTAL), NA_real_)
  )
#Transformación a factor
vars_no_factor <- c(
  "GRADO_SATISF", "GASTOFI_TOTAL", "LOG_GAST_OF_TOTAL", "EDAD", "NPERNOC", 
  "MIEMV", "MIEMV_15MAS", "MIEMV_15MENOS", "MH", "ID", "df_type", "ANYO"
)
vars_a_factor <- setdiff(names(datos_limpios), vars_no_factor)
datos_limpios[vars_a_factor] <- lapply(datos_limpios[vars_a_factor], as.factor)

#Separación en dos bases de datos, una con todas las variables y la otra sin las variables redundantes
datos_limpios_conTODAS <- datos_limpios
datos_limpios_sin <- datos_limpios %>% select(-c(ANYO, MES, MIEMV, DESTESP, GASTO_PAQ, GRADO_SATISF, FIDELIDAD_DEST, MIEMV_15MAS, MIEMV_15MENOS))


# Comprobación de missings restantes (NAs reales a tratar)
colSums(is.na(datos_limpios))

# 3. Exportación
write_csv(datos_limpios, "data/processed/datos_limpios_conTODAS.csv")
message("Datos limpios exportados a data/processed/datos_limpios_conTODAS.csv")
write_csv(datos_limpios, "data/processed/datos_limpios_sin.csv")
message("Datos limpios exportados a data/processed/datos_limpios_sin.csv")


