library(tidyverse)

# ==============================================================================
# 0. CARGA Y UNIÓN TEMPORAL (TRAIN + TEST)
# ==============================================================================
train <- readRDS("datos_train_limpio.rds")
test  <- readRDS("datos_test_limpio.rds")

datos <- bind_rows(
  train %>% mutate(df_type = "train"),
  test  %>% mutate(df_type = "test")
)

# ==============================================================================
# 1. AGRUPACIÓN SUAVE DE NIVELES RAROS (UMBRAL BAJO PARA NO PERDER OUTLIERS DE GASTO)
# ==============================================================================
# En gasto turístico los destinos/categorías raras suelen ser viajes caros.
# Usamos min = 5 para evitar ruido extremo sin mezclar destinos carísimos con baratos.
datos <- datos %>%
  mutate(
    PROVDEST = fct_lump_min(as.factor(PROVDEST), min = 5, other_level = "Otros"),
    CCAADEST = fct_lump_min(as.factor(CCAADEST), min = 5, other_level = "Otros")
  )

# ==============================================================================
# 2. COMBINACIONES E INTERACCIONES DE VARIABLES (CONSERVANDO LAS ORIGINALES)
# ==============================================================================
# Para minimizar RMSE con modelos de árboles (LightGBM, XGBoost, CatBoost),
# mantenemos las columnas originales junto a las combinaciones para que el modelo
# pueda hacer tanto cortes globales (ej. LOW_COST) como específicos.

datos <- datos %>%
  mutate(
    # --- A. Destino ---
    DESTINO_PROV = case_when(
      PAISDEST == "España" ~ paste0("ESP_", PROVDEST),
      TRUE                 ~ paste0("EXT_", PAISDEST)
    ),
    DESTINO_CCAA = case_when(
      PAISDEST == "España" ~ paste0("ESP_", CCAADEST),
      TRUE                 ~ paste0("EXT_", PAISDEST)
    ),
    ES_EXTRANJERO = ifelse(PAISDEST != "España", 1L, 0L),
    
    # --- B. Alojamiento + Estrellas ---
    ALOJAMIENTO_COMPLETO = case_when(
      ALOJAPRIN == "Hotel o apartahotel" ~ paste0("Hotel_", NESTR_PPAL),
      TRUE                               ~ as.character(ALOJAPRIN)
    ),
    
    # --- C. Transporte + Modalidad (Low Cost / AVE) ---
    TRANSPORTE_COMPLETO = case_when(
      TRANSPRIN == "Transporte aéreo" & LOW_COST == "Sí" ~ "Avion_LowCost",
      TRANSPRIN == "Transporte aéreo"                    ~ "Avion_Regular",
      TRANSPRIN == "Tren" & AVE == "Sí"                  ~ "Tren_AVE",
      TRANSPRIN == "Tren"                                ~ "Tren_Normal",
      TRUE                                               ~ as.character(TRANSPRIN)
    ),
    
    # --- D. Paquete Turístico ---
    TIENE_PAQUETE = ifelse(PAQUETE == "Sí", 1L, 0L),
    NUM_SERVICIOS_PAQ = rowSums(
      across(c(PAQ_TRANSP, PAQ_ALOJA, PAQ_COMBEB, PAQ_ACT), ~ . == "Sí"),
      na.rm = TRUE
    ),
    
    # --- E. Perfil Laboral ---
    PERFIL_LABORAL = case_when(
      RELAECON == "Ocupado" ~ paste0("Ocupado_", SITPROF),
      TRUE                  ~ as.character(RELAECON)
    ),
    
    # --- F. Pagos propios (conteo total + indicadores individuales por partida) ---
    PAGA_ALOJA_PROP = ifelse(str_detect(as.character(PAGO_ALOJA), "Informante"), 1L, 0L),
    PAGA_TRANS_PROP = ifelse(str_detect(as.character(PAGO_TRANS), "Informante"), 1L, 0L),
    PAGA_MANUT_PROP = ifelse(str_detect(as.character(PAGO_MANUT), "Informante"), 1L, 0L),
    NUM_PAGOS_PROPIOS = PAGA_ALOJA_PROP + PAGA_TRANS_PROP + PAGA_MANUT_PROP,
    
    # --- G. Grupo de viaje ---
    GRUPO_VIAJE = case_when(
      VIAJA_SOLO == "Desconocido"   ~ "Desconocido",
      VIAJA_SOLO == "Sí"            ~ "Solo",
      VIAJA_COMPTRABAJO == "Sí"     ~ "Companeros_Trabajo",
      VIAJA_HIJOS == "Sí"           ~ "Familia_con_Hijos",
      VIAJA_PAREJA == "Sí" & VIAJA_AMIGOS == "No" & VIAJA_OTROSFAMILIARES == "No" ~ "Solo_Pareja",
      VIAJA_AMIGOS == "Sí"          ~ "Amigos_o_Mixto",
      VIAJA_OTROSFAMILIARES == "Sí" ~ "Otros_Familiares",
      TRUE                          ~ "Otros_Grupos"
    ),
    NUM_TIPOS_ACOMP = rowSums(
      across(c(VIAJA_PAREJA, VIAJA_HIJOS, VIAJA_OTROSFAMILIARES, VIAJA_AMIGOS, VIAJA_COMPTRABAJO), ~ . == "Sí"),
      na.rm = TRUE
    )
  )

# ==============================================================================
# 3. LIMPIEZA DE COLUMNAS REDUNDANTES O SIN INFORMACIÓN EN TEST
# ==============================================================================
# Eliminamos solo duplicados exactos (DESTESP, PAISNACIO).
# Comprobamos si GASTO_PAQ tiene datos útiles en test antes de decidir si se queda.
tiene_gasto_paq_en_test <- "GASTO_PAQ" %in% names(test) && sum(!is.na(test$GASTO_PAQ)) > 0

cols_borrar <- c("DESTESP", "PAISNACIO")
if (!tiene_gasto_paq_en_test) {
  cols_borrar <- c(cols_borrar, "GASTO_PAQ")
}

datos <- datos %>% select(-any_of(cols_borrar))

# ==============================================================================
# 4. INGENIERÍA DE VARIABLES NUMÉRICAS Y RATIOS DE GASTO (CLAVE PARA RMSE)
# ==============================================================================
datos <- datos %>%
  mutate(
    # --- A. Renta del hogar y per cápita ---
    INGR_NO_CONTESTA = ifelse(INGR_HOG == "No contesta", 1L, 0L),
    INGR_HOG_NUM = case_when(
      INGR_HOG == "Hasta 999 euros"      ~ 750,
      INGR_HOG == "De 1000 a 1499 euros" ~ 1250,
      INGR_HOG == "De 1500 a 2499 euros" ~ 2000,
      INGR_HOG == "De 2500 a 3499 euros" ~ 3000,
      INGR_HOG == "De 3500 a 4999 euros" ~ 4250,
      INGR_HOG == "5000 euros o más"     ~ 6000,
      TRUE                               ~ 2000
    ),
    RENDA_PER_CAPITA = INGR_HOG_NUM / pmax(MH, 1, na.rm = TRUE),
    
    # --- B. Estructura del grupo y proporciones ---
    MIEMV_ADULTOS      = pmax(MIEMV - MIEMV_15MENOS, 0),
    PROP_MENORS_VIATGE = ifelse(MIEMV > 0, MIEMV_15MENOS / MIEMV, 0),
    PROP_LLAR_VIATJA   = ifelse(MH > 0, MIEMV / MH, 1),
    
    # --- C. Variables multiplicativas (el gasto total escala con personas x noches) ---
    LOG_NPERNOC       = log1p(NPERNOC),
    ES_EXCURSIONISTA  = ifelse(NPERNOC == 0, 1L, 0L),
    PERSONAS_NOCHE    = MIEMV * NPERNOC,
    ADULTOS_NOCHE     = MIEMV_ADULTOS * NPERNOC,
    PRESUPUESTO_ESTIM = RENDA_PER_CAPITA * (NPERNOC + 1) * MIEMV,
    CAPACIDAD_PAGO    = RENDA_PER_CAPITA * pmax(NUM_PAGOS_PROPIOS, 0.5)
  )

# ==============================================================================
# 5. AGREGACIONES POR GRUPO Y FREQUENCY ENCODING (SIN DATA LEAKAGE)
# ==============================================================================
# Calculamos frecuencias y estadísticas de duración por destino/alojamiento/transporte
# usando solo variables predictoras (nunca GASTOFI_TOTAL).

datos <- datos %>%
  # Frequency encoding (captura exclusividad vs masificación)
  add_count(DESTINO_PROV, name = "FREQ_DESTINO_PROV") %>%
  add_count(ALOJAMIENTO_COMPLETO, name = "FREQ_ALOJAMIENTO") %>%
  add_count(TRANSPORTE_COMPLETO, name = "FREQ_TRANSPORTE") %>%
  
  # Duración relativa respecto al destino
  group_by(DESTINO_PROV) %>%
  mutate(
    MEDIA_NOCHES_DEST = mean(NPERNOC, na.rm = TRUE),
    RATIO_NOCHES_DEST = NPERNOC / pmax(MEDIA_NOCHES_DEST, 0.5),
    DIF_NOCHES_DEST   = NPERNOC - MEDIA_NOCHES_DEST
  ) %>%
  ungroup() %>%
  
  # Duración relativa respecto al tipo de alojamiento
  group_by(ALOJAMIENTO_COMPLETO) %>%
  mutate(
    MEDIA_NOCHES_ALOJA = mean(NPERNOC, na.rm = TRUE),
    DIF_NOCHES_ALOJA   = NPERNOC - MEDIA_NOCHES_ALOJA
  ) %>%
  ungroup()

# ==============================================================================
# 6. HOMOGENEIZACIÓN DE FACTORES Y SEPARACIÓN FINAL TRAIN / TEST
# ==============================================================================
# Agrupamos niveles extremadamente raros (< 5 casos) en las nuevas combinaciones
# y convertimos todos los character a factor para que train y test compartan niveles.

vars_nuevas_cat <- c("DESTINO_PROV", "DESTINO_CCAA", "ALOJAMIENTO_COMPLETO", 
                     "TRANSPORTE_COMPLETO", "PERFIL_LABORAL", "GRUPO_VIAJE")

datos <- datos %>%
  mutate(across(all_of(vars_nuevas_cat), ~ fct_lump_min(as.factor(.), min = 5, other_level = "Otros"))) %>%
  mutate(across(where(is.character) & !any_of(c("ID", "df_type")), as.factor))

train_fe <- datos %>%
  filter(df_type == "train") %>%
  select(-df_type)

test_fe <- datos %>%
  filter(df_type == "test") %>%
  select(-df_type, -any_of("GASTOFI_TOTAL"))

# Comprobación rápida de seguridad
cat("Dimensiones train_fe:", dim(train_fe), "\n")
cat("Dimensiones test_fe :", dim(test_fe), "\n")
cat("NAs en predictores train:", sum(is.na(train_fe %>% select(-any_of(c("ID", "GASTOFI_TOTAL"))))), "\n")
cat("NAs en predictores test :", sum(is.na(test_fe %>% select(-any_of("ID")))), "\n")

saveRDS(train_fe, "datos_train_fe.rds")
saveRDS(test_fe,  "datos_test_fe.rds")
