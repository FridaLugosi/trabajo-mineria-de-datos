# ==============================================================================
# 03_feature_engineering.R — Features validadas v6/v8 (entrega final)
# ==============================================================================

source("scripts/00_setup.R")

train <- readRDS("data/processed/datos_train_limpio.rds")
test  <- readRDS("data/processed/datos_test_limpio.rds")

datos <- bind_rows(
  train %>% mutate(df_type = "train"),
  test  %>% mutate(df_type = "test")
)

# ------------------------------------------------------------------------------
# 1. Grupo, alojamiento de pago, economías de escala y estrellas
# ------------------------------------------------------------------------------
aloj_gratuitos <- c(
  "Vivienda en propiedad",
  "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
  "Viviendas intercambiadas",
  "Viviendas de uso compartido (multipropiedad)",
  "Otros alojamientos no de mercado"
)

datos <- datos %>%
  mutate(
    # Composición del grupo y economía de escala
    pct_menores_viaje = if_else(MIEMV > 0, MIEMV_15MENOS / MIEMV, 0),
    viajeros_equiv    = pmax(0.5, MIEMV_15MAS + 0.5 * MIEMV_15MENOS),
    inv_viaj          = 1 / viajeros_equiv,
    es_viajero_solo   = if_else(MIEMV == 1, 1L, 0L),
    
    # Alojamiento de pago (con corrección de cruceros/embarcaciones)
    es_aloj_pago = if_else(as.character(ALOJAPRIN) %in% aloj_gratuitos, 0L, 1L),
    es_aloj_pago = if_else(
      grepl("Crucero|Embarcación", TRANSPRIN, ignore.case = TRUE),
      1L, es_aloj_pago
    ),
    noches_aloj_pago = NPERNOC * es_aloj_pago,
    
    # Reparto por viajero protegido cuando hay paquete turístico (pago por persona)
    np_pago_por_viaj  = if_else(
      as.character(PAQUETE) == "Sí",
      noches_aloj_pago,
      noches_aloj_pago / viajeros_equiv
    ),
    
    # Transformaciones suaves de duración
    log_np            = log1p(NPERNOC),
    sqrt_np           = sqrt(NPERNOC),
    sqrt_np_pago      = sqrt(noches_aloj_pago),
    sqrt_np_pago_viaj = sqrt(np_pago_por_viaj),
    
    # Categoría de alojamiento + estrellas numéricas
    ALOJ_CATEGORIA = case_when(
      grepl("Crucero", TRANSPRIN, ignore.case = TRUE) ~ "Crucero",
      ALOJAPRIN == "Hotel o apartahotel"              ~ paste0("Hotel_", NESTR_PPAL),
      TRUE                                            ~ as.character(ALOJAPRIN)
    ),
    estrellas_num = case_when(
      ALOJAPRIN != "Hotel o apartahotel"   ~ 0,
      grepl("5", as.character(NESTR_PPAL)) ~ 5,
      grepl("4", as.character(NESTR_PPAL)) ~ 4,
      grepl("3", as.character(NESTR_PPAL)) ~ 3,
      grepl("2", as.character(NESTR_PPAL)) ~ 2,
      grepl("1", as.character(NESTR_PPAL)) ~ 1,
      TRUE                                 ~ 0
    ),
    noches_pago_x_estrellas = noches_aloj_pago * estrellas_num
  )

# ------------------------------------------------------------------------------
# 2. Alcance geográfico, transporte unificado y tipología de paquete
# ------------------------------------------------------------------------------
mapa_ccaa_ine <- c(
  "01" = "Andalucía", "02" = "Aragón", "03" = "Asturias, Principado de",
  "04" = "Balears, Illes", "05" = "Canarias", "06" = "Cantabria",
  "07" = "Castilla y León", "08" = "Castilla - La Mancha", "09" = "Cataluña",
  "10" = "Comunitat Valenciana", "11" = "Extremadura", "12" = "Galicia",
  "13" = "Madrid, Comunidad de", "14" = "Murcia, Región de",
  "15" = "Navarra, Comunidad Foral de", "16" = "País Vasco",
  "17" = "Rioja, La", "18" = "Ceuta", "19" = "Melilla"
)

paq_cols <- c("PAQ_TRANSP", "PAQ_ALOJA", "PAQ_COMBEB", "PAQ_ACT")

datos <- datos %>%
  mutate(
    ccaa_res_nombre = unname(mapa_ccaa_ine[as.character(CCAA_RESIDENCIA)]),
    es_misma_ccaa   = if_else(ccaa_res_nombre == as.character(CCAADEST), 1L, 0L, missing = 0L),
    
    alcance_viaje = case_when(
      PAISDEST %in% c("América", "Resto del mundo") ~ 5L,
      PAISDEST %in% c("Resto de Europa", "África")  ~ 4L,
      CCAADEST %in% c("Balears, Illes", "Canarias", "Ceuta", "Melilla") & es_misma_ccaa == 0L ~ 3L,
      es_misma_ccaa == 0L                           ~ 2L,
      TRUE                                          ~ 1L
    ),
    noches_pago_x_alcance = noches_aloj_pago * alcance_viaje,
    
    TRANS_CATEGORIA = case_when(
      TRANSPRIN == "Transporte aéreo" & LOW_COST == "Sí" ~ "Avion_LowCost",
      TRANSPRIN == "Transporte aéreo" & LOW_COST == "No" ~ "Avion_Regular",
      TRANSPRIN == "Transporte aéreo"                    ~ "Avion_Otros",
      TRANSPRIN == "Tren" & AVE == "Sí"                  ~ "Tren_AVE",
      TRANSPRIN == "Tren"                                ~ "Tren_Otros",
      grepl("alquilados sin conductor", TRANSPRIN)       ~ "Coche_Alquiler",
      grepl("propios o cedidos", TRANSPRIN)              ~ "Coche_Propio",
      TRUE                                               ~ as.character(TRANSPRIN)
    ),
    
    tiene_paquete = if_else(PAQUETE == "Sí", 1L, 0L),
    n_comp_paq    = rowSums(across(all_of(paq_cols), ~ .x == "Sí"), na.rm = TRUE),
    TIPO_PAQUETE  = case_when(
      tiene_paquete == 0L                  ~ "Sin_Paquete",
      PAQ_TRANSP == "Sí" & n_comp_paq >= 3 ~ "Paq_Transp_Completo",
      PAQ_TRANSP == "Sí"                   ~ "Paq_Transp_Basico",
      TRUE                                 ~ "Paq_Sin_Transp"
    )
  ) %>%
  select(-ccaa_res_nombre, -n_comp_paq)

# ------------------------------------------------------------------------------
# 3. Actividades, compañía, antelación, canal, ingresos y partidas de gasto
# ------------------------------------------------------------------------------
acti_cols <- grep("^ACTI_", names(datos), value = TRUE)
acti_alto_gasto <- c(
  "ACTI_NAVEGA", "ACTI_JUEGOS", "ACTI_VISITASCULTU", "ACTI_RELAX",
  "ACTI_CIUDADES", "ACTI_GOLF", "ACTI_COMPRAS", "ACTI_TEMATICOS"
)
acti_turisticas <- setdiff(acti_cols, c("ACTI_FAMILIA", "ACTI_CAZA"))

gasto_flags <- intersect(
  c("GASTO_PAQ", "GASTO_ALOJA", "GASTO_TRANS", "GASTO_BAREST",
    "GASTO_ACT", "GASTO_BIENDUR", "GASTO_RESTO"),
  names(datos)
)
pago_cols <- intersect(c("PAGO_ALOJA", "PAGO_TRANS", "PAGO_MANUT"), names(datos))

map_antelacion <- function(x) {
  case_when(
    x == "En el mismo día" ~ 1L,
    x == "de 2 a 7 días"   ~ 2L,
    x == "de 8 a 15 días"  ~ 3L,
    x == "de 16 a 30 días" ~ 4L,
    x == "de 31 a 90 días" ~ 5L,
    x == "Más de 3 meses"  ~ 6L,
    TRUE                   ~ 0L
  )
}

datos <- datos %>%
  mutate(
    n_acti_alto_gasto   = rowSums(across(all_of(acti_alto_gasto), ~ .x == "Sí"), na.rm = TRUE),
    n_acti_turisticas   = rowSums(across(all_of(acti_turisticas), ~ .x == "Sí"), na.rm = TRUE),
    solo_visita_familia = if_else(ACTI_FAMILIA == "Sí" & n_acti_turisticas == 0, 1L, 0L),
    
    PERFIL_COMPANIA = case_when(
      VIAJA_SOLO == "No aplica"                            ~ "No_Aplica",
      VIAJA_SOLO == "Desconocido"                          ~ "Desconocido",
      VIAJA_COMPTRABAJO == "Sí"                            ~ "Trabajo",
      VIAJA_SOLO == "Sí"                                   ~ "Solo",
      VIAJA_AMIGOS == "Sí"                                 ~ "Con_Amigos",
      VIAJA_HIJOS == "Sí"                                  ~ "Familia_Hijos",
      VIAJA_PAREJA == "Sí" & VIAJA_OTROSFAMILIARES == "No" ~ "Pareja_Sola",
      VIAJA_OTROSFAMILIARES == "Sí"                        ~ "Otros_Familiares",
      TRUE                                                 ~ "Otros"
    ),
    
    antelacion_max = pmax(
      map_antelacion(as.character(ANT_ALOJA)),
      map_antelacion(as.character(ANT_TRANSP)),
      map_antelacion(as.character(ANT_PAQ))
    ),
    ant_paq_num = map_antelacion(as.character(ANT_PAQ)),
    sin_reserva = if_else(antelacion_max == 0L, 1L, 0L),
    
    canal_reserva = case_when(
      grepl("agencia de viajes|touroperador", paste(RESERV_ALOJA, RESERV_TRANSP, RESERV_PAQ), ignore.case = TRUE) ~ "Agencia_Touroperador",
      grepl("especializada", RESERV_ALOJA, ignore.case = TRUE)                                                    ~ "Plataforma_Alquiler",
      grepl("web o App", paste(RESERV_ALOJA, RESERV_TRANSP), ignore.case = TRUE)                                  ~ "Directo_Web_App",
      grepl("presencial", paste(RESERV_ALOJA, RESERV_TRANSP), ignore.case = TRUE)                                 ~ "Directo_Presencial_Tel",
      TRUE                                                                                                        ~ "Sin_Reserva_Otro"
    ),
    
    ingresos_no_contesta = if_else(INGR_HOG == "No contesta", 1L, 0L),
    ingresos_num = case_when(
      INGR_HOG == "Hasta 999 euros"       ~ 1,
      INGR_HOG == "De 1000 a 1499 euros"  ~ 2,
      INGR_HOG == "De 1500 a 2499 euros"  ~ 3,
      INGR_HOG == "De 2500 a 3499 euros"  ~ 4,
      INGR_HOG == "De 3500 a 4999 euros"  ~ 5,
      INGR_HOG == "5000 euros o más"      ~ 6,
      TRUE                                ~ 3.5
    ),
    
    n_partidas_gasto = rowSums(across(all_of(gasto_flags), ~ as.character(.x) == "Sí"), na.rm = TRUE),
    n_pagos_empresa  = rowSums(across(all_of(pago_cols),   ~ as.character(.x) == "Empresa"), na.rm = TRUE),
    es_multietapa    = if_else(as.character(BLOQUE_ETAPAS) == "Sí", 1L, 0L)
  )

# ------------------------------------------------------------------------------
# 4. Factorización, separación y exportación (.rds)
# ------------------------------------------------------------------------------
datos <- datos %>%
  mutate(across(where(is.character) & !any_of(c("ID", "df_type")), as.factor))

train_feat <- datos %>% filter(df_type == "train") %>% select(-df_type)
test_feat  <- datos %>% filter(df_type == "test")  %>% select(-df_type, -GASTOFI_TOTAL)

stopifnot(sum(is.na(train_feat)) == 0)
stopifnot(sum(is.na(test_feat))  == 0)

saveRDS(train_feat, "data/processed/train_features.rds")
saveRDS(test_feat,  "data/processed/test_features.rds")

message(sprintf(
  "03_feature_engineering (v8 final) OK | Train: %d x %d | Test: %d x %d | 0 NAs",
  nrow(train_feat), ncol(train_feat), nrow(test_feat), ncol(test_feat)
))