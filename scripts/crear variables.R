train <- readRDS("datos_train_limpio.rds")
test  <- readRDS("datos_test_limpio.rds")

datos <- bind_rows(
  train %>% mutate(df_type = "train"),
  test  %>% mutate(df_type = "test")
)

#Aqui creamos una variable para saber la cantidad de adultos y niños que van para asi poder saber que los viajes de 4 adultos son mas caros que los viajes de 2 adultos y dos niños informacion que se perdia si solo utilizavamos la cantidad de gente que iba al viaje 
datos <- datos %>%
  mutate(
    pct_menores_viaje = if_else(MIEMV > 0, MIEMV_15MENOS / MIEMV, 0)
  )

datos <- datos %>%
  mutate(
    viajeros_equiv = MIEMV_15MAS + 0.5 * MIEMV_15MENOS
  )

# Comprobación empírica en train: comparamos grupos de 4 personas según composición
datos %>%
  filter(!is.na(GASTOFI_TOTAL), MIEMV == 4) %>%
  group_by(MIEMV_15MAS, MIEMV_15MENOS, viajeros_equiv) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  )


#Aqui creamos si el viajero apgo o no el hotel ya que el echo de pagar el hotel hace que el gasto del viaje suba o baje muchisimo

sort(unique(as.character(datos$ALOJAPRIN)))
sort(unique(as.character(datos$NESTR_PPAL)))

aloj_gratuitos <- c(
  "Vivienda en propiedad",
  "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
  "Viviendas intercambiadas",
  "Viviendas de uso compartido (multipropiedad)",
  "Otros alojamientos no de mercado"
)

datos <- datos %>%
  mutate(
    es_aloj_pago = if_else(as.character(ALOJAPRIN) %in% aloj_gratuitos, 0L, 1L),
    noches_aloj_pago = NPERNOC * es_aloj_pago
  )



#Hmeos juntado etrellas con el tipo de alojamiento, ya que si solo utilizas las estrellas como signo de caro los cruceros que son muy caros se considerariasn igual que las viviendas en propiedad





datos <- datos %>%
  mutate(
    ALOJ_CATEGORIA = if_else(
      ALOJAPRIN == "Hotel o apartahotel",
      paste0("Hotel_", NESTR_PPAL),
      as.character(ALOJAPRIN)
    )
  )

# Comprobación en train: gasto medio y mediano real de cada combinación
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(ALOJ_CATEGORIA) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1)
  ) %>%
  arrange(desc(gasto_mediano)) %>%
  print(n = 25)

datos <- datos %>%
  mutate(
    es_aloj_pago = if_else(ALOJAPRIN == "Viviendas de uso compartido (multipropiedad)", 0L, es_aloj_pago)
  )

# Aqui creamos una variable para  aver si pago el alojamiento o no


datos <- datos %>%
  mutate(
    # Ajuste rápido de multipropiedad (mediana 172 €, igual que vivienda en propiedad)
    es_aloj_pago = if_else(ALOJAPRIN == "Viviendas de uso compartido (multipropiedad)", 0L, es_aloj_pago),
    
    # Variable nueva: noches reales en alojamiento de pago
    noches_aloj_pago = NPERNOC * es_aloj_pago
  )

# Comprobación en train: cómo mejora la correlación frente a NPERNOC bruto
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  summarise(
    cor_npernoc_bruto   = round(cor(NPERNOC, GASTOFI_TOTAL), 3),
    cor_noches_pago     = round(cor(noches_aloj_pago, GASTOFI_TOTAL), 3),
    cor_log_noches_pago = round(cor(log1p(noches_aloj_pago), log1p(GASTOFI_TOTAL)), 3)
  )

#Cruzamos origen y destino en una escala real de distancia y salto insular (alcance_viaje), segmentamos el transporte según su nivel de tarifa (TRANS_CATEGORIA) y aislamos los viajes con paquete organizado (tiene_paquete).
# 4. Alcance geográfico, transporte unificado y paquete turístico
mapa_ccaa_ine <- c(
  "01" = "Andalucía",
  "02" = "Aragón",
  "03" = "Asturias, Principado de",
  "04" = "Balears, Illes",
  "05" = "Canarias",
  "06" = "Cantabria",
  "07" = "Castilla y León",
  "08" = "Castilla - La Mancha",
  "09" = "Cataluña",
  "10" = "Comunitat Valenciana",
  "11" = "Extremadura",
  "12" = "Galicia",
  "13" = "Madrid, Comunidad de",
  "14" = "Murcia, Región de",
  "15" = "Navarra, Comunidad Foral de",
  "16" = "País Vasco",
  "17" = "Rioja, La",
  "18" = "Ceuta",
  "19" = "Melilla"
)

datos <- datos %>%
  mutate(
    ccaa_res_nombre = unname(mapa_ccaa_ine[as.character(CCAA_RESIDENCIA)]),
    es_misma_ccaa   = if_else(ccaa_res_nombre == as.character(CCAADEST), 1L, 0L),
    alcance_viaje   = case_when(
      PAISDEST %in% c("América", "Resto del mundo") ~ 5L,
      PAISDEST %in% c("Resto de Europa", "África")  ~ 4L,
      CCAADEST %in% c("Balears, Illes", "Canarias", "Ceuta", "Melilla") & es_misma_ccaa == 0L ~ 3L,
      es_misma_ccaa == 0L                           ~ 2L,
      TRUE                                          ~ 1L
    ),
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
    tiene_paquete = if_else(PAQUETE == "Sí", 1L, 0L)
  ) %>%
  select(-ccaa_res_nombre)

# Comprobación en train de las tres variables
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(alcance_viaje, es_misma_ccaa) %>%
  summarise(n = n(), gasto_medio = round(mean(GASTOFI_TOTAL), 1), gasto_mediano = round(median(GASTOFI_TOTAL), 1), .groups = "drop")

datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(TRANS_CATEGORIA) %>%
  summarise(n = n(), gasto_medio = round(mean(GASTOFI_TOTAL), 1), gasto_mediano = round(median(GASTOFI_TOTAL), 1)) %>%
  arrange(desc(gasto_mediano))

datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(tiene_paquete) %>%
  summarise(n = n(), gasto_medio = round(mean(GASTOFI_TOTAL), 1), gasto_mediano = round(median(GASTOFI_TOTAL), 1))


#Hemos juntado de las personas que tienen paquete si el paquete es solo viaje viaje mas algun extra o es el paquete entero

paq_cols <- c("PAQ_TRANSP", "PAQ_ALOJA", "PAQ_COMBEB", "PAQ_ACT")

datos %>%
  filter(!is.na(GASTOFI_TOTAL), PAQUETE == "Sí") %>%
  mutate(n_comp_paq = rowSums(across(all_of(paq_cols), ~ .x == "Sí"), na.rm = TRUE)) %>%
  group_by(n_comp_paq, PAQ_TRANSP, PAQ_ALOJA, PAQ_COMBEB, PAQ_ACT) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n))

paq_cols <- c("PAQ_TRANSP", "PAQ_ALOJA", "PAQ_COMBEB", "PAQ_ACT")

datos <- datos %>%
  mutate(
    n_comp_paq = rowSums(across(all_of(paq_cols), ~ .x == "Sí"), na.rm = TRUE),
    TIPO_PAQUETE = case_when(
      tiene_paquete == 0L                          ~ "Sin_Paquete",
      PAQ_TRANSP == "Sí" & n_comp_paq >= 3         ~ "Paq_Transp_Completo",
      PAQ_TRANSP == "Sí"                           ~ "Paq_Transp_Basico",
      TRUE                                         ~ "Paq_Sin_Transp"
    )
  ) %>%
  select(-n_comp_paq)

#Aqui juntamos actividades para mirar cuantas actividades de gasto alto hace cada viaje

# 1. Ver nombres exactos de las variables ACTI_
acti_cols <- grep("^ACTI_", names(datos), value = TRUE)
print(acti_cols)

# 2. Ver el gasto mediano cuando cada actividad es "Sí" vs "No"
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  select(GASTOFI_TOTAL, all_of(acti_cols)) %>%
  pivot_longer(-GASTOFI_TOTAL, names_to = "actividad", values_to = "realizada") %>%
  filter(realizada %in% c("Sí", "No")) %>%
  group_by(actividad, realizada) %>%
  summarise(
    n = n(),
    mediana = round(median(GASTOFI_TOTAL), 1),
    media = round(mean(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = realizada, values_from = c(n, mediana, media)) %>%
  mutate(diff_mediana = mediana_Sí - mediana_No) %>%
  arrange(desc(diff_mediana)) %>%
  print(n = 50)


acti_alto_gasto <- c(
  "ACTI_NAVEGA", "ACTI_JUEGOS", "ACTI_VISITASCULTU", "ACTI_RELAX",
  "ACTI_CIUDADES", "ACTI_GOLF", "ACTI_COMPRAS", "ACTI_TEMATICOS"
)

acti_turisticas <- setdiff(acti_cols, c("ACTI_FAMILIA", "ACTI_CAZA"))

datos <- datos %>%
  mutate(
    n_acti_alto_gasto = rowSums(across(all_of(acti_alto_gasto), ~ .x == "Sí"), na.rm = TRUE),
    n_acti_turisticas = rowSums(across(all_of(acti_turisticas), ~ .x == "Sí"), na.rm = TRUE),
    solo_visita_familia = if_else(ACTI_FAMILIA == "Sí" & n_acti_turisticas == 0, 1L, 0L)
  )

# Comprobación empírica en train
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(n_acti_alto_gasto, solo_visita_familia) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  arrange(solo_visita_familia, n_acti_alto_gasto)

#Aqui creamos una variable para saber cual es el perfil de los acompañantes

viaja_cols <- grep("^VIAJA_", names(datos), value = TRUE)
print(viaja_cols)

# 1. Gasto mediano cuando cada tipo de compañía es "Sí" vs "No"
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  select(GASTOFI_TOTAL, all_of(viaja_cols)) %>%
  pivot_longer(-GASTOFI_TOTAL, names_to = "compania", values_to = "valor") %>%
  filter(valor %in% c("Sí", "No")) %>%
  group_by(compania, valor) %>%
  summarise(
    n = n(),
    mediana = round(median(GASTOFI_TOTAL), 1),
    media = round(mean(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  pivot_wider(names_from = valor, values_from = c(n, mediana, media)) %>%
  mutate(diff_mediana = mediana_Sí - mediana_No) %>%
  arrange(desc(diff_mediana))

# 2. Comprobar combinaciones exactas más frecuentes de VIAJA_*
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  unite("PERFIL_COMPANIA", all_of(viaja_cols), sep = "_", remove = FALSE) %>%
  group_by(PERFIL_COMPANIA) %>%
  summarise(
    n = n(),
    mediana_miemv = median(MIEMV, na.rm = TRUE),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(n)) %>%
  print(n = 20)

datos <- datos %>%
  mutate(
    PERFIL_COMPANIA = case_when(
      VIAJA_SOLO == "Desconocido"                                  ~ "Desconocido",
      VIAJA_COMPTRABAJO == "Sí"                                    ~ "Trabajo",
      VIAJA_SOLO == "Sí"                                           ~ "Solo",
      VIAJA_AMIGOS == "Sí"                                         ~ "Con_Amigos",
      VIAJA_HIJOS == "Sí"                                          ~ "Familia_Hijos",
      VIAJA_PAREJA == "Sí" & VIAJA_OTROSFAMILIARES == "No"         ~ "Pareja_Sola",
      VIAJA_OTROSFAMILIARES == "Sí"                                ~ "Otros_Familiares",
      TRUE                                                         ~ "Otros"
    )
  )

# Comprobación rápida en train
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(PERFIL_COMPANIA) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(gasto_mediano))



# Unificamos ANT_ALOJA, ANT_TRANSP y ANT_PAQ en una escala ordinal (0-6) tomando la antelación
# máxima para rescatar la antelación de los paquetes turísticos ("No procede" en alojamiento/transporte).
# Además, sintetizamos RESERV_* en 5 canales de contratación según grado de intermediación.


# 1. Modalidades exactas tras tu limpieza
datos %>%
  select(ANT_TRANSP, ANT_ALOJA, ANT_PAQ, RESERV_TRANSP, RESERV_ALOJA, RESERV_PAQ) %>%
  map(~ sort(unique(as.character(.x))))

# 2. Salto de gasto en ANT_ALOJA y ANT_TRANSP
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(ANT_ALOJA) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(gasto_mediano))

datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(ANT_TRANSP) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(gasto_mediano))


# Función auxiliar para convertir texto de antelación a escala ordinal (0 a 6)
map_antelacion <- function(x) {
  case_when(
    x == "En el mismo día" ~ 1L,
    x == "de 2 a 7 días"   ~ 2L,
    x == "de 8 a 15 días"  ~ 3L,
    x == "de 16 a 30 días" ~ 4L,
    x == "de 31 a 90 días" ~ 5L,
    x == "Más de 3 meses"  ~ 6L,
    TRUE                   ~ 0L  # "No aplica", "No procede", "Desconocido"
  )
}

datos <- datos %>%
  mutate(
    ant_aloja_num  = map_antelacion(as.character(ANT_ALOJA)),
    ant_transp_num = map_antelacion(as.character(ANT_TRANSP)),
    ant_paq_num    = map_antelacion(as.character(ANT_PAQ)),
    antelacion_max = pmax(ant_aloja_num, ant_transp_num, ant_paq_num),
    # También creamos una bandera por si no hubo ninguna reserva previa (0 en todo)
    sin_reserva    = if_else(antelacion_max == 0L, 1L, 0L)
  )

# 1. Comprobación empírica en train de antelacion_max
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(antelacion_max) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  )

# 2. Comprobación rápida de RESERV_ALOJA y RESERV_TRANSP (¿aporta canal agencia vs web vs directo?)
datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  mutate(
    canal_reserva = case_when(
      grepl("agencia de viajes|touroperador", paste(RESERV_ALOJA, RESERV_TRANSP, RESERV_PAQ), ignore.case = TRUE) ~ "Agencia_Touroperador",
      grepl("especializada", RESERV_ALOJA, ignore.case = TRUE)                                                    ~ "Plataforma_Alquiler",
      grepl("web o App", paste(RESERV_ALOJA, RESERV_TRANSP), ignore.case = TRUE)                                  ~ "Directo_Web_App",
      grepl("presencial", paste(RESERV_ALOJA, RESERV_TRANSP), ignore.case = TRUE)                                 ~ "Directo_Presencial_Tel",
      TRUE                                                                                                        ~ "Sin_Reserva_Otro"
    )
  ) %>%
  group_by(canal_reserva) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>%
  arrange(desc(gasto_mediano))

datos <- datos %>%
  mutate(
    canal_reserva = case_when(
      grepl("agencia de viajes|touroperador", paste(RESERV_ALOJA, RESERV_TRANSP, RESERV_PAQ), ignore.case = TRUE) ~ "Agencia_Touroperador",
      grepl("especializada", RESERV_ALOJA, ignore.case = TRUE)                                                    ~ "Plataforma_Alquiler",
      grepl("web o App", paste(RESERV_ALOJA, RESERV_TRANSP), ignore.case = TRUE)                                  ~ "Directo_Web_App",
      grepl("presencial", paste(RESERV_ALOJA, RESERV_TRANSP), ignore.case = TRUE)                                 ~ "Directo_Presencial_Tel",
      TRUE                                                                                                        ~ "Sin_Reserva_Otro"
    )
  ) %>%
  select(-ant_aloja_num, -ant_transp_num, -ant_paq_num)




# 7. Capacidad económica del hogar (ingresos_num e ingresos_no_contesta):
# Convertimos INGR_HOG a escala ordinal (1-6) e imputamos los "No contesta" con un Random Forest
# entrenado exclusivamente con variables sociodemográficas del hogar y del viajero (R2 OOB = 0.556,
# sin usar variables del viaje ni el target), conservando la bandera de no respuesta.




datos %>%
  filter(!is.na(GASTOFI_TOTAL)) %>%
  group_by(INGR_HOG) %>%
  summarise(
    n = n(),
    gasto_medio = round(mean(GASTOFI_TOTAL), 1),
    gasto_mediano = round(median(GASTOFI_TOTAL), 1),
    .groups = "drop"
  )



library(ranger)

# 1. Creamos la escala 1-6 dejando "No contesta" como NA temporalmente
datos <- datos %>%
  mutate(
    ingresos_no_contesta = if_else(INGR_HOG == "No contesta", 1L, 0L),
    ingresos_num = case_when(
      INGR_HOG == "Hasta 999 euros"       ~ 1,
      INGR_HOG == "De 1000 a 1499 euros"  ~ 2,
      INGR_HOG == "De 1500 a 2499 euros"  ~ 3,
      INGR_HOG == "De 2500 a 3499 euros"  ~ 4,
      INGR_HOG == "De 3500 a 4999 euros"  ~ 5,
      INGR_HOG == "5000 euros o más"      ~ 6,
      TRUE                                ~ NA_real_
    )
  )

# 2. Variables puramente sociodemográficas para predecir el ingreso del hogar
vars_socio <- c(
  "NIVELEST", "SITPROF", "RELAECON", "EDAD", "SEXO", "ECIVIL",
  "TIPHOGAR", "TAMAMU", "URBA", "CCAA_RESIDENCIA"
)

# Filtramos filas donde sí conocemos el ingreso (tanto de train como de test, ya que no usamos el target)
df_ing_conocido <- datos %>%
  filter(!is.na(ingresos_num)) %>%
  select(ingresos_num, all_of(vars_socio))
# Entrenamos un Random Forest rápido para ver cuánto explican estas variables (R2 OOB)
set.seed(123)
rf_ingresos <- ranger(
  ingresos_num ~ .,
  data = df_ing_conocido,
  num.trees = 300,
  importance = "impurity"
)

print(rf_ingresos)
sort(rf_ingresos$variable.importance, decreasing = TRUE)

# 3. Imputamos los "No contesta" y miramos qué distribución sale
idx_na <- which(is.na(datos$ingresos_num))
datos$ingresos_num[idx_na] <- predict(rf_ingresos, data = datos[idx_na, vars_socio])$predictions

summary(datos$ingresos_num[idx_na])

datos <- datos %>%
  mutate(
    ingresos_no_contesta = if_else(INGR_HOG == "No contesta", 1L, 0L),
    ingresos_num = case_when(
      INGR_HOG == "Hasta 999 euros"       ~ 1,
      INGR_HOG == "De 1000 a 1499 euros"  ~ 2,
      INGR_HOG == "De 1500 a 2499 euros"  ~ 3,
      INGR_HOG == "De 2500 a 3499 euros"  ~ 4,
      INGR_HOG == "De 3500 a 4999 euros"  ~ 5,
      INGR_HOG == "5000 euros o más"      ~ 6,
      TRUE                                ~ 3.5 # "No contesta" (mediana real 333 €, entre tramo 3 y 4)
    )
  )










# Convertir cualquier columna character nueva (ej. ALOJ_CATEGORIA, TRANS_CATEGORIA, etc.) a factor
datos <- datos %>%
  mutate(across(where(is.character), as.factor))

# Separar de nuevo
train_feat <- datos %>% filter(df_type == "train") %>% select(-df_type)
test_feat  <- datos %>% filter(df_type == "test")  %>% select(-df_type, -GASTOFI_TOTAL)

# Guardar checkpoint para no reejecutar todo cada vez
saveRDS(train_feat, "train_features.rds")
saveRDS(test_feat,  "test_features.rds")