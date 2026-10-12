# scripts/02_missings_y_outliers.R

source("scripts/00_setup.R")

library(tidyverse)

# 1. Cargar datos limpios (y restaurar factores)
datos <- datos_limpios %>%
  mutate(across(where(is.character), as.factor))

# ==============================================================================
# FASE 1: ANÁLISIS DE FRECUENCIAS CATEGÓRICAS
# ==============================================================================

# Crear la tabla de frecuencias para todas las variables categóricas
tabla_frecuencias_cat <- datos %>%
  select(where(~ is.factor(.) | is.character(.))) %>%
  select(-any_of(c("ID", "datos_agrupados_type"))) %>% 
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Categoria") %>%
  group_by(Variable, Categoria) %>%
  summarise(n = n(), .groups = 'drop') %>%
  group_by(Variable) %>%
  mutate(
    Total_Variable = sum(n),
    Porcentaje = round((n / Total_Variable) * 100, 2)
  ) %>%
  arrange(Variable, n) %>%
  select(Variable, Categoria, n, Porcentaje)

# Visualizar la tabla de frecuencias
print(tabla_frecuencias_cat, n = 400)


# scripts/03_ingenieria_caracteristicas.R

library(tidyverse)
library(forcats)

# ==============================================================================
# FASE 1: INGENIERÍA DE CARACTERÍSTICAS Y AGRUPACIÓN
# ==============================================================================

# 1. Definir los vectores de actividades
act_gratuitas <- c("ACTI_PLAYA", "ACTI_FAMILIA", "ACTI_SENDER", "ACTI_AREASNATU", "ACTI_RURALES")

act_urbanas   <- c("ACTI_CIUDADES", "ACTI_VISITASCULTU", "ACTI_COMPRAS", "ACTI_DIVER", 
                   "ACTI_GASTRO", "ACTI_RELIGION", "ACTI_ESPECULTU", "ACTI_OTRASCULTU")

act_premium   <- c("ACTI_GOLF", "ACTI_NAVEGA", "ACTI_RELAX", "ACTI_TEMATICOS", 
                   "ACTI_AVENTURA", "ACTI_ESPECDEPOR", "ACTI_OTROSNAUTICOS", "ACTI_OTROSDEPORTES", 
                   "ACTI_CONGRESOS", "ACTI_CAZA", "ACTI_CABALLO", "ACTI_JUEGOS", "ACTI_DEPOR")

# 2. Pipeline unificado de transformación
datos_agrupados <- datos_limpios %>%
  
  # A. Contadores numéricos de actividades
  rowwise() %>%
  mutate(
    NUM_ACT_GRATUITAS = sum(c_across(any_of(act_gratuitas)) == "Sí", na.rm = TRUE),
    NUM_ACT_URBANAS   = sum(c_across(any_of(act_urbanas))   == "Sí", na.rm = TRUE),
    NUM_ACT_PREMIUM   = sum(c_across(any_of(act_premium))   == "Sí", na.rm = TRUE)
  ) %>%
  ungroup() %>%
  
  # B. Eliminar variables originales sustituidas
  select(-starts_with("ACTI_"), -any_of(c("PROVDEST", "TIPOVIAJ"))) %>%
  
  # C. Agrupar variables clave del viaje
  mutate(
    CCAADEST = case_when(
      CCAADEST %in% c("Canarias", "Balears, Illes") ~ "Destinos Insulares",
      CCAADEST %in% c("Madrid, Comunidad de", "Cataluña", "País Vasco") ~ "Alta Demanda y Coste",
      CCAADEST == "Extranjero" ~ "Extranjero",
      TRUE ~ "Resto de la Península"
    ),
    
    MOTIV = fct_collapse(MOTIV,
                         "Visitas a familiares o amigos" = "Visitas a familiares o amigos (bodas, funerales, reuniones con amigos, …)",
                         "Turismo de sol y playa" = "Turismo de sol y playa",
                         "Ocio activo, cultural y naturaleza" = c("Turismo cultural", "Turismo de naturaleza", 
                                                                  "Otro tipo de turismo de ocio (asistencia a ferias como particular, fiestas patronales, …)", 
                                                                  "Turismo deportivo", "Turismo gastronómico", 
                                                                  "Turismo termal y de bienestar (relax, belleza, desintoxicación, …)", 
                                                                  "Turismo de compras"),
                         "Trabajo y negocios" = c("Desplazamiento al centro de trabajo", 
                                                  "Otros motivos profesionales (asistencia a reuniones, …)", 
                                                  "Congresos, ferias y convenciones"),
                         "Personales obligados y otros" = c("Tratamiento de salud (tratamiento con prescripción médica, operaciones, …)", 
                                                            "Motivos religiosos o peregrinaciones", 
                                                            "Otros motivos de educación y formación", 
                                                            "Otros motivos personales*")
    ),
    
    ALOJA_SINTETICO = case_when(
      ALOJAPRIN == "Viviendas de familiares, amigos o empresa cedidas gratuitamente" ~ "Cesión gratuita",
      ALOJAPRIN == "Vivienda en propiedad" ~ "Vivienda en propiedad",
      ALOJAPRIN %in% c("Camping", "Alojamiento turismo rural", "Albergue", 
                       "Otros alojamientos no de mercado", "Otros alojamientos de mercado", 
                       "Viviendas de uso compartido (multipropiedad)", "Viviendas intercambiadas") ~ "Extrahotelero y naturaleza",
      ALOJAPRIN %in% c("Vivienda completa en alquiler (incluye apartamentos turísticos)", 
                       "Habitación en alquiler en vivienda particular") ~ "Alquiler vacacional",
      ALOJAPRIN == "Crucero" | (ALOJAPRIN == "Hotel o apartahotel" & NESTR_PPAL %in% c("4 estrellas", "5 estrellas")) ~ "Gama alta y cruceros",
      ALOJAPRIN %in% c("Pensión, hostal, motel, fonda, casa de huéspedes") | 
        (ALOJAPRIN == "Hotel o apartahotel" & NESTR_PPAL %in% c("1 estrella", "2 estrellas", "3 estrellas", "No sabe", "No aplica")) ~ "Hotel estándar y hostales",
      TRUE ~ "Otros"
    ),
    
    TRANSPRIN = fct_collapse(TRANSPRIN,
                             "Vehículo propio/particular" = "Automóvil u otros vehículos particulares propios o cedidos",
                             "Transporte aéreo y cruceros" = c("Transporte aéreo", "Crucero"),
                             "Transporte colectivo regular" = c("Tren", "Autubús", "Ferry"), 
                             "Vehículos de alquiler y privados" = c("Automóvil u otros vehículos particulares alquilados sin conductor a empresas de alquiler",
                                                                    "Automóvil u otros vehículos compartidos con pago al conductor",
                                                                    "Taxis u otros vehículos particulares alquilados con conductor a empresas de alquiler o transporte",
                                                                    "Transporte terrestre no motorizado (bici, andando, a caballo, …)",
                                                                    "Embarcación náutica propia, cedida o alquilada",
                                                                    "Otro medio de transporte")
    ),
    
    # D. Agrupar variables socioeconómicas y de reserva
    INGR_HOG = fct_collapse(INGR_HOG,
                            "Rentas bajas (Hasta 1499€)" = c("Hasta 999 euros", "De 1000 a 1499 euros"),
                            "Rentas medias (1500 - 3499€)" = c("De 1500 a 2499 euros", "De 2500 a 3499 euros"),
                            "Rentas altas (3500€ o más)" = c("De 3500 a 4999 euros", "5000 euros o más"),
                            "No contesta" = "No contesta"
    ),
    
    across(any_of(c("ANT_ALOJA", "ANT_TRANSP")), ~ case_when(
      . %in% c("En el mismo día", "de 2 a 7 días", "de 8 a 15 días") ~ "Última hora (Hasta 15 días)",
      . %in% c("de 16 a 30 días", "de 31 a 90 días") ~ "Planificado (16 a 90 días)",
      . == "Más de 3 meses" ~ "Muy anticipado (>3 meses)",
      TRUE ~ "No aplica/No procede"
    )),
    
    RESERV_ALOJA = case_when(
      str_detect(RESERV_ALOJA, "Agencia|agencia|touroperador") ~ "Agencia o Touroperador",
      str_detect(RESERV_ALOJA, "página web especializada") ~ "Plataformas digitales (OTAs)",
      str_detect(RESERV_ALOJA, "Directamente") ~ "Canal directo",
      TRUE ~ "No aplica/No sabe"
    ),
    
    RELAECON = fct_collapse(RELAECON,
                            "Inactivos/Otros" = c("Parado", "Resto inactivos", "No aplica")
    ),
    
    SITPROF = fct_collapse(SITPROF,
                           "Empresario/Autónomo" = c("Empresario, profesional o trabajador por cuenta propia que emplea a otras personas", 
                                                     "Empresario, profesional o trabajador por cuenta propia que no emplea a otras personas")
    ),
    
    ECIVIL = fct_collapse(ECIVIL,
                          "Separado/Divorciado" = c("Separado/a", "Divorciado/a")
    )
  ) %>%
  
  # E. Eliminar variables integradas o no necesarias
  select(-any_of(c("ALOJAPRIN", "NESTR_PPAL", "VIAJA_COMPTRABAJO", "BLOQUE_ETAPAS", "LOW_COST", "AVE"))) %>%
  
  # F. Establecer niveles de referencia (Beta 0)
  mutate(
    CCAADEST = fct_relevel(as.factor(CCAADEST), "Resto de la Península"),
    MOTIV = fct_relevel(as.factor(MOTIV), "Visitas a familiares o amigos"),
    ALOJA_SINTETICO = fct_relevel(as.factor(ALOJA_SINTETICO), "Cesión gratuita"),
    TRANSPRIN = fct_relevel(as.factor(TRANSPRIN), "Vehículo propio/particular"),
    INGR_HOG = fct_relevel(as.factor(INGR_HOG), "Rentas medias (1500 - 3499€)"),
    ANT_ALOJA = fct_relevel(as.factor(ANT_ALOJA), "Planificado (16 a 90 días)"),
    RESERV_ALOJA = fct_relevel(as.factor(RESERV_ALOJA), "Canal directo")
  )
# ==============================================================================
# FASE 2: FILTRADO DE OUTLIERS MULTIVARIANTES (DISTANCIA DE COOK)
# ==============================================================================

# 1. Filtrar observaciones con datos válidos de gasto y pernoctaciones
datos_modelo_cook <- datos_agrupados %>%
  filter(!is.na(GASTOFI_TOTAL), !is.na(NPERNOC), GASTOFI_TOTAL > 0)

# 2. Ajustar el modelo lineal base usando tus nombres reales
modelo_base <- lm(GASTOFI_TOTAL ~ CCAADEST + MOTIV + ALOJA_SINTETICO + TRANSPRIN + NPERNOC, 
                  data = datos_modelo_cook, 
                  na.action = na.exclude)

# 3. Calcular la Distancia de Cook
distancia_cook <- cooks.distance(modelo_base)

# 4. Filtrar los outliers influyentes (Cook > 4 / N)
umbral_cook <- 4 / nrow(datos_modelo_cook)

datos_finales <- datos_modelo_cook %>%
  mutate(cook = distancia_cook) %>%
  filter(is.na(cook) | cook < umbral_cook) %>%
  select(-cook) # Eliminar la columna auxiliar

# ==============================================================================
# RESUMEN EN CONSOLA
# ==============================================================================
cat("\n--- RESUMEN DEL FILTRADO DE OUTLIERS ---\n")
cat("Registros iniciales en dataset:", nrow(datos_agrupados), "\n")
cat("Registros válidos (gasto > 0 y NPERNOC no nulo):", nrow(datos_modelo_cook), "\n")
cat("Outliers multivariantes eliminados por Cook:", nrow(datos_modelo_cook) - nrow(datos_finales), "\n")
cat("Registros limpios listos para regresión:", nrow(datos_finales), "\n")
