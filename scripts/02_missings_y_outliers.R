# scripts/02_missings_y_outliers.R

source("scripts/00_setup.R")

# 1. Cargar datos limpios de Jeremy (y restaurar factores)
datos <- read_csv("data/processed/datos_limpios.csv") %>%
  mutate(across(where(is.character), as.factor))

# ==============================================================================
# FASE 1: ANÁLISIS DE OUTLIERS (Piet & Pau)
# ==============================================================================
# Según el análisis multivariante (Isolation Forest) de Piet, los outliers en 
# GASTOFI_TOTAL son legítimos debido a la naturaleza asimétrica del negocio.
# DECISIÓN TÉCNICA: No se eliminan ni se winsorizan. Para que estos valores 
# no rompan las predicciones, utilizaremos algoritmos basados en árboles 
# (missForest), que son inmunes a los valores extremos.


# ==============================================================================
# FASE 2: IMPUTACIÓN DE MISSINGS (MICE PMM - Iris)
# ==============================================================================
# Dejamos todas las variables en su formato original y limpiamos la etiqueta de Frida
datos_features <- datos %>% 
  select(-GASTOFI_TOTAL, -ID, -df_type) %>%
  mutate(
    # Convertimos los "NS/NC" en verdaderos vacíos (NA) matemáticos
    GRADO_SATISF = na_if(as.character(GRADO_SATISF), "NS/NC"),
    FIDELIDAD_DEST = na_if(as.character(FIDELIDAD_DEST), "NS/NC"),
    # Devolvemos la satisfacción a numérica pura (0-10)
    GRADO_SATISF = as.numeric(GRADO_SATISF)
  )
# ------------------------------------------------------------------------------
# MÉTODO: MICE con PMM (Predictive Mean Matching)
# ------------------------------------------------------------------------------
set.seed(123)
# PMM es robusto a outliers, copia valores reales (enteros) y no deja NAs
imputacion_mice <- mice(datos_features, m = 1, method = "pmm", printFlag = FALSE)
datos_imputados <- complete(imputacion_mice, 1)

# (Ya no hace falta hacer as.numeric ni as.factor, sale perfecto de serie)
# ------------------------------------------------------------------------------
# OTROS MÉTODOS TESTEADOS POR IRIS (Comentados para el historial del proyecto)
# ------------------------------------------------------------------------------
# set.seed(123)
# imputacion_mice <- mice(datos_features, m = 1, method = 'pmm', maxit = 5)
# datos_imputados_mice <- complete(imputacion_mice, 1)

# imputacion_knn <- kNN(datos_features, k = 5, imp_var = FALSE)

# (Aquí se podría incluir la función custom MIMMI si se requiere)


# ==============================================================================
# FASE 3: RECONSTRUCCIÓN Y EXPORTACIÓN DEL DATASET FINAL
# ==============================================================================
# Pegamos el dataset a nuestros identificadores y variable objetivo original
datos_finales <- bind_cols(target_info, datos_imputados)

# Ajuste final para cuadrar con la memoria de Frida y evitar colinealidad:
datos_finales <- datos_finales %>%
  select(-any_of(c("AÑO", "MES", "MIEMV", "DESTESP", "GASTO_PAQ", "PROVDEST"))) %>%
  mutate(LOG_GASTOFI_TOTAL = log1p(GASTOFI_TOTAL))

# Sanity check: Debería salir todo a 0, EXCEPTO los 1509 NAs de GASTOFI_TOTAL
colSums(is.na(datos_finales))

# Exportamos los datos definitivos listos para modelos y EDA avanzado
write_csv(datos_finales, "data/processed/datos_imputados.csv")
message("¡Pipeline completado! Datos listos en data/processed/datos_imputados.csv")




# ==============================================================================
# SANITY CHECK: VERIFICACIÓN DE SESGOS POST-IMPUTACIÓN
# ==============================================================================
# 1. Chequeo de variables categóricas (Ej: GRADO_SATISF)
# Queremos ver si las proporciones de las respuestas originales se mantienen
cat("\n--- Proporciones ORIGINALES de Satisfacción (Sin NAs) ---\n")
round(prop.table(table(datos_features$GRADO_SATISF)), 3)

cat("\n--- Proporciones IMPUTADAS de Satisfacción ---\n")
round(prop.table(table(datos_imputados$GRADO_SATISF)), 3)


# 2. Chequeo de variables numéricas
# La media y los cuartiles no deberían haber dado saltos bruscos
cat("\n--- Distribución ORIGINAL de Edad ---\n")
summary(datos_features$EDAD)

cat("\n--- Distribución IMPUTADA de Edad ---\n")
summary(datos_imputados$EDAD)

# 3. Visualización rápida de densidades
plot(density(datos_features$EDAD, na.rm=TRUE), col="blue", lwd=2, main="Pre vs Post Imputación")
lines(density(datos_imputados$EDAD), col="red", lwd=2)

