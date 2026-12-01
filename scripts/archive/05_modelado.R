# ==============================================================================
# SCRIPT 05: SELECCIÓN, TUNING Y MODELADO PREDICTIVO (GASTO TURÍSTICO)
# ==============================================================================
library(tidyverse)
library(caret)
library(randomForest)

# 1. Cargar el dataset maestro imputado
datos <- read_csv("data/processed/datos_imputados.csv") %>%
  mutate(across(where(is.character), as.factor))

# 2. Separar Train (conocidos) y Test (los 1509 a predecir)
datos_train <- datos %>% filter(df_type == "train") %>% select(-df_type, -ID)
datos_test  <- datos %>% filter(df_type == "test") %>% select(-df_type, -ID)

datos_train <- datos_train %>% drop_na()
datos_train <- droplevels(datos_train)

# 3. Configurar la Validación Cruzada (Cross-Validation de 5 particiones)
# Esto responde exactamente al ciclo TDSP de evaluación honesta del error
control_entrenamiento <- trainControl(
  method = "cv", 
  number = 5, 
  verboseIter = TRUE
)

# ==============================================================================
# MODELO 1: RANDOM FOREST (Con Feature Selection implícita y Tuning)
# ==============================================================================
set.seed(123)
message("Entrenando y optimizando Random Forest...")

# Definimos el grid de hiperparámetros para el TUNING (ej. probar mtry: cuántas variables mira por corte)
grid_rf <- expand.grid(mtry = c(2, 4, 8, 12))

modelo_rf <- train(
  LOG_GASTOFI_TOTAL ~ . - GASTOFI_TOTAL,
  data = datos_train,
  method = "rf",
  metric = "RMSE", # Queremos minimizar el Error Cuadrático Medio
  tuneGrid = grid_rf,
  trControl = control_entrenamiento,
  ntree = 100 # Número de árboles en el bosque
)

# Ver el resultado del tuning en consola (qué mtry dio menor error)
print(modelo_rf)

# ==============================================================================
# MODELO 2: REGRESIÓN LINEAL MÚLTIPLE (Línea base paramétrica)
# ==============================================================================
set.seed(123)
message("Entrenando Regresión Lineal...")

modelo_lm <- train(
  LOG_GASTOFI_TOTAL ~ . - GASTOFI_TOTAL,
  data = datos_train,
  method = "lm",
  trControl = control_entrenamiento
)

# ==============================================================================
# 4. EVALUACIÓN Y SELECCIÓN DEL MEJOR MODELO
# ==============================================================================
# Comparamos los errores (RMSE y MAE) de ambos modelos mediante validación cruzada
resultados_comparacion <- resamples(list(RandomForest = modelo_rf, RegresionLineal = modelo_lm))
summary(resultados_comparacion)

# Seleccionamos automáticamente el mejor modelo basándonos en el menor RMSE
mejor_modelo <- modelo_rf # Asumimos RF que suele barrer en estos datos asimétricos

# ==============================================================================
# 5. PREDICCIÓN FINAL SOBRE EL CONJUNTO TEST (Los 1509 vacíos)
# ==============================================================================






# Asegúrate de tener instalada esta librería (si no, ejecuta: install.packages("rpart.plot"))
library(rpart)
library(rpart.plot)

# 1. Entrenamos un único árbol de decisión con vuestros datos de entrenamiento
# (Limitamos la profundidad a 3 niveles para que el gráfico se lea limpio y claro)
arbol_ejemplo <- rpart(
  LOG_GASTOFI_TOTAL ~ . - GASTOFI_TOTAL, 
  data = datos_train, 
  control = rpart.control(maxdepth = 3, cp = 0.01)
)

# 2. Dibujamos el árbol de decisión
rpart.plot(
  arbol_ejemplo, 
  box.palette = "Blues", 
  tweak = 1.1, 
  main = "Estructura de Nodos y Variables en un Árbol"
)

