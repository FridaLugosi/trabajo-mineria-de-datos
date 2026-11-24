# scripts/02_eda_y_baseline.R
# ==============================================================================
# 1. CARGA DE DATOS LIMPIOS
# ==============================================================================

library(tidyverse)

# Cargar los datasets ya preprocesados desde el directorio de trabajo
train <- readRDS("datos_train_limpio.rds")
test  <- readRDS("datos_test_limpio.rds")

# Comprobación rápida de dimensiones y estructura
dim(train)
dim(test)

# ==============================================================================
# 2. ANÁLISIS DE LA VARIABLE OBJETIVO (GASTOFI_TOTAL)
# ==============================================================================

summary(train$GASTOFI_TOTAL)
quantile(train$GASTOFI_TOTAL, probs = c(0, 0.01, 0.05, 0.5, 0.90, 0.95, 0.99, 1))

# Comprobar cuántos viajes tienen gasto 0
sum(train$GASTOFI_TOTAL == 0)

# Visualizar la asimetría (escala normal vs logarítmica)
par(mfrow = c(1, 2))
hist(train$GASTOFI_TOTAL, breaks = 50, main = "Gasto Total (€)", col = "steelblue")
hist(log1p(train$GASTOFI_TOTAL), breaks = 50, main = "Log(1 + Gasto Total)", col = "darkorange")
par(mfrow = c(1, 1))

# ==============================================================================
# 3. VALIDACIÓN CRUZADA (5-FOLD) Y MODELO BASELINE
# ==============================================================================

library(ranger)

set.seed(42)
k <- 5
folds <- sample(rep(1:k, length.out = nrow(train)))

oof_preds <- numeric(nrow(train)) # Predicciones Out-Of-Fold
rmse_folds <- numeric(k)

for (i in 1:k) {
  tr_idx  <- which(folds != i)
  val_idx <- which(folds == i)
  
  # Entrenar excluyendo ID (no tiene valor predictivo)
  modelo_rf <- ranger(
    formula = GASTOFI_TOTAL ~ . - ID,
    data = train[tr_idx, ],
    num.trees = 300,
    seed = 42,
    num.threads = parallel::detectCores() - 1
  )
  
  preds <- predict(modelo_rf, data = train[val_idx, ])$predictions
  oof_preds[val_idx] <- preds
  
  rmse_folds[i] <- sqrt(mean((train$GASTOFI_TOTAL[val_idx] - preds)^2))
  cat(sprintf("Fold %d - RMSE: %.2f €\n", i, rmse_folds[i]))
}

rmse_cv_total <- sqrt(mean((train$GASTOFI_TOTAL - oof_preds)^2))
cat(sprintf("\n>>> RMSE CV Global (Baseline): %.2f € <<<\n", rmse_cv_total))

oof_preds_log <- numeric(nrow(train))

for (i in 1:k) {
  tr_idx  <- which(folds != i)
  val_idx <- which(folds == i)
  
  modelo_log <- ranger(
    formula = log1p(GASTOFI_TOTAL) ~ . - ID,
    data = train[tr_idx, ],
    num.trees = 300,
    seed = 42,
    num.threads = parallel::detectCores() - 1
  )
  
  # Volver a euros reales con expm1()
  preds_euros <- pmax(0, expm1(predict(modelo_log, data = train[val_idx, ])$predictions))
  oof_preds_log[val_idx] <- preds_euros
}

cat(sprintf(">>> RMSE CV Global (Log1p): %.2f € <<<\n", 
            sqrt(mean((train$GASTOFI_TOTAL - oof_preds_log)^2))))
crear_variables <- function(df) {
  df %>%
    mutate(
      # 1. Alojamiento de pago vs gratuito (familiares/propiedad no cuestan dinero)
      aloja_pago = if_else(
        ALOJAPRIN %in% c("Vivienda en propiedad",
                         "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
                         "Viviendas de uso compartido (multipropiedad)",
                         "Otros alojamientos no de mercado",
                         "Viviendas intercambiadas") | NPERNOC == 0,
        0L, 1L
      ),
      
      # 2. Noches reales pagando alojamiento (clave para el coste)
      noches_pago = NPERNOC * aloja_pago,
      
      # 3. Nivel de distancia/coste del destino
      nivel_destino = case_when(
        PAISDEST == "España" ~ 1,
        PAISDEST == "Europa" ~ 2,
        TRUE ~ 3 # América y Resto del mundo disparan el vuelo y estancia
      ),
      
      # 4. Interacción noches x distancia del destino
      noches_x_destino = NPERNOC * nivel_destino,
      
      # 5. Transporte caro (avión / crucero)
      es_avion_crucero = if_else(TRANSPRIN %in% c("Transporte aéreo", "Crucero"), 1L, 0L),
      
      # 6. Intensidad del paquete turístico (cuántos servicios incluye de 0 a 4)
      servicios_paquete = (PAQ_TRANSP == "Sí") + (PAQ_ALOJA == "Sí") + 
        (PAQ_COMBEB == "Sí") + (PAQ_ACT == "Sí"),
      
      # 7. Total de actividades realizadas durante el viaje
      num_actividades = rowSums(across(starts_with("ACTI_"), ~ .x == "Sí")),
      
      # 8. Número de acompañantes (excluyendo VIAJA_SOLO)
      num_acompanantes = rowSums(across(starts_with("VIAJA_") & !all_of("VIAJA_SOLO"), ~ .x == "Sí")),
      
      # 9. Gasto pagado por empresa/organismo (suelen gastar más que el particular)
      pagado_empresa = (PAGO_ALOJA == "La empresa o institución") + 
        (PAGO_TRANS == "La empresa o institución") + 
        (PAGO_MANUT == "La empresa o institución")
    )
}

train_fe <- crear_variables(train)
test_fe  <- crear_variables(test)
install.packages("lightgbm")
library(lightgbm)

# Preparar matriz de predictores (sin ID ni target)
features <- setdiff(names(train_fe), c("ID", "GASTOFI_TOTAL"))
X_train <- train_fe[, features]
y_train <- train_fe$GASTOFI_TOTAL

oof_lgb <- numeric(nrow(train_fe))

params <- list(
  objective = "regression",
  metric = "rmse",
  learning_rate = 0.03,
  num_leaves = 31,
  min_data_in_leaf = 20,
  feature_fraction = 0.8,
  bagging_fraction = 0.8,
  bagging_freq = 1,
  verbose = -1
)

for (i in 1:k) {
  tr_idx  <- which(folds != i)
  val_idx <- which(folds == i)
  
  dtrain <- lgb.Dataset(data = data.matrix(X_train[tr_idx, ]), label = y_train[tr_idx])
  dval   <- lgb.Dataset(data = data.matrix(X_train[val_idx, ]), label = y_train[val_idx], reference = dtrain)
  
  modelo_lgb <- lgb.train(
    params = params,
    data = dtrain,
    nrounds = 2000,
    valids = list(val = dval),
    early_stopping_rounds = 50,
    verbose = -1
  )
  
  oof_lgb[val_idx] <- predict(modelo_lgb, data.matrix(X_train[val_idx, ]))
}

cat(sprintf(">>> RMSE CV Global (FE + LightGBM): %.2f € <<<\n", 
            sqrt(mean((y_train - oof_lgb)^2))))


# 1. Identificar índices de columnas que son factores
cat_cols <- which(sapply(X_train, is.factor))
X_test   <- test_fe[, features]

oof_lgb_cat   <- numeric(nrow(train_fe))
preds_test_cv <- numeric(nrow(test_fe))

for (i in 1:k) {
  tr_idx  <- which(folds != i)
  val_idx <- which(folds == i)
  
  dtrain <- lgb.Dataset(
    data = data.matrix(X_train[tr_idx, ]),
    label = y_train[tr_idx],
    categorical_feature = cat_cols
  )
  
  dval <- lgb.Dataset(
    data = data.matrix(X_train[val_idx, ]),
    label = y_train[val_idx],
    reference = dtrain,
    categorical_feature = cat_cols
  )
  
  modelo_lgb <- lgb.train(
    params = params,
    data = dtrain,
    nrounds = 2000,
    valids = list(val = dval),
    early_stopping_rounds = 50,
    verbose = -1
  )
  
  # Predicción Out-Of-Fold para validación
  oof_lgb_cat[val_idx] <- predict(modelo_lgb, data.matrix(X_train[val_idx, ]))
  
  # Acumular predicción sobre test (media de los 5 folds)
  preds_test_cv <- preds_test_cv + predict(modelo_lgb, data.matrix(X_test)) / k
}

cat(sprintf(">>> RMSE CV Global (LightGBM + CatFeatures): %.2f € <<<\n", 
            sqrt(mean((y_train - oof_lgb_cat)^2))))

# 2. Generar archivo de submission respetando el formato oficial
submission_lgb <- tibble(
  ID = test_fe$ID,
  GASTOFI_TOTAL = pmax(0, preds_test_cv)
)

stopifnot(nrow(submission_lgb) == nrow(test))
stopifnot(sum(is.na(submission_lgb$GASTOFI_TOTAL)) == 0)

write_csv(submission_lgb, "submission_02_fe_lightgbm.csv")
