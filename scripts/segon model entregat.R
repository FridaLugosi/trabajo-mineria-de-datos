library(tidyverse)
library(lightgbm)
library(ranger)

# 1. Nuevas variables de interacción y negocio turístico
acti_cols <- names(datos)[startsWith(names(datos), "ACTI_")]

acti_caras <- c(
  "ACTI_GOLF", "ACTI_NAVEGA", "ACTI_OTROSNAUTICOS", "ACTI_AVENTURA",
  "ACTI_CABALLO", "ACTI_ESPECDEPOR", "ACTI_ESPECULTU", "ACTI_TEMATICOS",
  "ACTI_RELAX", "ACTI_GASTRO", "ACTI_DIVER", "ACTI_COMPRAS"
)

acti_baratas <- c(
  "ACTI_SENDER", "ACTI_RURALES", "ACTI_AREASNATU", "ACTI_PLAYA", "ACTI_FAMILIA"
)

gasto_bin_cols <- c(
  "GASTO_ALOJA", "GASTO_TRANS", "GASTO_BAREST", 
  "GASTO_ACT", "GASTO_BIENDUR", "GASTO_RESTO"
)

datos_fe <- datos %>%
  mutate(
    # Conteo total de actividades realizadas ("Sí")
    NUM_ACTIVIDADES = rowSums(across(all_of(acti_cols), ~ .x == "Sí")),
    ACTI_ALTO_COSTE = rowSums(across(any_of(acti_caras), ~ .x == "Sí")),
    ACTI_BAJO_COSTE = rowSums(across(any_of(acti_baratas), ~ .x == "Sí")),
    RATIO_ACTI_CARAS = ACTI_ALTO_COSTE / (NUM_ACTIVIDADES + 1),
    
    # Número de partidas donde el viajero realiza desembolso
    NUM_PARTIDAS_GASTO = rowSums(across(all_of(gasto_bin_cols), ~ .x == "Sí")),
    
    # Interacciones de volumen de viaje (Personas x Noches)
    PERSONAS_NOCHES = MIEMV * NPERNOC,
    ADULTOS_NOCHES  = MIEMV_15MAS * NPERNOC,
    LOG_PERSONAS_NOCHES = log1p(PERSONAS_NOCHES),
    
    # Noches con pago real de alojamiento (clave para no sobreestimar estancias largas gratis)
    NOCHES_PAGADAS = if_else(GASTO_ALOJA == "Sí" & VIVSEC == "No", NPERNOC, 0),
    LOG_NOCHES_PAGADAS = log1p(NOCHES_PAGADAS),
    
    # Capacidad económica relativa a la duración del viaje
    PRESUPUESTO_INDICE = RENDA_PER_CAPITA * LOG_NPERNOC
  ) %>%
  # Convertir todas las variables character predictoras a factor
  mutate(across(where(is.character) & !c(ID, df_type), as.factor)) %>%
  # Eliminar PAISNACIO por redundancia casi total con PAISNAC y NACION
  select(-any_of("PAISNACIO"))

# Comprobar que no quedan NAs en las predictoras
stopifnot(sum(is.na(select(datos_fe, -GASTOFI_TOTAL))) == 0)

set.seed(2026)

# Separar train y test según disponibilidad del target
train_df <- datos_fe %>% filter(!is.na(GASTOFI_TOTAL))
test_df  <- datos_fe %>% filter(is.na(GASTOFI_TOTAL))

# Identificar columnas predictoras y categóricas
pred_cols <- setdiff(names(datos_fe), c("ID", "df_type", "GASTOFI_TOTAL"))
cat_cols  <- names(train_df[, pred_cols])[sapply(train_df[, pred_cols], is.factor)]

# Matrices numéricas para LightGBM (convierte factores a enteros manteniendo su índice)
X_train_mat <- data.matrix(train_df[, pred_cols])
X_test_mat  <- data.matrix(test_df[, pred_cols])
y_train     <- train_df$GASTOFI_TOTAL
y_train_log <- log1p(y_train)

# Crear 5 Folds estratificados por deciles del target
K <- 5
estrato <- ntile(y_train, 10)
folds <- integer(nrow(train_df))
for (g in 1:10) {
  idx <- which(estrato == g)
  folds[idx] <- sample(rep(1:K, length.out = length(idx)))
}

rmse_fn <- function(actual, pred) sqrt(mean((actual - pred)^2))
oof_lgb_log  <- numeric(nrow(train_df))
oof_lgb_raw  <- numeric(nrow(train_df))
oof_lgb_twd  <- numeric(nrow(train_df))
oof_rf_log   <- numeric(nrow(train_df))

test_lgb_log <- numeric(nrow(test_df))
test_lgb_raw <- numeric(nrow(test_df))
test_lgb_twd <- numeric(nrow(test_df))
test_rf_log  <- numeric(nrow(test_df))

for (k in 1:K) {
  cat("\n--- Entrenando Fold", k, "de", K, "---\n")
  idx_val <- which(folds == k)
  idx_tr  <- which(folds != k)
  
  # ---------------------------------------------------------
  # 1. LightGBM en escala LOG1P + Duan Smearing
  # ---------------------------------------------------------
  dtrain_log <- lgb.Dataset(
    data = X_train_mat[idx_tr, ], 
    label = y_train_log[idx_tr], 
    categorical_feature = cat_cols,
    params = list(feature_pre_filter = FALSE)
  )
  dval_log <- lgb.Dataset.create.valid(dtrain_log, data = X_train_mat[idx_val, ], label = y_train_log[idx_val])
  
  params_log <- list(
    objective = "regression",
    metric = "rmse",
    feature_pre_filter = FALSE,
    learning_rate = 0.03,
    num_leaves = 25,
    min_data_in_leaf = 25,
    feature_fraction = 0.7,
    bagging_fraction = 0.8,
    bagging_freq = 1,
    lambda_l1 = 0.5,
    lambda_l2 = 2.0,
    cat_smooth = 15,
    verbose = -1,
    seed = 100 + k
  )
  
  m_lgb_log <- lgb.train(
    params = params_log, data = dtrain_log, nrounds = 2500,
    valids = list(val = dval_log), early_stopping_rounds = 80, verbose = -1
  )
  
  pred_tr_log <- predict(m_lgb_log, X_train_mat[idx_tr, ])
  duan_lgb    <- mean(exp(y_train_log[idx_tr] - pred_tr_log))
  
  oof_lgb_log[idx_val] <- pmax(0, exp(predict(m_lgb_log, X_train_mat[idx_val, ])) * duan_lgb - 1)
  test_lgb_log         <- test_lgb_log + pmax(0, exp(predict(m_lgb_log, X_test_mat)) * duan_lgb - 1) / K
  
  # ---------------------------------------------------------
  # 2. LightGBM en escala DIRECTA (Euros)
  # ---------------------------------------------------------
  dtrain_raw <- lgb.Dataset(
    data = X_train_mat[idx_tr, ], 
    label = y_train[idx_tr], 
    categorical_feature = cat_cols,
    params = list(feature_pre_filter = FALSE)
  )
  dval_raw <- lgb.Dataset.create.valid(dtrain_raw, data = X_train_mat[idx_val, ], label = y_train[idx_val])
  
  params_raw <- modifyList(params_log, list(
    num_leaves = 20,
    min_data_in_leaf = 35,
    lambda_l2 = 10.0,
    cat_smooth = 25,
    seed = 200 + k
  ))
  
  m_lgb_raw <- lgb.train(
    params = params_raw, data = dtrain_raw, nrounds = 2500,
    valids = list(val = dval_raw), early_stopping_rounds = 80, verbose = -1
  )
  
  oof_lgb_raw[idx_val] <- pmax(10, predict(m_lgb_raw, X_train_mat[idx_val, ]))
  test_lgb_raw         <- test_lgb_raw + pmax(10, predict(m_lgb_raw, X_test_mat)) / K
  
  # ---------------------------------------------------------
  # 3. LightGBM TWEEDIE (Especial para gasto asimétrico)
  # ---------------------------------------------------------
  dtrain_twd <- lgb.Dataset(
    data = X_train_mat[idx_tr, ], 
    label = y_train[idx_tr], 
    categorical_feature = cat_cols,
    params = list(feature_pre_filter = FALSE)
  )
  dval_twd <- lgb.Dataset.create.valid(dtrain_twd, data = X_train_mat[idx_val, ], label = y_train[idx_val])
  
  params_twd <- modifyList(params_log, list(
    objective = "tweedie",
    tweedie_variance_power = 1.5,
    metric = "rmse",
    num_leaves = 23,
    min_data_in_leaf = 30,
    seed = 300 + k
  ))
  
  m_lgb_twd <- lgb.train(
    params = params_twd, data = dtrain_twd, nrounds = 2500,
    valids = list(val = dval_twd), early_stopping_rounds = 80, verbose = -1
  )
  
  oof_lgb_twd[idx_val] <- pmax(10, predict(m_lgb_twd, X_train_mat[idx_val, ]))
  test_lgb_twd         <- test_lgb_twd + pmax(10, predict(m_lgb_twd, X_test_mat)) / K
  
  # ---------------------------------------------------------
  # 4. Random Forest (ranger) en escala LOG1P + Duan Smearing
  # ---------------------------------------------------------
  df_tr_rf <- train_df[idx_tr, pred_cols]
  df_tr_rf$target_log <- y_train_log[idx_tr]
  
  m_rf <- ranger(
    target_log ~ .,
    data = df_tr_rf,
    num.trees = 700,
    mtry = floor(length(pred_cols) / 3),
    min.node.size = 10,
    respect.unordered.factors = "order",
    seed = 400 + k
  )
  
  duan_rf <- mean(exp(y_train_log[idx_tr] - m_rf$predictions))
  
  pred_val_rf <- predict(m_rf, data = train_df[idx_val, pred_cols])$predictions
  pred_tst_rf <- predict(m_rf, data = test_df[, pred_cols])$predictions
  
  oof_rf_log[idx_val] <- pmax(0, exp(pred_val_rf) * duan_rf - 1)
  test_rf_log         <- test_rf_log + pmax(0, exp(pred_tst_rf) * duan_rf - 1) / K
}

# =========================================================
# EVALUACIÓN Y OPTIMIZACIÓN DEL ENSEMBLE
# =========================================================
cat("\n================ RESULTADOS 5-FOLD CV (RMSE) ================\n")
cat("1. LightGBM (Log + Duan): ", round(rmse_fn(y_train, oof_lgb_log), 3), "€\n")
cat("2. LightGBM (Directo L2): ", round(rmse_fn(y_train, oof_lgb_raw), 3), "€\n")
cat("3. LightGBM (Tweedie):    ", round(rmse_fn(y_train, oof_lgb_twd), 3), "€\n")
cat("4. Ranger RF (Log + Duan):", round(rmse_fn(y_train, oof_rf_log),  3), "€\n")

oof_mat  <- cbind(oof_lgb_log, oof_lgb_raw, oof_lgb_twd, oof_rf_log)
test_mat <- cbind(test_lgb_log, test_lgb_raw, test_lgb_twd, test_rf_log)

obj_blend <- function(weights) {
  w <- weights / sum(weights)
  pred_blend <- as.vector(oof_mat %*% w)
  rmse_fn(y_train, pred_blend)
}

opt <- optim(
  par = c(0.25, 0.25, 0.25, 0.25),
  fn = obj_blend,
  method = "L-BFGS-B",
  lower = c(0, 0, 0, 0),
  upper = c(1, 1, 1, 1)
)

pesos_opt <- opt$par / sum(opt$par)
names(pesos_opt) <- c("LGB_Log", "LGB_Raw", "LGB_Tweedie", "RF_Log")

oof_ensemble  <- as.vector(oof_mat %*% pesos_opt)
test_ensemble <- as.vector(test_mat %*% pesos_opt)

cat("-------------------------------------------------------------\n")
cat("Pesos óptimos del Ensemble:\n")
print(round(pesos_opt, 3))
cat("🔥 RMSE FINAL ENSEMBLE (5-Fold CV):", round(rmse_fn(y_train, oof_ensemble), 3), "€\n")
cat("=============================================================\n")

submission <- tibble(
  ID = test_df$ID,
  GASTOFI_TOTAL = round(test_ensemble, 2)
)

write_csv(submission, "submission_ensemble_4modelos.csv")


# 1. Comparar distribución de Train vs. Predicciones Test
cat("--- Resumen GASTOFI_TOTAL Real (Train) ---\n")
print(summary(y_train))

cat("\n--- Resumen Predicciones Ensemble (Test) ---\n")
print(summary(submission$GASTOFI_TOTAL))

# 2. Top 15 variables más importantes en el modelo ganador (LightGBM Tweedie)
imp_twd <- lgb.importance(m_lgb_twd, percentage = TRUE)
print(head(imp_twd, 15))
