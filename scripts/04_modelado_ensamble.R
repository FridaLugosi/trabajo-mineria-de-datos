# ==============================================================================
# 04_modelado_ensamble.R — Validación 5-Fold OOF, Baselines y Ensamble LightGBM
# ==============================================================================

source("scripts/00_setup.R")

# ------------------------------------------------------------------------------
# 1. Carga de features (ya incluye corrección de cruceros desde script 03)
# ------------------------------------------------------------------------------
train_feat <- readRDS("data/processed/train_features.rds")
test_feat  <- readRDS("data/processed/test_features.rds")

y_train <- train_feat$GASTOFI_TOTAL

# Folds fijos para comparar todos los modelos exactamente sobre las mismas particiones
set.seed(2026)
k <- 5
folds <- sample(rep(1:k, length.out = nrow(train_feat)))
saveRDS(folds, "data/processed/folds_5cv.rds")

rmse_fn <- function(actual, pred) sqrt(mean((actual - pred)^2))

# ------------------------------------------------------------------------------
# 2. Baselines con Random Forest (ranger): Directo (L2) vs. Log1p + Duan Smearing
# ------------------------------------------------------------------------------
message("Entrenando baselines de Random Forest (5-Fold CV)...")

oof_rf_l2  <- numeric(nrow(train_feat))
oof_rf_log <- numeric(nrow(train_feat))
imp_list   <- vector("list", k)

for (f in 1:k) {
  tr <- train_feat[folds != f, ] %>% select(-ID)
  va <- train_feat[folds == f, ] %>% select(-ID, -GASTOFI_TOTAL)
  
  # A. Ranger directo en euros (L2)
  mod_l2 <- ranger(
    GASTOFI_TOTAL ~ .,
    data      = tr,
    num.trees = 500,
    seed      = 2026 + f
  )
  oof_rf_l2[folds == f] <- predict(mod_l2, data = va)$predictions
  
  # B. Ranger en escala log1p + factor de corrección de Duan (OOB sin leakage)
  y_tr_log <- log1p(tr$GASTOFI_TOTAL)
  tr_log   <- tr %>% mutate(GASTOFI_TOTAL = y_tr_log)
  
  mod_log <- ranger(
    GASTOFI_TOTAL ~ .,
    data       = tr_log,
    num.trees  = 500,
    importance = "impurity",
    seed       = 2026 + f
  )
  
  duan_factor <- mean(exp(y_tr_log - mod_log$predictions), na.rm = TRUE)
  pred_va_log <- predict(mod_log, data = va)$predictions
  oof_rf_log[folds == f] <- pmax(0, exp(pred_va_log) * duan_factor - 1)
  
  imp_list[[f]] <- mod_log$variable.importance
}

cat("\n--- BASELINES 5-FOLD CV (RMSE) ---\n")
cat("Ranger L2 directo: ", round(rmse_fn(y_train, oof_rf_l2),  3), "€\n")
cat("Ranger Log + Duan: ", round(rmse_fn(y_train, oof_rf_log), 3), "€\n")

imp_media <- Reduce("+", imp_list) / k
cat("\nTop 15 variables más importantes (Ranger Log):\n")
print(round(head(sort(imp_media, decreasing = TRUE), 15), 2))

# ------------------------------------------------------------------------------
# 3. Preparación de matrices para LightGBM
# ------------------------------------------------------------------------------
features <- setdiff(names(train_feat), c("ID", "GASTOFI_TOTAL"))
cat_cols <- features[sapply(train_feat[features], is.factor)]

X_train <- train_feat %>%
  select(all_of(features)) %>%
  mutate(across(all_of(cat_cols), ~ as.integer(.x) - 1L)) %>%
  as.matrix()

X_test <- test_feat %>%
  select(all_of(features)) %>%
  mutate(across(all_of(cat_cols), ~ as.integer(.x) - 1L)) %>%
  as.matrix()

# ------------------------------------------------------------------------------
# 4. Entrenamiento 5-Fold CV y predicción promedio en test (LightGBM)
# ------------------------------------------------------------------------------
entrenar_cv_y_test <- function(obj, tw_power = 1.3, lr = 0.025, leaves = 31, seed_base = 2026) {
  oof_pred  <- numeric(nrow(X_train))
  test_pred <- numeric(nrow(X_test))
  
  for (f in 1:k) {
    set.seed(seed_base + f)
    idx_tr <- which(folds != f)
    idx_va <- which(folds == f)
    
    params <- list(
      objective        = obj,
      metric           = "rmse",
      learning_rate    = lr,
      num_leaves       = leaves,
      min_data_in_leaf = 25,
      feature_fraction = 0.8,
      bagging_fraction = 0.8,
      bagging_freq     = 1,
      seed             = seed_base + f,
      verbose          = -1
    )
    
    if (obj == "tweedie") {
      params$tweedie_variance_power <- tw_power
    }
    
    dtrain <- lgb.Dataset(X_train[idx_tr, ], label = y_train[idx_tr], categorical_feature = cat_cols)
    dvalid <- lgb.Dataset.create.valid(dtrain, X_train[idx_va, ], label = y_train[idx_va])
    
    mod <- lgb.train(
      params                = params,
      data                  = dtrain,
      nrounds               = 3000,
      valids                = list(valid = dvalid),
      early_stopping_rounds = 100,
      verbose               = -1
    )
    
    oof_pred[idx_va] <- predict(mod, X_train[idx_va, ])
    test_pred        <- test_pred + predict(mod, X_test) / k
  }
  
  list(oof = oof_pred, test = test_pred)
}

message("\nEntrenando modelos LightGBM (Tweedie 1.3, Tweedie 1.6 y L2)...")
res_tw13 <- entrenar_cv_y_test("tweedie", tw_power = 1.3, seed_base = 2026)
res_tw16 <- entrenar_cv_y_test("tweedie", tw_power = 1.6, seed_base = 3026)
res_l2   <- entrenar_cv_y_test("regression",              seed_base = 4026)

# ------------------------------------------------------------------------------
# 5. Optimización de pesos del ensamble sobre predicciones OOF
# ------------------------------------------------------------------------------
M_oof  <- cbind(tw13 = res_tw13$oof,  tw16 = res_tw16$oof,  l2 = res_l2$oof)
M_test <- cbind(tw13 = res_tw13$test, tw16 = res_tw16$test, l2 = res_l2$test)

opt <- optim(
  par = c(0.5, 0.3, 0.2),
  fn  = function(w) {
    w <- pmax(0, w)
    if (sum(w) == 0) return(1e9)
    w <- w / sum(w)
    rmse_fn(y_train, as.numeric(M_oof %*% w))
  },
  method = "Nelder-Mead"
)

pesos <- pmax(0, opt$par) / sum(pmax(0, opt$par))
names(pesos) <- colnames(M_oof)

oof_ensamble <- as.numeric(M_oof %*% pesos)

cat("\n================ RESULTADOS 5-FOLD CV (RMSE) ================\n")
cat("LightGBM Tweedie 1.3:", round(rmse_fn(y_train, res_tw13$oof), 3), "€\n")
cat("LightGBM Tweedie 1.6:", round(rmse_fn(y_train, res_tw16$oof), 3), "€\n")
cat("LightGBM L2:         ", round(rmse_fn(y_train, res_l2$oof),   3), "€\n")
cat("-------------------------------------------------------------\n")
cat("Pesos óptimos del ensamble:\n")
print(round(pesos, 4))
cat("RMSE CV Ensamble Final:", round(opt$value, 3), "€\n")
cat("=============================================================\n")

# ------------------------------------------------------------------------------
# 6. Diagnóstico de errores OOF (Top 10 peores residuos)
# ------------------------------------------------------------------------------
cat("\n--- Top 10 mayores errores absolutos OOF ---\n")
train_feat %>%
  mutate(
    pred_ens  = round(oof_ensamble, 1),
    error     = round(GASTOFI_TOTAL - oof_ensamble, 1),
    abs_error = abs(error)
  ) %>%
  arrange(desc(abs_error)) %>%
  select(ID, GASTOFI_TOTAL, pred_ens, error, NPERNOC, noches_aloj_pago, alcance_viaje, ALOJ_CATEGORIA, TRANS_CATEGORIA) %>%
  head(10) %>%
  print()

# ------------------------------------------------------------------------------
# 7. Exportación y verificación final del CSV para Kaggle
# ------------------------------------------------------------------------------
pred_final <- pmax(1, as.numeric(M_test %*% pesos))

submission <- tibble(
  ID            = test_feat$ID,
  GASTOFI_TOTAL = round(pred_final, 2)
)

ruta_sub <- "submissions/submission_lgb_ensamble.csv"
write.csv(submission, ruta_sub, row.names = FALSE, quote = FALSE)

# Verificaciones de integridad
check_csv <- read.csv(ruta_sub)
stopifnot(identical(names(check_csv), c("ID", "GASTOFI_TOTAL")))
stopifnot(nrow(check_csv) == nrow(test_feat))
stopifnot(sum(is.na(check_csv$GASTOFI_TOTAL)) == 0)

ruta_sample <- list.files("data", pattern = "sample_submission\\.csv$", recursive = TRUE, full.names = TRUE)
if (length(ruta_sample) > 0) {
  sample_sub <- read.csv(ruta_sample[1])
  stopifnot(identical(as.character(check_csv$ID), as.character(sample_sub$ID)))
  message("Verificación OK: IDs idénticos a ", ruta_sample[1])
}

cat("\nResumen predicciones finales (test):\n")
print(summary(check_csv$GASTOFI_TOTAL))
message("04_modelado_ensamble completado. Archivo guardado en: ", ruta_sub)