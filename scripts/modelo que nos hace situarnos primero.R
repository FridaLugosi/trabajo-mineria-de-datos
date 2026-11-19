library(ranger)

set.seed(2026)
k <- 5
folds <- sample(rep(1:k, length.out = nrow(train_feat)))

# Guardar los folds para que TODOS tus modelos futuros se comparen exactamente igual
saveRDS(folds, "folds_5cv.rds")

oof_pred <- numeric(nrow(train_feat))

for (f in 1:k) {
  tr <- train_feat[folds != f, ] %>% select(-ID)
  va <- train_feat[folds == f, ] %>% select(-ID, -GASTOFI_TOTAL)
  
  mod <- ranger(
    GASTOFI_TOTAL ~ .,
    data = tr,
    num.trees = 500,
    seed = 2026 + f
  )
  
  oof_pred[folds == f] <- predict(mod, data = va)$predictions
}

rmse_cv <- sqrt(mean((train_feat$GASTOFI_TOTAL - oof_pred)^2))
cat("RMSE 5-Fold CV Baseline (Ranger L2):", round(rmse_cv, 3), "\n")



library(ranger)
library(dplyr)

folds <- readRDS("folds_5cv.rds")
k <- max(folds)

oof_pred_log <- numeric(nrow(train_feat))
imp_list <- vector("list", k)

for (f in 1:k) {
  tr <- train_feat[folds != f, ] %>% select(-ID)
  va <- train_feat[folds == f, ] %>% select(-ID, -GASTOFI_TOTAL)
  
  y_tr_log <- log1p(tr$GASTOFI_TOTAL)
  tr_mod <- tr %>% mutate(GASTOFI_TOTAL = y_tr_log)
  
  mod <- ranger(
    GASTOFI_TOTAL ~ .,
    data = tr_mod,
    num.trees = 500,
    importance = "impurity",
    seed = 2026 + f
  )
  
  # Predicción OOB en train para estimar el factor de Duan sin leakage
  residuos_tr <- y_tr_log - mod$predictions
  duan_factor <- mean(exp(residuos_tr), na.rm = TRUE)
  
  pred_va_log <- predict(mod, data = va)$predictions
  oof_pred_log[folds == f] <- pmax(0, exp(pred_va_log) * duan_factor - 1)
  
  imp_list[[f]] <- mod$variable.importance
}

rmse_log_duan <- sqrt(mean((train_feat$GASTOFI_TOTAL - oof_pred_log)^2))
rmse_blend    <- sqrt(mean((train_feat$GASTOFI_TOTAL - (0.5 * oof_pred + 0.5 * oof_pred_log))^2))

cat("RMSE Ranger L2 directo:   ", round(rmse_cv, 3), "\n")
cat("RMSE Ranger Log + Duan:   ", round(rmse_log_duan, 3), "\n")
cat("RMSE Blend 50/50 ambos:   ", round(rmse_blend, 3), "\n")

# Top 25 variables más importantes promedio en los 5 folds
imp_media <- Reduce("+", imp_list) / k
sort(imp_media, decreasing = TRUE) %>% head(25)




library(lightgbm)
library(dplyr)

folds <- readRDS("folds_5cv.rds")
k <- max(folds)

# Preparar matrices numéricas/categóricas para LightGBM
features <- setdiff(names(train_feat), c("ID", "GASTOFI_TOTAL"))
cat_cols <- features[sapply(train_feat[features], is.factor)]

# Convertir factores a enteros 0-indexed (o pasar data.matrix con categorical_feature)
X_all <- train_feat %>%
  select(all_of(features)) %>%
  mutate(across(all_of(cat_cols), ~ as.integer(.x) - 1L)) %>%
  as.matrix()

y_all <- train_feat$GASTOFI_TOTAL

# Función de CV reutilizable para probar objetivos de LightGBM
evaluar_lgb <- function(obj, tweedie_power = 1.5, lr = 0.03) {
  oof <- numeric(length(y_all))
  
  params <- list(
    objective = obj,
    metric = "rmse",
    learning_rate = lr,
    num_leaves = 31,
    min_data_in_leaf = 25,
    feature_fraction = 0.8,
    bagging_fraction = 0.8,
    bagging_freq = 1,
    verbose = -1
  )
  
  if (obj == "tweedie") {
    params$tweedie_variance_power <- tweedie_power
  }
  
  for (f in 1:k) {
    idx_tr <- which(folds != f)
    idx_va <- which(folds == f)
    
    dtrain <- lgb.Dataset(X_all[idx_tr, ], label = y_all[idx_tr], categorical_feature = cat_cols)
    dvalid <- lgb.Dataset.create.valid(dtrain, X_all[idx_va, ], label = y_all[idx_va])
    
    mod <- lgb.train(
      params = params,
      data = dtrain,
      nrounds = 2500,
      valids = list(valid = dvalid),
      early_stopping_rounds = 80,
      verbose = -1
    )
    
    oof[idx_va] <- predict(mod, X_all[idx_va, ])
  }
  
  return(oof)
}

set.seed(2026)
oof_lgb_l2  <- evaluar_lgb("regression")
oof_lgb_tw1 <- evaluar_lgb("tweedie", tweedie_power = 1.3)
oof_lgb_tw2 <- evaluar_lgb("tweedie", tweedie_power = 1.6)

cat("RMSE Ranger L2:          ", round(sqrt(mean((y_all - oof_pred)^2)), 3), "\n")
cat("RMSE LightGBM L2:        ", round(sqrt(mean((y_all - oof_lgb_l2)^2)), 3), "\n")
cat("RMSE LightGBM Tweedie 1.3:", round(sqrt(mean((y_all - oof_lgb_tw1)^2)), 3), "\n")
cat("RMSE LightGBM Tweedie 1.6:", round(sqrt(mean((y_all - oof_lgb_tw2)^2)), 3), "\n")
cat("RMSE Blend Ranger + LGB: ", round(sqrt(mean((y_all - (0.35 * oof_pred + 0.65 * oof_lgb_tw2))^2)), 3), "\n")





# Buscar los pesos óptimos que minimizan el RMSE en CV
M_oof <- cbind(tw13 = oof_lgb_tw1, tw16 = oof_lgb_tw2, l2 = oof_lgb_l2, rf = oof_pred)

loss_fn <- function(w) {
  w <- pmax(0, w)
  if (sum(w) == 0) return(1e9)
  w <- w / sum(w)
  pred <- as.numeric(M_oof %*% w)
  sqrt(mean((y_all - pred)^2))
}

opt <- optim(c(0.5, 0.4, 0.1, 0), loss_fn, method = "Nelder-Mead")
pesos <- pmax(0, opt$par) / sum(pmax(0, opt$par))
names(pesos) <- colnames(M_oof)

print(round(pesos, 4))
cat("RMSE Ensamble Óptimo:", round(opt$value, 3), "\n")



train_feat %>%
  mutate(
    pred_tw13 = oof_lgb_tw1,
    error     = GASTOFI_TOTAL - pred_tw13,
    abs_error = abs(error)
  ) %>%
  arrange(desc(abs_error)) %>%
  select(ID, GASTOFI_TOTAL, pred_tw13, error, NPERNOC, noches_aloj_pago, alcance_viaje, ALOJ_CATEGORIA, TRANS_CATEGORIA) %>%
  head(15)


evaluar_lgb_tuned <- function(X_mat, cat_names, tw_power = 1.25, leaves = 19, min_leaf = 40) {
  oof <- numeric(length(y_all))
  
  params <- list(
    objective = "tweedie",
    tweedie_variance_power = tw_power,
    metric = "rmse",
    learning_rate = 0.015,
    num_leaves = leaves,
    min_data_in_leaf = min_leaf,
    feature_fraction = 0.7,
    bagging_fraction = 0.8,
    bagging_freq = 1,
    lambda_l1 = 1.0,
    lambda_l2 = 5.0,
    verbose = -1
  )
  
  for (f in 1:k) {
    idx_tr <- which(folds != f)
    idx_va <- which(folds == f)
    
    dtrain <- lgb.Dataset(X_mat[idx_tr, ], label = y_all[idx_tr], categorical_feature = cat_names)
    dvalid <- lgb.Dataset.create.valid(dtrain, X_mat[idx_va, ], label = y_all[idx_va])
    
    mod <- lgb.train(
      params = params,
      data = dtrain,
      nrounds = 4000,
      valids = list(valid = dvalid),
      early_stopping_rounds = 120,
      verbose = -1
    )
    
    oof[idx_va] <- predict(mod, X_mat[idx_va, ])
  }
  return(oof)
}

set.seed(2026)
oof_tw_tuned1 <- evaluar_lgb_tuned(X_all, cat_cols, tw_power = 1.25, leaves = 19, min_leaf = 40)
oof_tw_tuned2 <- evaluar_lgb_tuned(X_all, cat_cols, tw_power = 1.35, leaves = 15, min_leaf = 50)

cat("RMSE Tweedie Tuned (1.25, leaves=19):", round(sqrt(mean((y_all - oof_tw_tuned1)^2)), 3), "\n")
cat("RMSE Tweedie Tuned (1.35, leaves=15):", round(sqrt(mean((y_all - oof_tw_tuned2)^2)), 3), "\n")



# 1. Comprobar el impacto del fallo crucero/embarcación en train
train_feat %>%
  filter(grepl("Crucero|Embarcación", TRANSPRIN, ignore.case = TRUE), es_aloj_pago == 0) %>%
  select(ID, GASTOFI_TOTAL, NPERNOC, ALOJAPRIN, TRANSPRIN)



library(lightgbm)
library(dplyr)

# 1. Aplicar corrección de cruceros/embarcaciones en train y test
corregir_barcos <- function(df) {
  df %>%
    mutate(
      es_aloj_pago = if_else(
        grepl("Crucero|Embarcación", TRANSPRIN, ignore.case = TRUE),
        1L, es_aloj_pago
      ),
      noches_aloj_pago = NPERNOC * es_aloj_pago
    )
}

train_feat <- corregir_barcos(train_feat)
test_feat  <- corregir_barcos(test_feat)

# 2. Preparar matrices para LightGBM
folds <- readRDS("folds_5cv.rds")
k <- max(folds)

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

y_train <- train_feat$GASTOFI_TOTAL

# 3. Entrenamiento 5-Fold CV y predicción promedio en test
entrenar_cv_y_test <- function(obj, tw_power = 1.3, lr = 0.025, leaves = 31, seed_base = 2026) {
  oof_pred  <- numeric(nrow(X_train))
  test_pred <- numeric(nrow(X_test))
  
  params <- list(
    objective = obj,
    metric = "rmse",
    learning_rate = lr,
    num_leaves = leaves,
    min_data_in_leaf = 25,
    feature_fraction = 0.8,
    bagging_fraction = 0.8,
    bagging_freq = 1,
    verbose = -1
  )
  
  if (obj == "tweedie") {
    params$tweedie_variance_power <- tw_power
  }
  
  for (f in 1:k) {
    set.seed(seed_base + f)
    idx_tr <- which(folds != f)
    idx_va <- which(folds == f)
    
    dtrain <- lgb.Dataset(X_train[idx_tr, ], label = y_train[idx_tr], categorical_feature = cat_cols)
    dvalid <- lgb.Dataset.create.valid(dtrain, X_train[idx_va, ], label = y_train[idx_va])
    
    mod <- lgb.train(
      params = params,
      data = dtrain,
      nrounds = 3000,
      valids = list(valid = dvalid),
      early_stopping_rounds = 100,
      verbose = -1
    )
    
    oof_pred[idx_va] <- predict(mod, X_train[idx_va, ])
    test_pred <- test_pred + predict(mod, X_test) / k
  }
  
  list(oof = oof_pred, test = test_pred)
}

res_tw13 <- entrenar_cv_y_test("tweedie", tw_power = 1.3, seed_base = 2026)
res_tw16 <- entrenar_cv_y_test("tweedie", tw_power = 1.6, seed_base = 3026)
res_l2   <- entrenar_cv_y_test("regression",              seed_base = 4026)

cat("RMSE CV Tweedie 1.3:", round(sqrt(mean((y_train - res_tw13$oof)^2)), 3), "\n")
cat("RMSE CV Tweedie 1.6:", round(sqrt(mean((y_train - res_tw16$oof)^2)), 3), "\n")
cat("RMSE CV L2:         ", round(sqrt(mean((y_train - res_l2$oof)^2)),   3), "\n")

# 4. Optimizar pesos del ensamble sobre OOF
M_oof  <- cbind(tw13 = res_tw13$oof,  tw16 = res_tw16$oof,  l2 = res_l2$oof)
M_test <- cbind(tw13 = res_tw13$test, tw16 = res_tw16$test, l2 = res_l2$test)

opt <- optim(
  c(0.5, 0.3, 0.2),
  function(w) {
    w <- pmax(0, w)
    if (sum(w) == 0) return(1e9)
    w <- w / sum(w)
    sqrt(mean((y_train - as.numeric(M_oof %*% w))^2))
  },
  method = "Nelder-Mead"
)

pesos <- pmax(0, opt$par) / sum(pmax(0, opt$par))
names(pesos) <- colnames(M_oof)

print(round(pesos, 4))
cat("RMSE CV Ensamble Final:", round(opt$value, 3), "\n")

# 5. Exportar submission final
pred_final <- pmax(1, as.numeric(M_test %*% pesos))

submission <- tibble(
  ID = test_feat$ID,
  GASTOFI_TOTAL = round(pred_final, 2)
)

stopifnot(nrow(submission) == nrow(test_feat))
stopifnot(sum(is.na(submission$GASTOFI_TOTAL)) == 0)

summary(submission$GASTOFI_TOTAL)
write.csv(submission, "submission_lgb_ensamble.csv", row.names = FALSE, quote = FALSE)




sample_sub <- read.csv("sample_submission.csv")
stopifnot(identical(as.character(submission$ID), as.character(sample_sub$ID)))
head(submission, 5)


# Buscar dónde está sample_submission.csv dentro de tu directorio o subcarpetas
ruta_sample <- list.files(pattern = "sample_submission\\.csv$", recursive = TRUE, full.names = TRUE)

if (length(ruta_sample) > 0) {
  sample_sub <- read.csv(ruta_sample[1])
  stopifnot(identical(as.character(submission$ID), as.character(sample_sub$ID)))
  cat("OK: IDs idénticos a", ruta_sample[1], "\n")
} else {
  # Comprobación alternativa directamente contra el fichero creado
  check_csv <- read.csv("submission_lgb_ensamble.csv")
  stopifnot(identical(names(check_csv), c("ID", "GASTOFI_TOTAL")))
  stopifnot(nrow(check_csv) == nrow(test_feat))
  stopifnot(sum(is.na(check_csv$GASTOFI_TOTAL)) == 0)
  cat("OK: Formato y filas verificados correctamente.\n")
}

# Ver las primeras 5 líneas exactas del CSV que vas a subir
readLines("submission_lgb_ensamble.csv", n = 6)
