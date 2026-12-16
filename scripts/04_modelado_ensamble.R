# ==============================================================================
# 04_modelado_ensamble.R — Ensamble Final v8 (v6 completo + Multi-Seed Bagging)
# 10-Fold Estratificado | LightGBM Categóricas Nativas | Nested-OOF Blending
# ==============================================================================

source("scripts/00_setup.R")

t_inicio <- proc.time()[["elapsed"]]
K_FOLDS  <- 10L
SEEDS    <- c(2026L, 5026L, 8026L)

n_cores <- suppressWarnings(parallel::detectCores(logical = FALSE))
if (is.na(n_cores) || n_cores < 1L) n_cores <- 4L
N_HILOS <- min(4L, as.integer(n_cores))

# ------------------------------------------------------------------------------
# 1. Carga, exclusión de variables post-viaje validadas y folds estratificados
# ------------------------------------------------------------------------------
train_feat <- readRDS("data/processed/train_features.rds")
test_feat  <- readRDS("data/processed/test_features.rds")

y_train <- train_feat$GASTOFI_TOTAL
y_sqrt  <- sqrt(y_train)
n_tr    <- nrow(train_feat)
n_te    <- nrow(test_feat)

cols_excluir <- c(
  "ID", "GASTOFI_TOTAL",
  "GRADO_SATISF", "GRADO_SATISF_ESTADO", "GRADO_SATISF_NA", "FIDELIDAD_DEST"
)

features <- setdiff(names(train_feat), cols_excluir)
cat_cols <- features[sapply(train_feat[features], is.factor)]

set.seed(2026)
estratos <- ntile(y_train, 10L)
folds <- integer(n_tr)
for (e in 1:10) {
  idx_e <- which(estratos == e)
  folds[idx_e] <- sample(rep(1:K_FOLDS, length.out = length(idx_e)))
}
saveRDS(folds, sprintf("data/processed/folds_%dcv_strat.rds", K_FOLDS))

rmse_fn <- function(actual, pred) sqrt(mean((actual - pred)^2))

# Matriz numérica + índices enteros 0-based para categóricas nativas de LightGBM
df_all <- bind_rows(
  train_feat %>% select(all_of(features)),
  test_feat  %>% select(all_of(features))
)

X_lgb_all <- df_all %>%
  mutate(across(all_of(cat_cols), ~ as.integer(.x) - 1L)) %>%
  as.matrix()

X_lgb_tr <- X_lgb_all[seq_len(n_tr), , drop = FALSE]
X_lgb_te <- X_lgb_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]

message(sprintf("Matriz v8 lista | %d features (%d categóricas) | %d folds x %d semillas | Hilos: %d",
                ncol(X_lgb_tr), length(cat_cols), K_FOLDS, length(SEEDS), N_HILOS))

# ------------------------------------------------------------------------------
# 2. Reconversión insesgada de sqrt(y) con varianza heterocedástica OOF
# ------------------------------------------------------------------------------
reconvertir_sqrt_hetero <- function(oof_z, tst_z) {
  res2  <- (y_sqrt - oof_z)^2
  oof_y <- numeric(n_tr)
  
  for (f in 1:K_FOLDS) {
    tr_i  <- which(folds != f); va_i <- which(folds == f)
    fit_v <- lm(res2 ~ z, data = data.frame(res2 = res2[tr_i], z = oof_z[tr_i]))
    v_va  <- pmax(1.0, as.numeric(predict(fit_v, newdata = data.frame(z = oof_z[va_i]))))
    oof_y[va_i] <- pmax(1, pmax(0, oof_z[va_i])^2 + v_va)
  }
  
  fit_all <- lm(res2 ~ z, data = data.frame(res2 = res2, z = oof_z))
  v_te    <- pmax(1.0, as.numeric(predict(fit_all, newdata = data.frame(z = tst_z))))
  tst_y   <- pmax(1, pmax(0, tst_z)^2 + v_te)
  
  list(oof = oof_y, test = tst_y)
}

# ------------------------------------------------------------------------------
# 3. Entrenamiento 10-Fold CV con Multi-Seed Bagging (3 semillas por receta)
# ------------------------------------------------------------------------------
fit_lgb_bagged <- function(nombre, obj, tw_power = NULL, target_sqrt = FALSE,
                           leaves = 31, min_leaf = 20, l2 = 0.5,
                           lr = 0.03, feat_frac = 0.8, offset_seed = 0L) {
  t0 <- proc.time()[["elapsed"]]
  n_s <- length(SEEDS)
  oof_acc <- numeric(n_tr)
  tst_acc <- numeric(n_te)
  iters_all <- integer(0)
  
  for (s_idx in seq_along(SEEDS)) {
    seed_s <- SEEDS[s_idx] + offset_seed
    oof_s  <- numeric(n_tr)
    tst_s  <- numeric(n_te)
    
    for (f in 1:K_FOLDS) {
      idx_tr <- which(folds != f); idx_va <- which(folds == f)
      y_tr_f <- if (target_sqrt) y_sqrt[idx_tr] else y_train[idx_tr]
      y_va_f <- if (target_sqrt) y_sqrt[idx_va] else y_train[idx_va]
      
      p <- list(
        objective = obj, metric = "rmse", learning_rate = lr,
        num_leaves = leaves, min_data_in_leaf = min_leaf, lambda_l2 = l2,
        feature_fraction = feat_frac, bagging_fraction = 0.8, bagging_freq = 1,
        force_col_wise = TRUE, num_threads = N_HILOS,
        seed = seed_s + f, verbose = -1
      )
      if (!is.null(tw_power)) p$tweedie_variance_power <- tw_power
      
      dtr <- lgb.Dataset(X_lgb_tr[idx_tr, ], label = y_tr_f, categorical_feature = cat_cols)
      dva <- lgb.Dataset.create.valid(dtr, X_lgb_tr[idx_va, ], label = y_va_f)
      
      mod <- lgb.train(p, dtr, nrounds = 3500, valids = list(v = dva),
                       early_stopping_rounds = 90, verbose = -1)
      iters_all <- c(iters_all, mod$best_iter)
      
      oof_s[idx_va] <- predict(mod, X_lgb_tr[idx_va, ])
      tst_s         <- tst_s + predict(mod, X_lgb_te) / K_FOLDS
    }
    
    oof_acc <- oof_acc + oof_s / n_s
    tst_acc <- tst_acc + tst_s / n_s
  }
  
  # Si es sqrt(y), promediamos z entre semillas primero y luego reconvertimos OOF
  if (target_sqrt) {
    rec <- reconvertir_sqrt_hetero(oof_acc, tst_acc)
    oof <- rec$oof; tst <- rec$test
  } else {
    oof <- pmax(1, oof_acc); tst <- pmax(1, tst_acc)
  }
  
  message(sprintf("  [OK] %-12s | RMSE OOF: %.3f € | iter media: %.0f | %.1f s",
                  nombre, rmse_fn(y_train, oof), mean(iters_all),
                  proc.time()[["elapsed"]] - t0))
  list(oof = oof, test = tst)
}

message("Entrenando 6 recetas LightGBM con 3-seed bagging sobre features v6...")
r_tw108 <- fit_lgb_bagged("lgb_tw108",   "tweedie",    tw_power = 1.08, leaves = 31, min_leaf = 20, l2 = 0.5, offset_seed = 100L)
r_tw120 <- fit_lgb_bagged("lgb_tw120d",  "tweedie",    tw_power = 1.20, leaves = 45, min_leaf = 12, l2 = 1.0, offset_seed = 200L)
r_tw130 <- fit_lgb_bagged("lgb_tw130",   "tweedie",    tw_power = 1.30, leaves = 31, min_leaf = 25, l2 = 0.0, offset_seed = 300L)
r_pois  <- fit_lgb_bagged("lgb_poisson", "poisson",                     leaves = 31, min_leaf = 20, l2 = 0.5, offset_seed = 400L)
r_sq_h  <- fit_lgb_bagged("lgb_sqrt_h",  "regression", target_sqrt = TRUE, leaves = 31, min_leaf = 15, l2 = 1.5, offset_seed = 500L)
r_l2    <- fit_lgb_bagged("lgb_l2",      "regression",                  leaves = 27, min_leaf = 15, l2 = 1.5, offset_seed = 600L)

# ------------------------------------------------------------------------------
# 4. Blending convexo regularizado validado por Nested-OOF (0 leakage)
# ------------------------------------------------------------------------------
M_oof <- cbind(
  tw108   = r_tw108$oof,
  tw120d  = r_tw120$oof,
  tw130   = r_tw130$oof,
  poisson = r_pois$oof,
  sqrt_h  = r_sq_h$oof,
  l2      = r_l2$oof
)

M_test <- cbind(
  tw108   = r_tw108$test,
  tw120d  = r_tw120$test,
  tw130   = r_tw130$test,
  poisson = r_pois$test,
  sqrt_h  = r_sq_h$test,
  l2      = r_l2$test
)

opt_pesos_reg <- function(M_sub, y_sub, pen = 0) {
  m <- ncol(M_sub)
  u <- rep(1 / m, m)
  obj_fn <- function(theta) {
    e <- exp(theta - max(theta))
    w <- e / sum(e)
    mean((y_sub - as.numeric(M_sub %*% w))^2) + pen * sum((w - u)^2)
  }
  o <- optim(rep(0, m), obj_fn, method = "BFGS", control = list(maxit = 2000, reltol = 1e-12))
  e <- exp(o$par - max(o$par))
  w <- e / sum(e)
  names(w) <- colnames(M_sub)
  w
}

grid_pen <- c(0, 300, 1000, 2500)
res_pen <- map_dfr(grid_pen, function(pen) {
  w_all  <- opt_pesos_reg(M_oof, y_train, pen = pen)
  oof_in <- as.numeric(M_oof %*% w_all)
  oof_ne <- numeric(n_tr)
  for (f in 1:K_FOLDS) {
    wf <- opt_pesos_reg(M_oof[folds != f, , drop = FALSE], y_train[folds != f], pen = pen)
    oof_ne[folds == f] <- as.numeric(M_oof[folds == f, , drop = FALSE] %*% wf)
  }
  tibble(
    pen         = pen,
    rmse_in     = round(rmse_fn(y_train, oof_in), 3),
    rmse_nested = round(rmse_fn(y_train, oof_ne), 3)
  )
})

cat("\n=== SELECCIÓN DE REGULARIZACIÓN DEL BLENDING (Nested-OOF) ===\n")
print(as.data.frame(res_pen), row.names = FALSE)

best_pen     <- res_pen$pen[which.min(res_pen$rmse_nested)]
pesos        <- opt_pesos_reg(M_oof, y_train, pen = best_pen)
oof_ensamble <- as.numeric(M_oof %*% pesos)
pred_final   <- pmax(1, as.numeric(M_test %*% pesos))

rmses_fold <- sapply(1:K_FOLDS, function(f) rmse_fn(y_train[folds == f], oof_ensamble[folds == f]))

cat(sprintf("\n================ RESULTADOS FINALES v8 (%d-FOLD x %d SEEDS | pen=%.0f) ================\n",
            K_FOLDS, length(SEEDS), best_pen))
for (nm in colnames(M_oof)) {
  cat(sprintf("  %-10s: %.3f €\n", nm, rmse_fn(y_train, M_oof[, nm])))
}
cat("--------------------------------------------------------------------------------\n")
cat("Pesos del ensamble:\n")
print(round(pesos, 4))
cat(sprintf("RMSE CV Ensamble (in):     %.3f € (ref v6: 150.841 €)\n", rmse_fn(y_train, oof_ensamble)))
cat(sprintf("RMSE CV Ensamble (Nested): %.3f € (ref v6: 151.234 €)\n", min(res_pen$rmse_nested)))
cat(sprintf("Media folds: %.2f € | SD entre folds: %.2f €\n", mean(rmses_fold), sd(rmses_fold)))
cat("================================================================================\n")

# ------------------------------------------------------------------------------
# 5. Calibración OOF y auditoría en TEST frente a v6 (175.66 €)
# ------------------------------------------------------------------------------
cat("\n=== CALIBRACIÓN REAL DE v8 POR TRAMO (pred - y) ===\n")
tibble(y = y_train, pred = oof_ensamble) %>%
  mutate(tramo = cut(pred, c(-Inf, 200, 500, 1000, 1800, 2800, Inf),
                     labels = c("<=200", "200-500", "500-1000", "1000-1800", "1800-2800", ">2800"))) %>%
  group_by(tramo) %>%
  summarise(n = n(), media_pred = round(mean(pred), 1), media_real = round(mean(y), 1),
            sesgo = round(mean(pred - y), 1), rmse = round(sqrt(mean((y - pred)^2)), 1),
            .groups = "drop") %>%
  print()

if (file.exists("submissions/submission_lgb_v6.csv")) {
  sub_v6 <- read.csv("submissions/submission_lgb_v6.csv")
  diff_86 <- pred_final - sub_v6$GASTOFI_TOTAL
  cat(sprintf("\nv8 vs v6 (175.66 €) en TEST | RMSD: %.2f € | Cor: %.4f | Sesgo: %+.2f €\n",
              sqrt(mean(diff_86^2)), cor(pred_final, sub_v6$GASTOFI_TOTAL), mean(diff_86)))
  
  tibble(v6 = sub_v6$GASTOFI_TOTAL, v8 = pred_final, d = diff_86) %>%
    mutate(tramo = cut(v6, c(-Inf, 300, 800, 1500, 2500, Inf),
                       labels = c("<=300", "300-800", "800-1500", "1500-2500", ">2500"))) %>%
    group_by(tramo) %>%
    summarise(n = n(), diff_media = round(mean(d), 1),
              rmsd = round(sqrt(mean(d^2)), 1), .groups = "drop") %>%
    print()
  
  cat("\n=== VIAJES CLAVE EN TEST: v6 (175.66) vs v8 FINAL ===\n")
  test_feat %>%
    mutate(v6 = sub_v6$GASTOFI_TOTAL, v8 = round(pred_final, 1), diff = round(v8 - v6, 1)) %>%
    filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_007072", "VIAJE_006958", "VIAJE_007187")) %>%
    select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, v6, v8, diff) %>%
    print(width = 160)
}

# ------------------------------------------------------------------------------
# 6. Guardado de artefactos OOF y exportación verificada del CSV final
# ------------------------------------------------------------------------------
saveRDS(
  list(M_oof = M_oof, M_test = M_test, pesos = pesos,
       oof = oof_ensamble, pred = pred_final, rmses_fold = rmses_fold),
  "data/processed/resultados_ensamble_v8.rds"
)

ruta_sub <- "submissions/submission_lgb_v8_final.csv"
write.csv(
  tibble(ID = test_feat$ID, GASTOFI_TOTAL = round(pred_final, 2)),
  ruta_sub, row.names = FALSE, quote = FALSE
)

chk <- read.csv(ruta_sub)
stopifnot(
  identical(names(chk), c("ID", "GASTOFI_TOTAL")),
  nrow(chk) == n_te,
  sum(is.na(chk$GASTOFI_TOTAL)) == 0
)

ruta_sample <- list.files("data", pattern = "sample_submission\\.csv$", recursive = TRUE, full.names = TRUE)
if (length(ruta_sample) > 0) {
  stopifnot(identical(as.character(chk$ID), as.character(read.csv(ruta_sample[1])$ID)))
  message("Verificación OK: IDs idénticos a ", ruta_sample[1])
}

cat("\nResumen predicciones finales v8 (test):\n")
print(summary(chk$GASTOFI_TOTAL))
message(sprintf("04_modelado_ensamble (v8 final) completado en %.1f s. Archivo: %s",
                proc.time()[["elapsed"]] - t_inicio, ruta_sub))