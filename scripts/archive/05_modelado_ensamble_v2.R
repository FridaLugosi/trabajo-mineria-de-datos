
# ==============================================================================
# B) XGBOOST 3.2 CON CATEGÓRICAS NATIVAS + LIGHTGBM EXTRA-TREES (mismos 10 folds)
# ==============================================================================
df_cat_tr <- as.data.frame(df_all[seq_len(n_tr), , drop = FALSE])
df_cat_te <- as.data.frame(df_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE])

# 1. Función corregida (sin conflicto de nombres en lm + lineal en z, sin curvatura explosiva)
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
  list(oof = oof_y, test = tst_y, coef_v = coef(fit_all))
}

# 2. Recuperar inv_viaj y np_pago_por_viaj (respetando PAQUETE == "Sí")
prep_v5 <- function(df) {
  df %>%
    mutate(
      inv_viaj          = 1 / viajeros_equiv,
      np_pago_por_viaj  = if_else(as.character(PAQUETE) == "Sí",
                                  noches_aloj_pago,
                                  noches_aloj_pago / viajeros_equiv),
      sqrt_np_pago_viaj = sqrt(np_pago_por_viaj)
    )
}

df_v5_all <- bind_rows(
  prep_v5(train_feat),
  prep_v5(test_feat)
)

cols_excluir_v5 <- c("ID", "GASTOFI_TOTAL",
                     "GRADO_SATISF", "GRADO_SATISF_ESTADO", "GRADO_SATISF_NA", "FIDELIDAD_DEST")
feats_v5 <- setdiff(names(df_v5_all), cols_excluir_v5)
cats_v5  <- feats_v5[sapply(df_v5_all[feats_v5], is.factor)]

X_v5_all <- df_v5_all %>%
  select(all_of(feats_v5)) %>%
  mutate(across(all_of(cats_v5), ~ as.integer(.x) - 1L)) %>%
  as.matrix()
X_v5_tr <- X_v5_all[seq_len(n_tr), , drop = FALSE]
X_v5_te <- X_v5_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]

# Versión con GRADO_SATISF + FIDELIDAD_DEST para test rápido A/B
feats_sf <- setdiff(names(df_v5_all), c("ID", "GASTOFI_TOTAL"))
cats_sf  <- feats_sf[sapply(df_v5_all[feats_sf], is.factor)]
X_sf_all <- df_v5_all %>%
  select(all_of(feats_sf)) %>%
  mutate(across(all_of(cats_sf), ~ as.integer(.x) - 1L)) %>%
  as.matrix()
X_sf_tr <- X_sf_all[seq_len(n_tr), , drop = FALSE]
X_sf_te <- X_sf_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]

fit_lgb_v5 <- function(nombre, Xtr, Xte, cats, obj, tw_power = NULL, target_sqrt = FALSE,
                       leaves = 31, min_leaf = 25, l2 = 0.0, seed_base = 2026) {
  t0 <- proc.time()[["elapsed"]]
  oof_raw <- numeric(n_tr); tst_raw <- numeric(n_te)
  for (f in 1:K_FOLDS) {
    idx_tr <- which(folds != f); idx_va <- which(folds == f)
    y_tr_f <- if (target_sqrt) y_sqrt[idx_tr] else y_train[idx_tr]
    y_va_f <- if (target_sqrt) y_sqrt[idx_va] else y_train[idx_va]
    
    p <- list(
      objective = obj, metric = "rmse", learning_rate = 0.025,
      num_leaves = leaves, min_data_in_leaf = min_leaf, lambda_l2 = l2,
      feature_fraction = 0.8, bagging_fraction = 0.8, bagging_freq = 1,
      force_col_wise = TRUE, num_threads = N_HILOS, seed = seed_base + f, verbose = -1
    )
    if (!is.null(tw_power)) p$tweedie_variance_power <- tw_power
    
    dtr <- lgb.Dataset(Xtr[idx_tr, ], label = y_tr_f, categorical_feature = cats)
    dva <- lgb.Dataset.create.valid(dtr, Xtr[idx_va, ], label = y_va_f)
    mod <- lgb.train(p, dtr, nrounds = 3500, valids = list(v = dva),
                     early_stopping_rounds = 100, verbose = -1)
    oof_raw[idx_va] <- predict(mod, Xtr[idx_va, ])
    tst_raw         <- tst_raw + predict(mod, Xte) / K_FOLDS
  }
  
  if (target_sqrt) {
    r_c <- reconvertir_sqrt_oof(oof_raw, tst_raw)
    r_h <- reconvertir_sqrt_hetero(oof_raw, tst_raw)
    message(sprintf("  [OK] %-14s | const: %.3f € | hetero: %.3f € | %.1f s",
                    nombre, rmse_fn(y_train, r_c$oof), rmse_fn(y_train, r_h$oof),
                    proc.time()[["elapsed"]] - t0))
    return(r_h)
  }
  oof <- pmax(1, oof_raw); tst <- pmax(1, tst_raw)
  message(sprintf("  [OK] %-14s | RMSE OOF: %.3f € | %.1f s",
                  nombre, rmse_fn(y_train, oof), proc.time()[["elapsed"]] - t0))
  list(oof = oof, test = tst)
}

cat("Entrenando bloque limpio v5 (LightGBM puro + test A/B SATISF/FIDELIDAD)...\n")
v5_tw13      <- fit_lgb_v5("tw13_sin_sf",   X_v5_tr, X_v5_te, cats_v5, "tweedie",    tw_power = 1.3, leaves = 31, min_leaf = 25, l2 = 0.0, seed_base = 2026)
v5_tw13_sf   <- fit_lgb_v5("tw13_CON_sf",   X_sf_tr, X_sf_te, cats_sf, "tweedie",    tw_power = 1.3, leaves = 31, min_leaf = 25, l2 = 0.0, seed_base = 2026)
v5_tw15      <- fit_lgb_v5("tw15",          X_v5_tr, X_v5_te, cats_v5, "tweedie",    tw_power = 1.5, leaves = 31, min_leaf = 25, l2 = 0.0, seed_base = 3026)
v5_tw12_deep <- fit_lgb_v5("tw12_deep",     X_v5_tr, X_v5_te, cats_v5, "tweedie",    tw_power = 1.2, leaves = 50, min_leaf = 10, l2 = 1.0, seed_base = 4026)
v5_l2        <- fit_lgb_v5("l2",            X_v5_tr, X_v5_te, cats_v5, "regression",                 leaves = 27, min_leaf = 15, l2 = 1.5, seed_base = 5026)
v5_sqrt_het  <- fit_lgb_v5("sqrt_hetero",   X_v5_tr, X_v5_te, cats_v5, "regression", target_sqrt = TRUE, leaves = 31, min_leaf = 15, l2 = 1.5, seed_base = 6026)

M_v5_oof <- cbind(tw13 = v5_tw13$oof, tw15 = v5_tw15$oof, deep = v5_tw12_deep$oof,
                  l2 = v5_l2$oof, sqrt_het = v5_sqrt_het$oof)
M_v5_tst <- cbind(tw13 = v5_tw13$test, tw15 = v5_tw15$test, deep = v5_tw12_deep$test,
                  l2 = v5_l2$test, sqrt_het = v5_sqrt_het$test)

w_v5   <- opt_pesos_reg(M_v5_oof, y_train, pen = 1000)
oof_v5 <- as.numeric(M_v5_oof %*% w_v5)
tst_v5 <- as.numeric(M_v5_tst %*% w_v5)

oof_v5_ne <- numeric(n_tr)
for (f in 1:K_FOLDS) {
  wf <- opt_pesos_reg(M_v5_oof[folds != f, ], y_train[folds != f], pen = 1000)
  oof_v5_ne[folds == f] <- as.numeric(M_v5_oof[folds != f, ] %*% wf)
}

cat("\n=== ENSAMBLE v5 PURO LIGHTGBM (10-Fold CV) ===\n")
print(round(w_v5, 4))
cat(sprintf("RMSE CV (in): %.3f € | Nested-OOF: %.3f €\n",
            rmse_fn(y_train, oof_v5), rmse_fn(y_train, oof_v5_ne)))

idx_1800 <- which(oof_v5 > 1800)
cat(sprintf("Cola pred > 1800 € (n=%d) | Sesgo (pred - y): %+.1f € | RMSE: %.1f €\n",
            length(idx_1800), mean(oof_v5[idx_1800] - y_train[idx_1800]),
            rmse_fn(y_train[idx_1800], oof_v5[idx_1800])))

cat("\n=== LOS 5 VIAJES CLAVE EN TEST: v1 (186.60) vs v5 PURO LIGHTGBM ===\n")
test_feat %>%
  mutate(v1 = sub_v1$GASTOFI_TOTAL, v5_lgb = round(tst_v5, 1),
         tw13 = round(v5_tw13$test, 1), deep = round(v5_tw12_deep$test, 1),
         sqrt_het = round(v5_sqrt_het$test, 1)) %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_006481", "VIAJE_006790", "VIAJE_007187")) %>%
  select(ID, NPERNOC, PAISDEST, GASTO_BIENDUR, v1, v5_lgb, tw13, deep, sqrt_het) %>%
  print(width = 160)


# REEJECUTAR

# 1. Cálculo corregido del Nested-OOF (folds == f) y comparativa de regularización
grid_p <- c(0, 300, 1000, 2500)
res_v5 <- map_dfr(grid_p, function(pen) {
  w_all  <- opt_pesos_reg(M_v5_oof, y_train, pen = pen)
  oof_in <- as.numeric(M_v5_oof %*% w_all)
  oof_ne <- numeric(n_tr)
  for (f in 1:K_FOLDS) {
    wf <- opt_pesos_reg(M_v5_oof[folds != f, , drop = FALSE], y_train[folds != f], pen = pen)
    oof_ne[folds == f] <- as.numeric(M_v5_oof[folds == f, , drop = FALSE] %*% wf)
  }
  tibble(pen = pen, rmse_in = round(rmse_fn(y_train, oof_in), 3),
         rmse_nested = round(rmse_fn(y_train, oof_ne), 3))
})
print(res_v5)

best_p5 <- res_v5$pen[which.min(res_v5$rmse_nested)]
w_v5    <- opt_pesos_reg(M_v5_oof, y_train, pen = best_p5)
oof_v5  <- as.numeric(M_v5_oof %*% w_v5)
tst_v5  <- pmax(1, as.numeric(M_v5_tst %*% w_v5))

cat("\nPesos finales v5 (pen =", best_p5, "):\n")
print(round(w_v5, 4))

# 2. Comparativa rápida v5 vs v1 (186.60) en TEST
diff_v5_v1 <- tst_v5 - sub_v1$GASTOFI_TOTAL
cat(sprintf("\nv5 vs v1 (186.60) en TEST | RMSD: %.2f € | Cor: %.4f | Sesgo: %+.2f €\n",
            sqrt(mean(diff_v5_v1^2)), cor(tst_v5, sub_v1$GASTOFI_TOTAL), mean(diff_v5_v1)))

tibble(v1 = sub_v1$GASTOFI_TOTAL, v5 = tst_v5, d = diff_v5_v1) %>%
  mutate(tramo_v1 = cut(v1, c(-Inf, 300, 800, 1500, 2500, Inf),
                        labels = c("<=300", "300-800", "800-1500", "1500-2500", ">2500"))) %>%
  group_by(tramo_v1) %>%
  summarise(n = n(), diff_v5_v1 = round(mean(d), 1),
            rmsd = round(sqrt(mean(d^2)), 1), .groups = "drop") %>%
  print()

# 3. Exportación y verificación de integridad
ruta_v5 <- "submissions/submission_lgb_v5.csv"
write.csv(tibble(ID = test_feat$ID, GASTOFI_TOTAL = round(tst_v5, 2)),
          ruta_v5, row.names = FALSE, quote = FALSE)

chk <- read.csv(ruta_v5)
stopifnot(identical(names(chk), c("ID", "GASTOFI_TOTAL")),
          nrow(chk) == n_te, sum(is.na(chk$GASTOFI_TOTAL)) == 0)

ruta_sample <- list.files("data", pattern = "sample_submission\\.csv$", recursive = TRUE, full.names = TRUE)
if (length(ruta_sample) > 0) {
  stopifnot(identical(as.character(chk$ID), as.character(read.csv(ruta_sample[1])$ID)))
}
message("Exportado y verificado OK: ", ruta_v5)


# VERSIÓN V6

# 1. Comparativa b1_lgb (v6) vs v5 (182.29 €) en TEST por tramos
tst_v6 <- b1$test
diff_65 <- tst_v6 - tst_v5

cat(sprintf("v6 (b1_lgb) vs v5 (182.29) en TEST | RMSD: %.2f € | Cor: %.4f | Sesgo: %+.2f €\n",
            sqrt(mean(diff_65^2)), cor(tst_v6, tst_v5), mean(diff_65)))

tibble(v5 = tst_v5, v6 = tst_v6, d = diff_65) %>%
  mutate(tramo_v5 = cut(v5, c(-Inf, 300, 800, 1500, 2500, Inf),
                        labels = c("<=300", "300-800", "800-1500", "1500-2500", ">2500"))) %>%
  group_by(tramo_v5) %>%
  summarise(n = n(), diff_v6_v5 = round(mean(d), 1),
            rmsd = round(sqrt(mean(d^2)), 1), .groups = "drop") %>%
  print()

# 2. Exportación y verificación de integridad
ruta_v6 <- "submissions/submission_lgb_v6.csv"
write.csv(tibble(ID = test_feat$ID, GASTOFI_TOTAL = round(tst_v6, 2)),
          ruta_v6, row.names = FALSE, quote = FALSE)

chk6 <- read.csv(ruta_v6)
stopifnot(identical(names(chk6), c("ID", "GASTOFI_TOTAL")),
          nrow(chk6) == n_te, sum(is.na(chk6$GASTOFI_TOTAL)) == 0)

ruta_sample <- list.files("data", pattern = "sample_submission\\.csv$", recursive = TRUE, full.names = TRUE)
if (length(ruta_sample) > 0) {
  stopifnot(identical(as.character(chk6$ID), as.character(read.csv(ruta_sample[1])$ID)))
}
message("Exportado y verificado OK: ", ruta_v6)