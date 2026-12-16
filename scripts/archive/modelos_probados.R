library(Matrix)
library(xgboost)
library(glmnet)

# 1. Sanity check clave de negocio: ¿GASTOFI_TOTAL escala con el nº de viajeros (MIEMV)?
cat("=== GASTOFI_TOTAL según MIEMV (¿gasto por persona o por grupo?) ===\n")
train_feat %>%
  group_by(MIEMV) %>%
  summarise(n = n(), media = round(mean(GASTOFI_TOTAL), 1),
            mediana = round(median(GASTOFI_TOTAL), 1),
            media_por_noche = round(mean(GASTOFI_TOTAL / NPERNOC), 1), .groups = "drop") %>%
  print()

# 2. Preparar matrices limpias (solo feats_solo_v1, base 154.037 €)
df_mod <- train_feat %>% select(all_of(feats_solo_v1))
cat_c  <- feats_solo_v1[sapply(df_mod, is.factor)]

# Matriz para LightGBM
X_lgb <- df_mod %>%
  mutate(across(all_of(cat_c), ~ as.integer(.x) - 1L)) %>%
  as.matrix()

# Matriz dispersa one-hot para XGBoost y glmnet (incluyendo log1p(NPERNOC) para glmnet)
X_sp <- sparse.model.matrix(~ . + log1p(NPERNOC) - 1, data = df_mod)

oof_lgb_tw12 <- numeric(nrow(df_mod))
oof_lgb_tw14 <- numeric(nrow(df_mod))
oof_xgb_tw13 <- numeric(nrow(df_mod))
oof_xgb_l2   <- numeric(nrow(df_mod))
oof_glmnet   <- numeric(nrow(df_mod))

usa_evals <- "evals" %in% names(formals(xgb.train))

cat("\nEntrenando 3 familias sobre folds_5cv.rds (base limpia)...\n")
for (f in 1:5) {
  idx_tr <- which(folds_orig != f)
  idx_va <- which(folds_orig == f)
  
  # A) LightGBM Tweedie 1.2 y 1.4
  dtr_l <- lgb.Dataset(X_lgb[idx_tr, ], label = y_train[idx_tr], categorical_feature = cat_c)
  dva_l <- lgb.Dataset.create.valid(dtr_l, X_lgb[idx_va, ], label = y_train[idx_va])
  
  for (pw in c(1.2, 1.4)) {
    mod_l <- lgb.train(
      params = list(objective = "tweedie", tweedie_variance_power = pw, metric = "rmse",
                    learning_rate = 0.025, num_leaves = 31, min_data_in_leaf = 25,
                    feature_fraction = 0.8, bagging_fraction = 0.8, bagging_freq = 1,
                    force_col_wise = TRUE, num_threads = 4L, seed = 2026 + f, verbose = -1),
      data = dtr_l, nrounds = 3000, valids = list(v = dva_l),
      early_stopping_rounds = 100, verbose = -1
    )
    if (pw == 1.2) oof_lgb_tw12[idx_va] <- predict(mod_l, X_lgb[idx_va, ])
    if (pw == 1.4) oof_lgb_tw14[idx_va] <- predict(mod_l, X_lgb[idx_va, ])
  }
  
  # B) XGBoost Tweedie 1.3 y L2
  dtr_x <- xgb.DMatrix(X_sp[idx_tr, ], label = y_train[idx_tr])
  dva_x <- xgb.DMatrix(X_sp[idx_va, ], label = y_train[idx_va])
  
  fit_xgb <- function(obj, tw = NULL, seed_offset = 0L) {
    par <- list(objective = obj, eval_metric = "rmse", eta = 0.03, max_depth = 6,
                min_child_weight = 15, subsample = 0.8, colsample_bytree = 0.7,
                reg_alpha = 0.5, reg_lambda = 2.0, nthread = 4L)
    if (!is.null(tw)) par$tweedie_variance_power <- tw
    set.seed(2026 + f + seed_offset)
    if (usa_evals) {
      xgb.train(params = par, data = dtr_x, nrounds = 2500, evals = list(val = dva_x),
                early_stopping_rounds = 80, verbose = 0)
    } else {
      xgb.train(params = par, data = dtr_x, nrounds = 2500, watchlist = list(val = dva_x),
                early_stopping_rounds = 80, verbose = 0)
    }
  }
  
  oof_xgb_tw13[idx_va] <- predict(fit_xgb("reg:tweedie", tw = 1.3, seed_offset = 100L), dva_x)
  oof_xgb_l2[idx_va]   <- predict(fit_xgb("reg:squarederror",      seed_offset = 200L), dva_x)
  
  # C) ElasticNet (glmnet) en escala log1p + Duan smearing
  set.seed(2026 + f)
  y_tr_log <- log1p(y_train[idx_tr])
  mod_g    <- cv.glmnet(X_sp[idx_tr, ], y_tr_log, alpha = 0.3, nfolds = 5)
  p_tr_log <- as.numeric(predict(mod_g, X_sp[idx_tr, ], s = "lambda.min"))
  duan     <- mean(exp(y_tr_log - p_tr_log))
  p_va_log <- as.numeric(predict(mod_g, X_sp[idx_va, ], s = "lambda.min"))
  oof_glmnet[idx_va] <- pmax(1, exp(p_va_log) * duan - 1)
  
  cat(sprintf("  Fold %d completado\n", f))
}

M <- cbind(lgb_tw12 = oof_lgb_tw12, lgb_tw14 = oof_lgb_tw14,
           xgb_tw13 = oof_xgb_tw13, xgb_l2 = oof_xgb_l2, glmnet = oof_glmnet)

cat("\n=== RESULTADOS 5-FOLD CV POR FAMILIA (base limpia) ===\n")
for (nm in colnames(M)) cat(sprintf("  %-10s: %.3f €\n", nm, rmse_fn(y_train, M[, nm])))

eval_w <- function(w) { w <- pmax(0, w); if (sum(w) == 0) return(1e9); rmse_fn(y_train, as.numeric(M %*% (w / sum(w)))) }
opt <- optim(rep(1/ncol(M), ncol(M)), eval_w, method = "Nelder-Mead", control = list(maxit = 5000))
w_opt <- pmax(0, opt$par) / sum(pmax(0, opt$par)); names(w_opt) <- colnames(M)

cat("\nPesos óptimos multi-familia:\n"); print(round(w_opt, 4))
cat(sprintf("RMSE CV Ensamble Multi-Familia: %.3f € (vs. 154.397 € de v1)\n", opt$value))


# PARTE 2

# 1. Nuevas features de economías de escala (validadas por tabla MIEMV) + matriz con interacciones
df_plus <- train_feat %>%
  select(all_of(feats_solo_v1)) %>%
  mutate(
    log_np          = log1p(NPERNOC),
    inv_viaj        = 1 / viajeros_equiv,
    np_pago_por_viaj = noches_aloj_pago / viajeros_equiv
  )

cat_plus <- names(df_plus)[sapply(df_plus, is.factor)]
X_lgb_plus <- df_plus %>%
  mutate(across(all_of(cat_plus), ~ as.integer(.x) - 1L)) %>%
  as.matrix()

X_inter <- sparse.model.matrix(
  ~ . +
    log_np:(ALOJ_CATEGORIA + PAISDEST + TRANS_CATEGORIA + es_aloj_pago +
              PAQUETE + alcance_viaje + GASTO_PAQ + GASTO_ALOJA + GASTO_ACT) +
    NPERNOC:(ALOJ_CATEGORIA + es_aloj_pago + PAISDEST + PAQUETE) +
    inv_viaj:(ALOJ_CATEGORIA + TRANS_CATEGORIA) - 1,
  data = df_plus
)
cat(sprintf("Matriz con interacciones: %d filas x %d cols\n", nrow(X_inter), ncol(X_inter)))

oof_glm_log  <- numeric(nrow(df_plus))
oof_glm_sqrt <- numeric(nrow(df_plus))
oof_lgb_fino <- numeric(nrow(df_plus))
oof_lgb_sqrt <- numeric(nrow(df_plus))
oof_xgb_int  <- numeric(nrow(df_plus))

usa_evals <- "evals" %in% names(formals(xgb.train))

for (f in 1:5) {
  idx_tr <- which(folds_orig != f)
  idx_va <- which(folds_orig == f)
  
  # A) ElasticNet (alpha=0.15) con interacciones en escala log1p + Duan
  set.seed(2026 + f)
  y_log <- log1p(y_train[idx_tr])
  mg_l  <- cv.glmnet(X_inter[idx_tr, ], y_log, alpha = 0.15, nfolds = 5)
  duan  <- mean(exp(y_log - as.numeric(predict(mg_l, X_inter[idx_tr, ], s = "lambda.min"))))
  oof_glm_log[idx_va] <- pmax(1, exp(as.numeric(predict(mg_l, X_inter[idx_va, ], s = "lambda.min"))) * duan - 1)
  
  # B) ElasticNet (alpha=0.15) con interacciones en escala sqrt(y) + corrección varianza (E[z^2] = mu^2 + var)
  set.seed(3026 + f)
  y_sq <- sqrt(y_train[idx_tr])
  mg_s <- cv.glmnet(X_inter[idx_tr, ], y_sq, alpha = 0.15, nfolds = 5)
  var_s <- mean((y_sq - as.numeric(predict(mg_s, X_inter[idx_tr, ], s = "lambda.min")))^2)
  p_va_s <- pmax(0, as.numeric(predict(mg_s, X_inter[idx_va, ], s = "lambda.min")))
  oof_glm_sqrt[idx_va] <- pmax(1, p_va_s^2 + var_s)
  
  # C) LightGBM Tweedie 1.3 más fino para cola alta (min_data_in_leaf = 10)
  dtr_l <- lgb.Dataset(X_lgb_plus[idx_tr, ], label = y_train[idx_tr], categorical_feature = cat_plus)
  dva_l <- lgb.Dataset.create.valid(dtr_l, X_lgb_plus[idx_va, ], label = y_train[idx_va])
  mod_fino <- lgb.train(
    params = list(objective = "tweedie", tweedie_variance_power = 1.3, metric = "rmse",
                  learning_rate = 0.025, num_leaves = 45, min_data_in_leaf = 10,
                  lambda_l2 = 2.0, feature_fraction = 0.75, bagging_fraction = 0.8,
                  bagging_freq = 1, force_col_wise = TRUE, num_threads = 4L,
                  seed = 4026 + f, verbose = -1),
    data = dtr_l, nrounds = 3000, valids = list(v = dva_l),
    early_stopping_rounds = 100, verbose = -1
  )
  oof_lgb_fino[idx_va] <- predict(mod_fino, X_lgb_plus[idx_va, ])
  
  # D) LightGBM sobre sqrt(y)
  dtr_s <- lgb.Dataset(X_lgb_plus[idx_tr, ], label = y_sq, categorical_feature = cat_plus)
  dva_s <- lgb.Dataset.create.valid(dtr_s, X_lgb_plus[idx_va, ], label = sqrt(y_train[idx_va]))
  mod_sq <- lgb.train(
    params = list(objective = "regression", metric = "rmse",
                  learning_rate = 0.025, num_leaves = 31, min_data_in_leaf = 18,
                  lambda_l2 = 1.5, feature_fraction = 0.8, bagging_fraction = 0.8,
                  bagging_freq = 1, force_col_wise = TRUE, num_threads = 4L,
                  seed = 5026 + f, verbose = -1),
    data = dtr_s, nrounds = 3000, valids = list(v = dva_s),
    early_stopping_rounds = 100, verbose = -1
  )
  p_tr_sq <- predict(mod_sq, X_lgb_plus[idx_tr, ])
  var_l_s <- mean((y_sq - p_tr_sq)^2)
  oof_lgb_sqrt[idx_va] <- pmax(1, pmax(0, predict(mod_sq, X_lgb_plus[idx_va, ]))^2 + var_l_s)
  
  # E) XGBoost Tweedie 1.3 sobre X_inter (con interacciones y economías de escala)
  dtr_x <- xgb.DMatrix(X_inter[idx_tr, ], label = y_train[idx_tr])
  dva_x <- xgb.DMatrix(X_inter[idx_va, ], label = y_train[idx_va])
  par_x <- list(objective = "reg:tweedie", tweedie_variance_power = 1.3, eval_metric = "rmse",
                eta = 0.025, max_depth = 5, min_child_weight = 10, subsample = 0.8,
                colsample_bytree = 0.65, reg_alpha = 0.5, reg_lambda = 2.5, nthread = 4L)
  set.seed(6026 + f)
  mod_x <- if (usa_evals) {
    xgb.train(par_x, dtr_x, nrounds = 2500, evals = list(val = dva_x), early_stopping_rounds = 80, verbose = 0)
  } else {
    xgb.train(par_x, dtr_x, nrounds = 2500, watchlist = list(val = dva_x), early_stopping_rounds = 80, verbose = 0)
  }
  oof_xgb_int[idx_va] <- predict(mod_x, dva_x)
  
  cat(sprintf("  Fold %d listo\n", f))
}

# Combinar con los modelos ya calculados en M
M2 <- cbind(
  M[, c("lgb_tw14", "xgb_tw13", "xgb_l2")],
  glm_log  = oof_glm_log,
  glm_sqrt = oof_glm_sqrt,
  lgb_fino = oof_lgb_fino,
  lgb_sqrt = oof_lgb_sqrt,
  xgb_int  = oof_xgb_int
)

cat("\n=== RESULTADOS INDIVIDUALES (5-FOLD CV, mismos folds) ===\n")
for (nm in colnames(M2)) cat(sprintf("  %-10s: %.3f €\n", nm, rmse_fn(y_train, M2[, nm])))

eval_w2 <- function(w) { w <- pmax(0, w); if (sum(w) == 0) return(1e9); rmse_fn(y_train, as.numeric(M2 %*% (w / sum(w)))) }
set.seed(2026)
cand <- matrix(rexp(8000 * ncol(M2)), ncol = ncol(M2)); cand <- cand / rowSums(cand)
w0 <- cand[which.min(apply(cand, 1, eval_w2)), ]
opt2 <- optim(w0, eval_w2, method = "Nelder-Mead", control = list(maxit = 10000, reltol = 1e-10))
w2 <- pmax(0, opt2$par) / sum(pmax(0, opt2$par)); names(w2) <- colnames(M2)
oof_ens2 <- as.numeric(M2 %*% w2)

cat("\nPesos óptimos M2:\n"); print(round(w2, 4))
cat(sprintf("RMSE CV Ensamble M2: %.3f € (antes 152.300 € | v1: 154.397 €)\n", opt2$value))

# Diagnóstico: ¿en qué tramo de gasto se concentra el MSE y el sesgo?
cat("\n=== DESGLOSE DE ERROR Y SESGO POR TRAMO DE GASTO ===\n")
tibble(y = y_train, pred = oof_ens2) %>%
  mutate(tramo = cut(y, breaks = c(-Inf, 200, 500, 1000, 2000, Inf),
                     labels = c("<=200", "200-500", "500-1000", "1000-2000", ">2000"))) %>%
  group_by(tramo) %>%
  summarise(
    n = n(),
    sesgo_medio = round(mean(pred - y), 1),
    rmse_tramo  = round(sqrt(mean((y - pred)^2)), 1),
    pct_mse_tot = round(100 * sum((y - pred)^2) / sum((y_train - oof_ens2)^2), 1),
    .groups = "drop"
  ) %>% print()

# PARTE 3

sub_v1 <- read.csv("submissions/submission_lgb_ensamble.csv")
sub_v2 <- read.csv("submissions/submission_lgb_ensamble_v2.csv")
sub_v3 <- read.csv("submissions/submission_ensamble_v3.csv")

comp <- test_feat %>%
  select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, PAQUETE, GASTO_ALOJA) %>%
  mutate(
    v1       = sub_v1$GASTOFI_TOTAL,
    v2       = sub_v2$GASTOFI_TOTAL,
    v3       = sub_v3$GASTOFI_TOTAL,
    lgb_tw13 = round(M_test[, "lgb_tw13"], 1),
    xgb_sqrt = round(M_test[, "xgb_sqrt"], 1),
    glm_sqrt = round(M_test[, "glm_sqrt"], 1),
    d31      = round(v3 - v1, 1),
    d21      = round(v2 - v1, 1)
  )

# 1. ¿v2 y v3 se mueven en la MISMA dirección respecto a v1?
cat(sprintf("Correlación entre (v2 - v1) y (v3 - v1): %.4f\n", cor(comp$d21, comp$d31)))

# 2. Sesgo de v2 y v3 frente a v1 en la cola alta de TEST (según v1)
cat("\n=== DIFERENCIA MEDIA (v3 - v1) Y (v2 - v1) POR TRAMO DE v1 EN TEST ===\n")
comp %>%
  mutate(tramo_v1 = cut(v1, c(-Inf, 300, 800, 1500, 2500, Inf),
                        labels = c("<=300", "300-800", "800-1500", "1500-2500", ">2500"))) %>%
  group_by(tramo_v1) %>%
  summarise(
    n = n(),
    diff_v3_v1 = round(mean(d31), 1),
    diff_v2_v1 = round(mean(d21), 1),
    diff_lgb   = round(mean(lgb_tw13 - v1), 1),
    diff_xgb   = round(mean(xgb_sqrt - v1), 1),
    diff_glm   = round(mean(glm_sqrt - v1), 1),
    .groups = "drop"
  ) %>% print()

# 3. Top 15 filas de TEST donde más discrepa v3 de v1 (viendo cada submodelo)
cat("\n=== TOP 15 FILAS DE TEST CON MAYOR |v3 - v1| ===\n")
comp %>%
  arrange(desc(abs(d31))) %>%
  select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, v1, v3, d31, lgb_tw13, xgb_sqrt, glm_sqrt) %>%
  head(15) %>%
  print(width = 160)

# 4. Rendimiento de cada modelo en OOF: Global vs. Cola Alta (y > 1500) + por fold
cat("\n=== RMSE OOF DE CADA MODELO: GLOBAL vs. COLA ALTA (y > 1500 €) ===\n")
idx_hi <- which(y_train > 1500)
for (nm in colnames(M_oof)) {
  cat(sprintf("  %-10s | Global: %.2f € | Cola >1500: %.2f € (sesgo: %+.1f €)\n",
              nm,
              rmse_fn(y_train, M_oof[, nm]),
              rmse_fn(y_train[idx_hi], M_oof[idx_hi, nm]),
              mean(M_oof[idx_hi, nm] - y_train[idx_hi])))
}

# 5. Revisar qué fold disparó el SD = 20.93 € y por qué Nested-OOF subió +0.911 €
cat("\n=== RMSE POR FOLD EN v3 (y qué modelo ganó en los folds duros) ===\n")
tibble(
  fold = 1:K_FOLDS,
  ens  = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], oof_ensamble[folds == f]), 1)),
  lgb  = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], M_oof[folds == f, "lgb_tw13"]), 1)),
  xgb  = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], M_oof[folds == f, "xgb_sqrt"]), 1)),
  glm  = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], M_oof[folds == f, "glm_sqrt"]), 1)),
  max_y = sapply(1:K_FOLDS, function(f) round(max(y_train[folds == f]), 0))
) %>% print()

# PARTE 4

# 1. ¿Cuánto saca el ensamble SOLO ÁRBOLES (sin glm_sqrt) en CV y Nested-OOF?
cols_tree <- c("lgb_tw13", "lgb_tw15", "lgb_sqrt", "xgb_sqrt")
M_oof_t   <- M_oof[, cols_tree]
M_test_t  <- M_test[, cols_tree]

w_tree     <- opt_pesos(M_oof_t, y_train, seed = 2026)
oof_tree   <- as.numeric(M_oof_t %*% w_tree)
pred_tree  <- as.numeric(M_test_t %*% w_tree)

oof_tree_nested <- numeric(length(y_train))
pesos_por_fold_v3 <- matrix(0, nrow = K_FOLDS, ncol = ncol(M_oof), dimnames = list(paste0("F", 1:K_FOLDS), colnames(M_oof)))
for (f in 1:K_FOLDS) {
  wt <- opt_pesos(M_oof_t[folds != f, ], y_train[folds != f], seed = 9000 + f)
  oof_tree_nested[folds == f] <- as.numeric(M_oof_t[folds == f, ] %*% wt)
  pesos_por_fold_v3[f, ] <- opt_pesos(M_oof[folds != f, ], y_train[folds != f], seed = 9000 + f)
}

cat("=== SOLO ÁRBOLES (sin glm_sqrt) ===\n")
print(round(w_tree, 4))
cat(sprintf("RMSE CV: %.3f € | Nested-OOF: %.3f € (diff: %+.3f €)\n",
            rmse_fn(y_train, oof_tree), rmse_fn(y_train, oof_tree_nested),
            rmse_fn(y_train, oof_tree_nested) - rmse_fn(y_train, oof_tree)))

cat("\n=== POR QUÉ NESTED-OOF SUBIÓ +0.911 € EN v3 (pesos por fold) ===\n")
print(round(pesos_por_fold_v3, 3))

# 2. Diferencia de SOLO ÁRBOLES vs v1 por tramo de v1 en TEST
cat("\n=== SOLO ÁRBOLES vs v1 POR TRAMO EN TEST ===\n")
comp %>%
  mutate(tree = pred_tree, d_tree_v1 = tree - v1,
         tramo_v1 = cut(v1, c(-Inf, 300, 800, 1500, 2500, Inf),
                        labels = c("<=300", "300-800", "800-1500", "1500-2500", ">2500"))) %>%
  group_by(tramo_v1) %>%
  summarise(n = n(), diff_tree_v1 = round(mean(d_tree_v1), 1),
            rmsd_tree_v1 = round(sqrt(mean(d_tree_v1^2)), 1), .groups = "drop") %>%
  print()

# 3. Radiografía de los peores errores de Fold 10 (189 €) y Fold 2 (170 €)
cat("\n=== TOP 12 ERRORES EN FOLD 10 Y FOLD 2 (¿qué tienen en común?) ===\n")
train_feat %>%
  mutate(fold = folds, pred = round(oof_ensamble, 1), err = round(GASTOFI_TOTAL - oof_ensamble, 1)) %>%
  filter(fold %in% c(2, 10)) %>%
  arrange(desc(abs(err))) %>%
  select(fold, ID, GASTOFI_TOTAL, pred, err, NPERNOC, PAISDEST, ALOJ_CATEGORIA,
         TRANS_CATEGORIA, PAQUETE, GASTO_BIENDUR, MIEMV, INGR_HOG) %>%
  head(12) %>%
  print(width = 160)

# 4. Perfil exacto de los 4 viajes más polémicos de TEST
cat("\n=== PERFIL DE LOS 4 VIAJES POLÉMICOS EN TEST ===\n")
test_feat %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_006481", "VIAJE_007187")) %>%
  select(ID, NPERNOC, PAISDEST, CCAADEST, ALOJ_CATEGORIA, TRANS_CATEGORIA,
         PAQUETE, GASTO_PAQ, GASTO_ALOJA, GASTO_BIENDUR, MIEMV, INGR_HOG, MOTIV) %>%
  print(width = 160)




# 1. ¿Economías de escala por MIEMV según tipo de alojamiento / paquete?
cat("=== GASTO MEDIO POR NOCHE SEGÚN MIEMV Y RÉGIMEN (ALQUILER vs HOTEL/PAQUETE) ===\n")
train_feat %>%
  mutate(
    grupo_aloj = case_when(
      PAQUETE == "Sí" ~ "Paquete",
      grepl("^Hotel_", ALOJ_CATEGORIA) ~ "Hotel_sin_paq",
      grepl("alquiler", ALOJAPRIN, ignore.case = TRUE) ~ "Vivienda_Alquiler",
      TRUE ~ "Otros"
    ),
    miemv_tramo = cut(MIEMV, c(0, 1, 2, 3, Inf), labels = c("1", "2", "3", "4+"))
  ) %>%
  group_by(grupo_aloj, miemv_tramo) %>%
  summarise(n = n(), gasto_med = round(mean(GASTOFI_TOTAL), 0),
            eur_noche = round(mean(GASTOFI_TOTAL / NPERNOC), 1), .groups = "drop") %>%
  print(n = 20)

# 2. Efecto de GASTO_BIENDUR == "Sí" en TRAIN y en TEST (v1 vs v3 vs solo árboles)
cat("\n=== GASTO_BIENDUR == 'Sí' EN TRAIN (media y error OOF) ===\n")
train_feat %>%
  mutate(pred = oof_tree, err = GASTOFI_TOTAL - oof_tree) %>%
  group_by(GASTO_BIENDUR) %>%
  summarise(n = n(), media_real = round(mean(GASTOFI_TOTAL), 1),
            media_pred = round(mean(pred), 1), sesgo = round(mean(pred - GASTOFI_TOTAL), 1),
            rmse = round(sqrt(mean(err^2)), 1), .groups = "drop") %>%
  print()

cat("\nFilas con GASTO_BIENDUR == 'Sí' en TEST (comparando v1, v3 y solo árboles):\n")
comp %>%
  mutate(tree = round(pred_tree, 1), biendur = test_feat$GASTO_BIENDUR) %>%
  filter(biendur == "Sí") %>%
  select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, v1, v3, tree, lgb_tw13, xgb_sqrt) %>%
  arrange(desc(v1)) %>%
  print(n = 20, width = 160)

# 3. Los 4 viajes polémicos en SOLO ÁRBOLES vs v1
cat("\n=== LOS 4 VIAJES POLÉMICOS: v1 vs v3 vs SOLO ÁRBOLES ===\n")
comp %>%
  mutate(tree = round(pred_tree, 1)) %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_006481", "VIAJE_007187")) %>%
  select(ID, NPERNOC, PAISDEST, v1, v3, tree, lgb_tw13, xgb_sqrt, glm_sqrt) %>%
  print(width = 160)
