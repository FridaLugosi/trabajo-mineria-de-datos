# ==============================================================================
# debug_raw_eda.R — Auditoría sobre datos RAW y sanity check de 01_limpieza.R
# ==============================================================================

source("scripts/00_setup.R")

na_strings <- c("", "NA", " ", "N/A")
tr_raw <- read_csv("data/raw/train.csv", na = na_strings, show_col_types = FALSE)
te_raw <- read_csv("data/raw/test.csv",  na = na_strings, show_col_types = FALSE)

cols_comunes <- intersect(names(tr_raw), names(te_raw))

# ------------------------------------------------------------------------------
# 1. Inventario de columnas, tipos y constantes (train vs. test)
# ------------------------------------------------------------------------------
cat("\n=== 1. DIMENSIONES Y COLUMNAS ===\n")
cat(sprintf("Train raw: %d x %d | Test raw: %d x %d\n",
            nrow(tr_raw), ncol(tr_raw), nrow(te_raw), ncol(te_raw)))
cat("Solo en train:", setdiff(names(tr_raw), names(te_raw)), "\n")
cat("Solo en test: ", setdiff(names(te_raw), names(tr_raw)), "\n")

cat("\nLista completa de columnas (para revisar mediadores/colliders/leaks):\n")
print(names(tr_raw))

# Verificar si algún tipo difiere entre train y test
tipos_diff <- map_dfr(cols_comunes, ~ tibble(
  col = .x,
  tipo_tr = paste(class(tr_raw[[.x]]), collapse = "/"),
  tipo_te = paste(class(te_raw[[.x]]), collapse = "/")
)) %>% filter(tipo_tr != tipo_te)

cat("\nColumnas con distinto tipo entre train y test:\n")
print(tipos_diff)

# Verificar ANYO, MES y cualquier columna constante o casi constante
cat("\nChequeo de columnas con <= 2 valores únicos (en train o test):\n")
map_dfr(cols_comunes, ~ tibble(
  col   = .x,
  nu_tr = n_distinct(tr_raw[[.x]], na.rm = TRUE),
  nu_te = n_distinct(te_raw[[.x]], na.rm = TRUE),
  ej_tr = paste(head(unique(na.omit(tr_raw[[.x]])), 2), collapse = " | "),
  ej_te = paste(head(unique(na.omit(te_raw[[.x]])), 2), collapse = " | ")
)) %>% filter(nu_tr <= 2 | nu_te <= 2) %>% print(n = 50)

# ------------------------------------------------------------------------------
# 2. Auditoría de NAs: train vs. test y valores sospechosos
# ------------------------------------------------------------------------------
cat("\n=== 2. COMPARATIVA DE NAs (TRAIN vs. TEST) ===\n")
na_comp <- map_dfr(cols_comunes, ~ tibble(
  col    = .x,
  na_tr  = round(100 * mean(is.na(tr_raw[[.x]])), 2),
  na_te  = round(100 * mean(is.na(te_raw[[.x]])), 2),
  diff   = round(na_te - na_tr, 2)
)) %>%
  filter(na_tr > 0 | na_te > 0) %>%
  arrange(desc(abs(diff)), desc(na_tr))

print(na_comp, n = 60)

# Buscar textos tipo "No sabe", "No contesta", "NS", etc. en categóricas
cat("\nCategorías de no-respuesta ocultas en texto (train):\n")
map_dfr(cols_comunes[sapply(tr_raw[cols_comunes], is.character)], function(v) {
  vals <- unique(na.omit(tr_raw[[v]]))
  hits <- vals[grepl("no sabe|no contesta|desconoc|ns/nc|otros|no aplica|^\\.$", vals, ignore.case = TRUE)]
  if (length(hits) == 0) return(NULL)
  tibble(col = v, coincidencias = paste(hits, collapse = " ; "))
}) %>% print(n = 50)

# ------------------------------------------------------------------------------
# 3. Distribución numérica y niveles categóricos no vistos en test
# ------------------------------------------------------------------------------
cat("\n=== 3. NUMÉRICAS: TRAIN vs. TEST ===\n")
num_cols <- cols_comunes[sapply(tr_raw[cols_comunes], is.numeric)]
map_dfr(num_cols, ~ tibble(
  col      = .x,
  min_tr   = min(tr_raw[[.x]], na.rm = TRUE),
  min_te   = min(te_raw[[.x]], na.rm = TRUE),
  mean_tr  = round(mean(tr_raw[[.x]], na.rm = TRUE), 2),
  mean_te  = round(mean(te_raw[[.x]], na.rm = TRUE), 2),
  p95_tr   = quantile(tr_raw[[.x]], 0.95, na.rm = TRUE),
  p95_te   = quantile(te_raw[[.x]], 0.95, na.rm = TRUE),
  max_tr   = max(tr_raw[[.x]], na.rm = TRUE),
  max_te   = max(te_raw[[.x]], na.rm = TRUE)
)) %>% print(n = 30)

cat("\nNiveles categóricos presentes en TEST pero NUNCA vistos en TRAIN:\n")
char_cols <- setdiff(cols_comunes[sapply(tr_raw[cols_comunes], is.character)], "ID")
unseen <- map_dfr(char_cols, function(v) {
  diff_lvls <- setdiff(unique(na.omit(te_raw[[v]])), unique(na.omit(tr_raw[[v]])))
  if (length(diff_lvls) == 0) return(NULL)
  tibble(col = v, n_filas_test = sum(te_raw[[v]] %in% diff_lvls),
         niveles_nuevos = paste(diff_lvls, collapse = " | "))
})
print(unseen, n = 40)

# ------------------------------------------------------------------------------
# 4. Sanity check de las reglas de 01_limpieza.R sobre datos RAW
# ------------------------------------------------------------------------------
cat("\n=== 4. SANITY CHECK DE REGLAS EN 01_limpieza.R ===\n")
raw_all <- bind_rows(
  tr_raw %>% mutate(df_type = "train"),
  te_raw %>% mutate(df_type = "test")
)

cat("\nA) NAs de SITPROF según RELAECON y EDAD < 15:\n")
raw_all %>%
  filter(is.na(SITPROF)) %>%
  mutate(menor15 = EDAD < 15) %>%
  count(RELAECON, menor15, sort = TRUE) %>%
  print()

cat("\nB) NAs de GASTO_PAQ según PAQUETE y TIPOVIAJ:\n")
raw_all %>%
  filter(is.na(GASTO_PAQ)) %>%
  count(PAQUETE, TIPOVIAJ, sort = TRUE) %>%
  print()

cat("\nC) NAs de ANT_ALOJA / RESERV_ALOJA que NO quedan cubiertos como 'No aplica':\n")
aloj_no_merc <- c(
  "Vivienda en propiedad",
  "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
  "Viviendas de uso compartido (multipropiedad)",
  "Otros alojamientos no de mercado",
  "Viviendas intercambiadas"
)
raw_all %>%
  filter(is.na(ANT_ALOJA), NPERNOC > 0,
         is.na(PAQ_ALOJA) | PAQ_ALOJA != "Sí",
         !(ALOJAPRIN %in% aloj_no_merc)) %>%
  count(ALOJAPRIN, PAQUETE, GASTO_ALOJA, sort = TRUE) %>%
  print(n = 20)

cat("\nD) Coincidencia de NAs entre PAGO_ALOJA, GASTO_ALOJA y TIPOVIAJ:\n")
raw_all %>%
  filter(is.na(PAGO_ALOJA)) %>%
  count(TIPOVIAJ, GASTO_ALOJA, sort = TRUE) %>%
  print(n = 20)

cat("\nE) GASTOFI_TOTAL medio cuando GRADO_SATISF es NA vs. no NA (solo train):\n")
tr_raw %>%
  mutate(satisf_na = is.na(GRADO_SATISF)) %>%
  group_by(satisf_na) %>%
  summarise(n = n(), media_gasto = round(mean(GASTOFI_TOTAL), 1),
            mediana_gasto = round(median(GASTOFI_TOTAL), 1), .groups = "drop") %>%
  print()

# ------------------------------------------------------------------------------
# 5. Duplicados y posibles clusters de hogar/persona (train vs. test)
# ------------------------------------------------------------------------------
cat("\n=== 5. DUPLICADOS Y CLUSTERS DEMOGRÁFICOS ===\n")
feats_no_id <- setdiff(cols_comunes, "ID")
cat("Filas idénticas (sin ID) en train:", sum(duplicated(tr_raw[feats_no_id])), "\n")
cat("Filas idénticas (sin ID) en test: ", sum(duplicated(te_raw[feats_no_id])), "\n")

demo_cols <- intersect(
  c("CCAA_RESIDENCIA", "PROV_RESIDENCIA", "EDAD", "SEXO", "MIEMH", "INGR_HOG", "NIVELEST", "RELAECON", "SITPROF"),
  cols_comunes
)
if (length(demo_cols) >= 4) {
  perfiles_tr <- tr_raw %>% select(all_of(demo_cols)) %>% distinct() %>% nrow()
  perfiles_te <- te_raw %>% select(all_of(demo_cols)) %>% distinct() %>% nrow()
  solape      <- inner_join(
    tr_raw %>% select(all_of(demo_cols)) %>% distinct(),
    te_raw %>% select(all_of(demo_cols)) %>% distinct(),
    by = demo_cols
  ) %>% nrow()
  cat(sprintf("Perfiles demográficos únicos (%s): train=%d/%d | test=%d/%d | solape train-test=%d\n",
              paste(demo_cols, collapse = ","), perfiles_tr, nrow(tr_raw), perfiles_te, nrow(te_raw), solape))
}

# ------------------------------------------------------------------------------
# 6. Adversarial Validation rápida (¿puede LightGBM distinguir train de test?)
# ------------------------------------------------------------------------------
cat("\n=== 6. ADVERSARIAL VALIDATION (TRAIN vs. TEST) ===\n")
adv_cols <- setdiff(cols_comunes, "ID")
adv_df <- bind_rows(
  tr_raw %>% select(all_of(adv_cols)) %>% mutate(is_test = 0L),
  te_raw %>% select(all_of(adv_cols)) %>% mutate(is_test = 1L)
) %>%
  mutate(across(where(is.character), ~ as.integer(as.factor(replace_na(.x, "__NA__"))) - 1L))

X_adv <- as.matrix(adv_df %>% select(-is_test))
y_adv <- adv_df$is_test
cat_adv <- adv_cols[sapply(tr_raw[adv_cols], is.character)]

set.seed(2026)
idx_val <- sample(seq_len(nrow(X_adv)), size = round(0.2 * nrow(X_adv)))
dtr_adv <- lgb.Dataset(X_adv[-idx_val, ], label = y_adv[-idx_val], categorical_feature = cat_adv)
dva_adv <- lgb.Dataset.create.valid(dtr_adv, X_adv[idx_val, ], label = y_adv[idx_val])

mod_adv <- lgb.train(
  params = list(objective = "binary", metric = "auc", learning_rate = 0.05,
                num_leaves = 15, min_data_in_leaf = 30, verbose = -1, seed = 2026),
  data = dtr_adv, nrounds = 500, valids = list(val = dva_adv),
  early_stopping_rounds = 30, verbose = -1
)

preds_adv <- predict(mod_adv, X_adv[idx_val, ])
y_val_adv <- y_adv[idx_val]
r <- rank(preds_adv)
n1 <- as.numeric(sum(y_val_adv == 1)); n0 <- as.numeric(sum(y_val_adv == 0))
auc_adv <- (sum(r[y_val_adv == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)

cat(sprintf("AUC Adversarial Validation: %.4f (0.50 = split aleatorio; >0.60 = shift real)\n", auc_adv))
cat("Top 10 variables que más distinguen train de test:\n")
print(head(lgb.importance(mod_adv), 10))



# 15/12/26

# 1. Duplicados exactos dentro de TRAIN: ¿tienen el MISMO GASTOFI_TOTAL o distinto?
dups_tr <- tr_raw %>%
  group_by(across(all_of(feats_no_id))) %>%
  summarise(
    n_copias = n(),
    sd_gasto = sd(GASTOFI_TOTAL),
    rango_gasto = max(GASTOFI_TOTAL) - min(GASTOFI_TOTAL),
    .groups = "drop"
  ) %>%
  filter(n_copias > 1)

cat("=== DUPLICADOS EN TRAIN ===\n")
cat("Grupos con features idénticas:", nrow(dups_tr),
    "| Filas totales en esos grupos:", sum(dups_tr$n_copias), "\n")
cat("Grupos con GASTOFI_TOTAL EXACTAMENTE igual (rango == 0):", sum(dups_tr$rango_gasto == 0), "\n")
print(summary(dups_tr$rango_gasto))

# 2. ¿Cuántas filas de TEST coinciden exactamente en las 92 features con alguna fila de TRAIN?
matches_tr_te <- semi_join(te_raw, tr_raw, by = feats_no_id)
cat("\nFilas de TEST con copia EXACTA (92 features) en TRAIN:", nrow(matches_tr_te), "\n")

# 3. ¿Qué son exactamente las 159 filas con aloj_grat == FALSE y GASTO_ALOJA == "No" (1534 €)?
cat("\n=== DESGLOSE: ALOJ DE PAGO CON GASTO_ALOJA == 'No' ===\n")
tr_raw %>%
  filter(!(ALOJAPRIN %in% aloj_gratuitos), GASTO_ALOJA == "No") %>%
  count(PAQUETE, PAQ_ALOJA, GASTO_PAQ, PAGO_ALOJA, sort = TRUE) %>%
  print()

# 4. ¿Cuánto varía el RMSE en muestras aleatorias del tamaño del Public LB (754 filas)?
# (Si todavía tienes `oof_ensamble` y `y_train` en memoria)
if (exists("oof_ensamble") && exists("y_train")) {
  set.seed(2026)
  rmses_754 <- replicate(1000, {
    idx <- sample(seq_along(y_train), 754)
    sqrt(mean((y_train[idx] - oof_ensamble[idx])^2))
  })
  cat("\nDistribución RMSE en muestras de 754 filas (tamaño Public LB 50%):\n")
  print(round(quantile(rmses_754, c(0.05, 0.25, 0.50, 0.75, 0.95, 0.99)), 2))
}

# CREAR ALOJ_GRATUITOS

# 1. ¿Qué tipo de viajes son los 683 duplicados de TRAIN y los 179 que coinciden en TEST?
cat("=== PERFIL DE LOS DUPLICADOS EXACTOS ===\n")
dups_detalle <- tr_raw %>%
  group_by(across(all_of(feats_no_id))) %>%
  filter(n() > 1) %>%
  ungroup()

cat("Resumen de GASTOFI_TOTAL en duplicados vs. resto de TRAIN:\n")
tr_raw %>%
  mutate(es_dup = duplicated(tr_raw[feats_no_id]) | duplicated(tr_raw[feats_no_id], fromLast = TRUE)) %>%
  group_by(es_dup) %>%
  summarise(
    n = n(),
    media = round(mean(GASTOFI_TOTAL), 1),
    mediana = round(median(GASTOFI_TOTAL), 1),
    p95 = round(quantile(GASTOFI_TOTAL, 0.95), 1),
    max = round(max(GASTOFI_TOTAL), 1),
    .groups = "drop"
  ) %>% print()

cat("\nTop combinaciones TIPOVIAJ + ALOJAPRIN en las 179 filas de TEST con copia en TRAIN:\n")
matches_tr_te %>%
  count(TIPOVIAJ, ALOJAPRIN, sort = TRUE) %>%
  head(10) %>%
  print()

# 2. El único grupo duplicado en TRAIN con gasto distinto (rango 31.18 €)
cat("\nÚnico grupo duplicado con gasto diferente:\n")
tr_raw %>%
  group_by(across(all_of(feats_no_id))) %>%
  filter(n() > 1, max(GASTOFI_TOTAL) - min(GASTOFI_TOTAL) > 0) %>%
  ungroup() %>%
  select(ID, GASTOFI_TOTAL, NPERNOC, TIPOVIAJ, ALOJAPRIN, CCAADEST) %>%
  print()

# 3. Bloque 3 corregido: desglose de las 159 filas con aloj de pago y GASTO_ALOJA == "No" (1534 €)
aloj_gratuitos <- c(
  "Vivienda en propiedad",
  "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
  "Viviendas intercambiadas",
  "Viviendas de uso compartido (multipropiedad)",
  "Otros alojamientos no de mercado"
)

cat("\n=== DESGLOSE: ALOJ DE PAGO CON GASTO_ALOJA == 'No' (159 filas) ===\n")
tr_raw %>%
  filter(!(ALOJAPRIN %in% aloj_gratuitos), GASTO_ALOJA == "No") %>%
  count(PAQUETE, PAQ_ALOJA, GASTO_PAQ, PAGO_ALOJA, sort = TRUE) %>%
  print()

# 4. Bloque 3b: ¿qué son las 120 filas con aloj gratuito y GASTO_ALOJA == "Sí" (847 €)?
cat("\n=== DESGLOSE: ALOJ GRATUITO CON GASTO_ALOJA == 'Sí' (120 filas) ===\n")
tr_raw %>%
  filter(ALOJAPRIN %in% aloj_gratuitos, GASTO_ALOJA == "Sí") %>%
  group_by(ALOJAPRIN, BLOQUE_ETAPAS) %>%
  summarise(n = n(), media_gasto = round(mean(GASTOFI_TOTAL), 1),
            media_noches = round(mean(NPERNOC), 1), .groups = "drop") %>%
  arrange(desc(n)) %>%
  print(n = 20)


# ÚLTIMO BENCHMARK

# Diagnóstico rápido: RMSE por fold + impacto de posibles mediadores/colliders
source("scripts/00_setup.R")
train_feat <- readRDS("data/processed/train_features.rds")
folds      <- readRDS("data/processed/folds_5cv.rds")
y_train    <- train_feat$GASTOFI_TOTAL
rmse_fn    <- function(a, p) sqrt(mean((a - p)^2))

eval_lgb_tw13 <- function(df, drop_cols = character(0)) {
  feats <- setdiff(names(df), c("ID", "GASTOFI_TOTAL", drop_cols))
  cats  <- feats[sapply(df[feats], is.factor)]
  X <- df %>% select(all_of(feats)) %>%
    mutate(across(all_of(cats), ~ as.integer(.x) - 1L)) %>% as.matrix()
  oof <- numeric(nrow(X))
  fold_rmse <- numeric(5)
  for (f in 1:5) {
    idx_tr <- which(folds != f); idx_va <- which(folds == f)
    dtr <- lgb.Dataset(X[idx_tr, ], label = y_train[idx_tr], categorical_feature = cats)
    dva <- lgb.Dataset.create.valid(dtr, X[idx_va, ], label = y_train[idx_va])
    mod <- lgb.train(
      params = list(objective = "tweedie", tweedie_variance_power = 1.3, metric = "rmse",
                    learning_rate = 0.025, num_leaves = 31, min_data_in_leaf = 25,
                    feature_fraction = 0.8, bagging_fraction = 0.8, bagging_freq = 1,
                    seed = 2026 + f, verbose = -1),
      data = dtr, nrounds = 3000, valids = list(v = dva),
      early_stopping_rounds = 100, verbose = -1
    )
    oof[idx_va] <- predict(mod, X[idx_va, ])
    fold_rmse[f] <- rmse_fn(y_train[idx_va], oof[idx_va])
  }
  list(global = rmse_fn(y_train, oof), por_fold = round(fold_rmse, 2))
}

base <- eval_lgb_tw13(train_feat)
cat("Base (Tw1.3):             ", round(base$global, 3), "€ | Folds:", base$por_fold, "\n")

sin_satisf <- eval_lgb_tw13(train_feat, c("GRADO_SATISF", "GRADO_SATISF_NA", "FIDELIDAD_DEST"))
cat("Sin SATISF/FIDELIDAD:     ", round(sin_satisf$global, 3), "€ | Diff:", round(sin_satisf$global - base$global, 3), "\n")

sin_gasto <- eval_lgb_tw13(train_feat, grep("^GASTO_", names(train_feat), value = TRUE))
cat("Sin flags GASTO_*:        ", round(sin_gasto$global, 3), "€ | Diff:", round(sin_gasto$global - base$global, 3), "\n")

sin_pago <- eval_lgb_tw13(train_feat, grep("^PAGO_", names(train_feat), value = TRUE))
cat("Sin flags PAGO_*:         ", round(sin_pago$global, 3), "€ | Diff:", round(sin_pago$global - base$global, 3), "\n")


# BENCHMARK

# Comparación justa contra 154.551 € usando EXACTAMENTE folds_5cv.rds
source("scripts/00_setup.R")
train_feat <- readRDS("data/processed/train_features.rds")
folds_orig <- readRDS("data/processed/folds_5cv.rds")
y_train    <- train_feat$GASTOFI_TOTAL
rmse_fn    <- function(a, p) sqrt(mean((a - p)^2))

cols_excluir <- c("ID", "GASTOFI_TOTAL", "GRADO_SATISF", "GRADO_SATISF_ESTADO",
                  "FIDELIDAD_DEST", "INTER_ALCANCE_ALOJ", "INTER_ALCANCE_TRANS", "INTER_PAIS_ALOJ")
feats_new <- setdiff(names(train_feat), cols_excluir)

eval_tw13_orig <- function(feats, params_extra = list()) {
  cats <- feats[sapply(train_feat[feats], is.factor)]
  X <- train_feat %>% select(all_of(feats)) %>%
    mutate(across(all_of(cats), ~ as.integer(.x) - 1L)) %>% as.matrix()
  oof <- numeric(nrow(X))
  for (f in 1:5) {
    idx_tr <- which(folds_orig != f); idx_va <- which(folds_orig == f)
    p <- modifyList(list(
      objective = "tweedie", tweedie_variance_power = 1.3, metric = "rmse",
      learning_rate = 0.025, num_leaves = 31, min_data_in_leaf = 25,
      feature_fraction = 0.8, bagging_fraction = 0.8, bagging_freq = 1,
      force_col_wise = TRUE, num_threads = 4L, seed = 2026 + f, verbose = -1
    ), params_extra)
    dtr <- lgb.Dataset(X[idx_tr, ], label = y_train[idx_tr], categorical_feature = cats)
    dva <- lgb.Dataset.create.valid(dtr, X[idx_va, ], label = y_train[idx_va])
    mod <- lgb.train(p, dtr, nrounds = 3000, valids = list(v = dva),
                     early_stopping_rounds = 100, verbose = -1)
    oof[idx_va] <- predict(mod, X[idx_va, ])
  }
  rmse_fn(y_train, oof)
}

cat("Referencia anterior (sin SATISF):              154.551 €\n")
cat("A) Nuevos 01_+03_ SIN TE y params originales: ", round(eval_tw13_orig(feats_new), 3), "€\n")
cat("B) Igual que A pero SIN freq_viaje/perfil:    ",
    round(eval_tw13_orig(setdiff(feats_new, c("freq_viaje_exacto", "freq_perfil_demo", "es_viaje_repetido", "log_freq_viaje"))), 3), "€\n")
cat("C) Igual que A con params nuevos (l1/l2/cat): ",
    round(eval_tw13_orig(feats_new, list(lambda_l1 = 1, lambda_l2 = 5, cat_smooth = 15, min_data_per_group = 30, feature_fraction = 0.7)), 3), "€\n")

cat("\nPaquetes alternativos instalados -> xgboost:", requireNamespace("xgboost", quietly = TRUE),
    "| catboost:", requireNamespace("catboost", quietly = TRUE),
    "| glmnet:", requireNamespace("glmnet", quietly = TRUE), "\n")

# BENCHMARK entre CSV1 y CSV2

# 1. Comparación directa: v1 (186.60) vs. v2 (198.13) en TEST
sub_v1 <- read.csv("submissions/submission_lgb_ensamble.csv")
sub_v2 <- read.csv("submissions/submission_lgb_ensamble_v2.csv")
test_f <- readRDS("data/processed/test_features.rds")

comp <- test_f %>%
  select(ID, NPERNOC, PAISDEST, ALOJAPRIN, GASTO_ALOJA, PAQUETE, freq_viaje_exacto) %>%
  left_join(sub_v1 %>% rename(pred_v1 = GASTOFI_TOTAL), by = "ID") %>%
  left_join(sub_v2 %>% rename(pred_v2 = GASTOFI_TOTAL), by = "ID") %>%
  mutate(diff = pred_v2 - pred_v1, abs_diff = abs(diff))

cat("=== DIVERGENCIA v2 vs. v1 EN TEST ===\n")
cat(sprintf("RMSD (v2 vs v1): %.2f € | Correlación: %.4f | Sesgo medio (v2-v1): %+.2f €\n",
            sqrt(mean(comp$diff^2)), cor(comp$pred_v1, comp$pred_v2), mean(comp$diff)))

cat("\nTop 15 filas de TEST con mayor cambio entre v1 y v2:\n")
comp %>%
  arrange(desc(abs_diff)) %>%
  mutate(across(c(pred_v1, pred_v2, diff), ~ round(.x, 1))) %>%
  select(ID, NPERNOC, PAISDEST, ALOJAPRIN, GASTO_ALOJA, pred_v1, pred_v2, diff) %>%
  head(15) %>%
  print()

# 2. Aislar qué provocó el +1.31 € en CV (usando la función eval_tw13_orig ya cargada)
nuevas_v2 <- c(
  "freq_viaje_exacto", "freq_perfil_demo", "es_viaje_repetido", "log_freq_viaje",
  "ratio_viaje_hogar", "viaja_todo_hogar", "es_crucero_barco", "es_aloj_mercado",
  "aloj_pago_mixto", "aloj_en_paquete", "tipo_pago_aloj", "noches_aloj_efectivo",
  "persona_noches", "persona_noches_pago", "log_npernoc", "log_persona_noches",
  "n_comp_paq", "n_partidas_gasto", "transp_en_paq_o_emp", "paga_empresa_alguno",
  "n_acti_total", "ant_aloja_num", "ant_transp_num", "ant_paq_num",
  "aloj_sin_reserva_previa"
)

feats_solo_v1 <- setdiff(feats_new, nuevas_v2)

cat("\n=== AISLAMIENTO DE CAUSA EN FOLDS ORIGINALES (vs. 154.551 €) ===\n")
cat("1) Solo columnas de v1 (mide efecto puro de 01_limpieza v2): ",
    round(eval_tw13_orig(feats_solo_v1), 3), "€\n")
cat("2) Solo v1 + bloque freq_* (4 cols):                         ",
    round(eval_tw13_orig(c(feats_solo_v1, "freq_viaje_exacto", "freq_perfil_demo",
                           "es_viaje_repetido", "log_freq_viaje")), 3), "€\n")
cat("3) Solo v1 + bloque aloj/escala (tipo_pago + persona_noches):",
    round(eval_tw13_orig(c(feats_solo_v1, "es_aloj_mercado", "tipo_pago_aloj",
                           "noches_aloj_efectivo", "persona_noches", "persona_noches_pago")), 3), "€\n")

# 15/12/26 a las 16:01

# 1. Revisar TODAS las columnas raw (¿hay alguna señal que nunca hemos tocado?)
tr_raw <- read_csv("data/raw/train.csv", show_col_types = FALSE)
cat("=== TODAS LAS COLUMNAS RAW (", ncol(tr_raw), ") ===\n", sep = "")
print(names(tr_raw))

# 2. Análisis de RESIDUOS de v4 (res > 0 significa que el modelo SUBESTIMA el gasto real)
res_df <- train_feat %>%
  mutate(
    pred_v4 = oof_ensamble,
    res     = GASTOFI_TOTAL - pred_v4,
    abs_res = abs(res)
  )

cat("\n=== TOP 12 NUMÉRICAS CORRELACIONADAS CON EL RESIDUO (res = y - pred) ===\n")
num_c <- setdiff(names(train_feat)[sapply(train_feat, is.numeric)], "GASTOFI_TOTAL")
map_dfr(num_c, ~ tibble(
  var      = .x,
  cor_res  = round(cor(res_df[[.x]], res_df$res,     use = "complete.obs"), 4),
  cor_abs  = round(cor(res_df[[.x]], res_df$abs_res, use = "complete.obs"), 4)
)) %>%
  arrange(desc(abs(cor_res))) %>%
  head(12) %>%
  print()

cat("\n=== TOP 20 CATEGORÍAS CON MAYOR SESGO RESIDUAL (n >= 20, |sesgo| mayor) ===\n")
fac_c <- names(train_feat)[sapply(train_feat, is.factor)]
map_dfr(fac_c, function(v) {
  res_df %>%
    group_by(nivel = as.character(.data[[v]])) %>%
    summarise(
      var = v, n = n(),
      sesgo_res = round(mean(res), 1),   # positivo = subestimamos
      rmse_grp  = round(sqrt(mean(res^2)), 1),
      .groups = "drop"
    ) %>%
    filter(n >= 20)
}) %>%
  arrange(desc(abs(sesgo_res))) %>%
  head(20) %>%
  print(n = 20, width = 140)

# 3. Chequeo directo de las variables excluidas (GRADO_SATISF y FIDELIDAD_DEST) sobre residuos
cat("\n=== RESIDUO DE v4 SEGÚN GRADO_SATISF Y FIDELIDAD_DEST (Global y Cola y > 1500) ===\n")
res_df %>%
  group_by(GRADO_SATISF_ESTADO) %>%
  summarise(n = n(), sesgo_res = round(mean(res), 1), rmse = round(sqrt(mean(res^2)), 1), .groups = "drop") %>%
  print()

res_df %>%
  filter(GASTOFI_TOTAL > 1500) %>%
  group_by(FIDELIDAD_DEST) %>%
  summarise(n = n(), sesgo_res = round(mean(res), 1), rmse = round(sqrt(mean(res^2)), 1), .groups = "drop") %>%
  print()

# 4. ¿Cuánto cambia solo-LightGBM de v4 vs v1 en los viajes caros?
w_lgb <- opt_pesos_reg(M_oof[, c("lgb_tw13", "lgb_tw12", "lgb_l2", "lgb_sqrt")], y_train, pen = 1500)
oof_lgb_only <- as.numeric(M_oof[, c("lgb_tw13", "lgb_tw12", "lgb_l2", "lgb_sqrt")] %*% w_lgb)
tst_lgb_only <- as.numeric(M_test[, c("lgb_tw13", "lgb_tw12", "lgb_l2", "lgb_sqrt")] %*% w_lgb)

cat(sprintf("\nSolo LightGBM v4 | CV: %.3f € | RMSD vs v1 en TEST: %.2f €\n",
            rmse_fn(y_train, oof_lgb_only),
            sqrt(mean((tst_lgb_only - sub_v1$GASTOFI_TOTAL)^2))))

# 5. Proporción de viajes caros en TRAIN (OOF) vs TEST (según v1)
cat("\n=== PROPORCIÓN DE VIAJES EN COLA ALTA: TRAIN (OOF v4) vs TEST (v1) ===\n")
tibble(
  umbral   = c("> 1000 €", "> 1500 €", "> 2500 €", "> 3500 €"),
  pct_tr   = round(100 * sapply(c(1000, 1500, 2500, 3500), function(u) mean(oof_ensamble > u)), 2),
  pct_te   = round(100 * sapply(c(1000, 1500, 2500, 3500), function(u) mean(sub_v1$GASTOFI_TOTAL > u)), 2)
) %>% print()

# NUEVO MODELO PARA ARREGLAR UNDERFITTING

library(glmnet)

# 1. Chequeo rápido pendiente: FIDELIDAD_DEST global (sin filtrar y > 1500) + versión de xgboost
cat("=== RESIDUO GLOBAL v4 POR FIDELIDAD_DEST (todas las filas) ===\n")
res_df %>%
  group_by(FIDELIDAD_DEST) %>%
  summarise(n = n(), sesgo_res = round(mean(res), 1), rmse = round(sqrt(mean(res^2)), 1), .groups = "drop") %>%
  print()
cat("Versión xgboost:", as.character(packageVersion("xgboost")),
    "| mgcv instalado:", requireNamespace("mgcv", quietly = TRUE), "\n\n")

# 2. Matriz aditiva en EUROS (pendientes lineales en NPERNOC + efectos globales de partidas/nichos)
X_add_all <- sparse.model.matrix(
  ~ . +
    NPERNOC:(ALOJ_CATEGORIA + PAISDEST + TRANS_CATEGORIA + es_aloj_pago + PAQUETE +
               GASTO_ALOJA + GASTO_PAQ + GASTO_BAREST + GASTO_ACT + GASTO_BIENDUR +
               PAGO_ALOJA + BLOQUE_ETAPAS + alcance_viaje) +
    noches_aloj_pago:(ALOJ_CATEGORIA + PAISDEST + es_viajero_solo + INGR_HOG) +
    log_np:(ALOJ_CATEGORIA + PAISDEST + PAQUETE + GASTO_BIENDUR) +
    PAISDEST:(ALOJ_CATEGORIA + TRANS_CATEGORIA + PAQUETE + GASTO_BIENDUR) +
    ALOJ_CATEGORIA:(PAQUETE + es_viajero_solo + PAGO_ALOJA) - 1,
  data = df_all
)
X_add_tr <- X_add_all[seq_len(n_tr), , drop = FALSE]
X_add_te <- X_add_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]
cat(sprintf("Matriz aditiva Ridge (€): %d columnas\n", ncol(X_add_tr)))

# 3. Entrenamiento 10-Fold CV: Etapa 1 (Ridge OOF interno) + Etapa 2 (LGB sobre residuos)
oof_ridge    <- numeric(n_tr); tst_ridge    <- numeric(n_te)
oof_res_lgb  <- numeric(n_tr); tst_res_lgb  <- numeric(n_te)
oof_res_lgb2 <- numeric(n_tr); tst_res_lgb2 <- numeric(n_te)

t0 <- proc.time()[["elapsed"]]
for (f in 1:K_FOLDS) {
  idx_tr <- which(folds != f)
  idx_va <- which(folds == f)
  
  # Etapa 1: Ridge en euros con predicción interna OOF exacta (0 leakage hacia Etapa 2)
  set.seed(2026 + f)
  mod_r   <- cv.glmnet(X_add_tr[idx_tr, ], y_train[idx_tr], alpha = 0, nfolds = 5, keep = TRUE)
  idx_lam <- which.min(mod_r$cvm)
  
  base_tr_oof <- as.numeric(mod_r$fit.preval[, idx_lam])
  base_va     <- as.numeric(predict(mod_r, X_add_tr[idx_va, ], s = mod_r$lambda[idx_lam]))
  base_te     <- as.numeric(predict(mod_r, X_add_te,           s = mod_r$lambda[idx_lam]))
  
  oof_ridge[idx_va] <- pmax(1, base_va)
  tst_ridge         <- tst_ridge + pmax(1, base_te) / K_FOLDS
  
  # Residuos reales
  res_tr <- y_train[idx_tr] - base_tr_oof
  res_va <- y_train[idx_va] - base_va
  
  # Etapa 2A: LightGBM L2 moderado sobre residuos
  dtr1 <- lgb.Dataset(X_lgb_tr[idx_tr, ], label = res_tr, categorical_feature = cat_cols)
  dva1 <- lgb.Dataset.create.valid(dtr1, X_lgb_tr[idx_va, ], label = res_va)
  
  mod_l1 <- lgb.train(
    params = list(objective = "regression", metric = "rmse", learning_rate = 0.025,
                  num_leaves = 23, min_data_in_leaf = 20, lambda_l2 = 2.0,
                  feature_fraction = 0.8, bagging_fraction = 0.8, bagging_freq = 1,
                  force_col_wise = TRUE, num_threads = N_HILOS, seed = 2026 + f, verbose = -1),
    data = dtr1, nrounds = 3000, valids = list(v = dva1),
    early_stopping_rounds = 100, verbose = -1
  )
  oof_res_lgb[idx_va] <- pmax(1, base_va + predict(mod_l1, X_lgb_tr[idx_va, ]))
  tst_res_lgb         <- tst_res_lgb + pmax(1, base_te + predict(mod_l1, X_lgb_te)) / K_FOLDS
  
  # Etapa 2B: LightGBM con hojas más pequeñas (Dataset nuevo para evitar conflicto de pre_filter)
  dtr2 <- lgb.Dataset(X_lgb_tr[idx_tr, ], label = res_tr, categorical_feature = cat_cols)
  dva2 <- lgb.Dataset.create.valid(dtr2, X_lgb_tr[idx_va, ], label = res_va)
  
  mod_l2 <- lgb.train(
    params = list(objective = "regression", metric = "rmse", learning_rate = 0.02,
                  num_leaves = 15, min_data_in_leaf = 15, lambda_l2 = 5.0,
                  feature_fraction = 0.7, bagging_fraction = 0.8, bagging_freq = 1,
                  force_col_wise = TRUE, num_threads = N_HILOS, seed = 5026 + f, verbose = -1),
    data = dtr2, nrounds = 3000, valids = list(v = dva2),
    early_stopping_rounds = 100, verbose = -1
  )
  oof_res_lgb2[idx_va] <- pmax(1, base_va + predict(mod_l2, X_lgb_tr[idx_va, ]))
  tst_res_lgb2         <- tst_res_lgb2 + pmax(1, base_te + predict(mod_l2, X_lgb_te)) / K_FOLDS
}

cat(sprintf("\n=== RESULTADOS RESIDUAL BOOSTING (10-Fold CV, %.1f s) ===\n", proc.time()[["elapsed"]] - t0))
cat(sprintf("  Ridge_euros (solo Etapa 1): %.3f €\n", rmse_fn(y_train, oof_ridge)))
cat(sprintf("  Ridge + LGB_res (leaves23): %.3f €\n", rmse_fn(y_train, oof_res_lgb)))
cat(sprintf("  Ridge + LGB_res (leaves15): %.3f €\n", rmse_fn(y_train, oof_res_lgb2)))

# 4. ¿Desapareció el sesgo en los nichos críticos y en la cola pred > 1800?
cat("\n=== SESGO EN NICHOS CRÍTICOS: v4 vs. Ridge+LGB_res (positivo = subestimación) ===\n")
check_nichos <- tibble(
  nicho = c("pred > 1800 €", "GASTO_BIENDUR = Sí", "Hotel 5*", "Crucero",
            "ANT_PAQ > 3 meses", "Resto del mundo", "América", "PAGO_ALOJA = Empresa", "Albergue"),
  idx = list(
    which(oof_res_lgb > 1800),
    which(train_feat$GASTO_BIENDUR == "Sí"),
    which(train_feat$ALOJ_CATEGORIA == "Hotel_5 estrellas"),
    which(train_feat$ALOJ_CATEGORIA == "Crucero"),
    which(train_feat$ANT_PAQ == "Más de 3 meses"),
    which(train_feat$PAISDEST == "Resto del mundo"),
    which(train_feat$PAISDEST == "América"),
    which(train_feat$PAGO_ALOJA == "Empresa"),
    which(train_feat$ALOJ_CATEGORIA == "Albergue")
  )
) %>%
  rowwise() %>%
  mutate(
    n         = length(idx),
    sesgo_v4  = round(mean(y_train[idx] - oof_ensamble[idx]), 1),
    sesgo_res = round(mean(y_train[idx] - oof_res_lgb[idx]), 1),
    rmse_v4   = round(rmse_fn(y_train[idx], oof_ensamble[idx]), 1),
    rmse_res  = round(rmse_fn(y_train[idx], oof_res_lgb[idx]), 1)
  ) %>%
  select(-idx) %>%
  ungroup()
print(check_nichos, n = 15)

# 5. Blend con los LightGBM de v4 (SIN el XGBoost one-hot que hundía la cola)
M_sin_xgb <- cbind(M_oof[, c("lgb_tw13", "lgb_tw12", "lgb_l2", "lgb_sqrt")],
                   res_l23 = oof_res_lgb, res_l15 = oof_res_lgb2)
T_sin_xgb <- cbind(M_test[, c("lgb_tw13", "lgb_tw12", "lgb_l2", "lgb_sqrt")],
                   res_l23 = tst_res_lgb, res_l15 = tst_res_lgb2)

w_sx   <- opt_pesos_reg(M_sin_xgb, y_train, pen = 600)
oof_sx <- as.numeric(M_sin_xgb %*% w_sx)
tst_sx <- as.numeric(T_sin_xgb %*% w_sx)

oof_sx_ne <- numeric(n_tr)
for (f in 1:K_FOLDS) {
  wf <- opt_pesos_reg(M_sin_xgb[folds != f, ], y_train[folds != f], pen = 600)
  oof_sx_ne[folds == f] <- as.numeric(M_sin_xgb[folds == f, ] %*% wf)
}

cat("\n=== ENSAMBLE LGB + RESIDUAL BOOSTING (sin XGB one-hot) ===\n")
print(round(w_sx, 4))
cat(sprintf("RMSE CV (in): %.3f € | Nested-OOF: %.3f € (vs v4 Nested: 151.279 €)\n",
            rmse_fn(y_train, oof_sx), rmse_fn(y_train, oof_sx_ne)))

cat("\n=== LOS 5 VIAJES CLAVE EN TEST: v1 vs v4 vs Ridge+LGB_res vs Nuevo Blend ===\n")
test_feat %>%
  mutate(v1 = sub_v1$GASTOFI_TOTAL, v4 = round(pred_final, 1),
         ridge = round(tst_ridge, 1), res_lgb = round(tst_res_lgb, 1), blend = round(tst_sx, 1)) %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_006481", "VIAJE_006790", "VIAJE_007187")) %>%
  select(ID, NPERNOC, PAISDEST, GASTO_BIENDUR, v1, v4, ridge, res_lgb, blend) %>%
  print(width = 160)

# ==============================================================================
# A) AUTOPSIA: filas de TEST donde v2, v3 y v4 se separaron TODAS igual de v1
# ==============================================================================
sub_v1 <- read.csv("submissions/submission_lgb_ensamble.csv")
sub_v2 <- read.csv("submissions/submission_lgb_ensamble_v2.csv")
sub_v3 <- read.csv("submissions/submission_ensamble_v3.csv")
sub_v4 <- read.csv("submissions/submission_ensamble_v4.csv")

audit <- test_feat %>%
  select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, PAQUETE, GASTO_BIENDUR) %>%
  mutate(
    v1       = sub_v1$GASTOFI_TOTAL,
    v2       = sub_v2$GASTOFI_TOTAL,
    v3       = sub_v3$GASTOFI_TOTAL,
    v4       = sub_v4$GASTOFI_TOTAL,
    lgb_only = round(tst_lgb_only, 1),
    d2 = v2 - v1, d3 = v3 - v1, d4 = v4 - v1,
    mismo_signo = (sign(d2) == sign(d3)) & (sign(d3) == sign(d4)),
    shift_comun = round((d2 + d3 + d4) / 3, 1)
  )

cat("=== TOP 15 FILAS DE TEST DONDE v2, v3 Y v4 SE MOVIERON EN LA MISMA DIRECCIÓN vs v1 ===\n")
audit %>%
  filter(mismo_signo) %>%
  arrange(desc(abs(shift_comun))) %>%
  select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, v1, v4, lgb_only, shift_comun) %>%
  head(15) %>%
  print(width = 160)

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



# ------------------------------------------------------------------------------
# 1. Bloque de 7 features dirigidas contra los sesgos residuales (v6)
# ------------------------------------------------------------------------------
map_ant_solo <- function(x) {
  case_when(
    x == "En el mismo día" ~ 1L, x == "de 2 a 7 días"   ~ 2L,
    x == "de 8 a 15 días"  ~ 3L, x == "de 16 a 30 días" ~ 4L,
    x == "de 31 a 90 días" ~ 5L, x == "Más de 3 meses"  ~ 6L,
    TRUE ~ 0L
  )
}

gasto_flags <- intersect(
  c("GASTO_PAQ", "GASTO_ALOJA", "GASTO_TRANS", "GASTO_BAREST",
    "GASTO_ACT", "GASTO_BIENDUR", "GASTO_RESTO"),
  names(df_v5_all)
)
pago_cols <- intersect(c("PAGO_ALOJA", "PAGO_TRANS", "PAGO_MANUT"), names(df_v5_all))

df_v6_all <- df_v5_all %>%
  mutate(
    estrellas_num = case_when(
      ALOJAPRIN != "Hotel o apartahotel"    ~ 0,
      grepl("5", as.character(NESTR_PPAL))  ~ 5,
      grepl("4", as.character(NESTR_PPAL))  ~ 4,
      grepl("3", as.character(NESTR_PPAL))  ~ 3,
      grepl("2", as.character(NESTR_PPAL))  ~ 2,
      grepl("1", as.character(NESTR_PPAL))  ~ 1,
      TRUE                                  ~ 0
    ),
    noches_pago_x_estrellas = noches_aloj_pago * estrellas_num,
    noches_pago_x_alcance   = noches_aloj_pago * alcance_viaje,
    n_partidas_gasto        = rowSums(across(all_of(gasto_flags), ~ as.character(.x) == "Sí"), na.rm = TRUE),
    n_pagos_empresa         = rowSums(across(all_of(pago_cols),   ~ as.character(.x) == "Empresa"), na.rm = TRUE),
    ant_paq_num             = map_ant_solo(as.character(ANT_PAQ)),
    es_multietapa           = if_else(as.character(BLOQUE_ETAPAS) == "Sí", 1L, 0L)
  )

feats_v6 <- setdiff(names(df_v6_all), cols_excluir_v5)
cats_v6  <- feats_v6[sapply(df_v6_all[feats_v6], is.factor)]

X_v6_all <- df_v6_all %>%
  select(all_of(feats_v6)) %>%
  mutate(across(all_of(cats_v6), ~ as.integer(.x) - 1L)) %>%
  as.matrix()
X_v6_tr <- X_v6_all[seq_len(n_tr), , drop = FALSE]
X_v6_te <- X_v6_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]

# ------------------------------------------------------------------------------
# 2. A/B directo en LightGBM (v6 vs 153.321 € de v5) + colas (p=1.05 y Poisson)
# ------------------------------------------------------------------------------
cat("=== A) A/B FEATURES v6 Y LIGHTGBM CON FOCO EN COLA ALTA ===\n")
v6_tw13 <- fit_lgb_v5("v6_tw13",   X_v6_tr, X_v6_te, cats_v6, "tweedie", tw_power = 1.30, leaves = 31, min_leaf = 25, l2 = 0.0, seed_base = 2026)
v6_tw11 <- fit_lgb_v5("v6_tw108",  X_v6_tr, X_v6_te, cats_v6, "tweedie", tw_power = 1.08, leaves = 31, min_leaf = 20, l2 = 0.5, seed_base = 3126)
v6_pois <- fit_lgb_v5("v6_poisson",X_v6_tr, X_v6_te, cats_v6, "poisson",                  leaves = 31, min_leaf = 20, l2 = 0.5, seed_base = 4126)
v6_sq   <- fit_lgb_v5("v6_sqrt_h", X_v6_tr, X_v6_te, cats_v6, "regression", target_sqrt = TRUE, leaves = 31, min_leaf = 15, l2 = 1.5, seed_base = 6026)

# ------------------------------------------------------------------------------
# 3. Diversidad real: Random Forest (ranger sqrt_hetero) + XGBoost sqrt (depth 6)
# ------------------------------------------------------------------------------
cat("\n=== B) NUEVAS FAMILIAS SOBRE v6 (ranger sqrt + XGBoost sqrt depth 6) ===\n")

# 3A) Ranger sobre sqrt(y) + varianza heterocedástica OOF
t_rf <- proc.time()[["elapsed"]]
df_rf_tr <- as.data.frame(df_v6_all[seq_len(n_tr), feats_v6, drop = FALSE])
df_rf_te <- as.data.frame(df_v6_all[(n_tr + 1):(n_tr + n_te), feats_v6, drop = FALSE])
oof_rf_z <- numeric(n_tr); tst_rf_z <- numeric(n_te)

for (f in 1:K_FOLDS) {
  idx_tr <- which(folds != f); idx_va <- which(folds == f)
  mod_rf <- ranger(
    y_sq ~ .,
    data                      = cbind(y_sq = y_sqrt[idx_tr], df_rf_tr[idx_tr, ]),
    num.trees                 = 400,
    min.node.size             = 8,
    respect.unordered.factors = "order",
    num.threads               = N_HILOS,
    seed                      = 7026 + f
  )
  oof_rf_z[idx_va] <- predict(mod_rf, data = df_rf_tr[idx_va, ])$predictions
  tst_rf_z         <- tst_rf_z + predict(mod_rf, data = df_rf_te)$predictions / K_FOLDS
}
v6_rf <- reconvertir_sqrt_hetero(oof_rf_z, tst_rf_z)
message(sprintf("  [OK] %-14s | RMSE OOF: %.3f € | %.1f s",
                "v6_ranger_sq", rmse_fn(y_train, v6_rf$oof), proc.time()[["elapsed"]] - t_rf))

# 3B) XGBoost sqrt_hetero sobre features v6 (con np_pago_por_viaj ya corregido y depth=6)
t_xg <- proc.time()[["elapsed"]]
X_xg6_all <- sparse.model.matrix(
  ~ . +
    log_np:(ALOJ_CATEGORIA + PAISDEST + TRANS_CATEGORIA + es_aloj_pago +
              PAQUETE + alcance_viaje + GASTO_PAQ + GASTO_ALOJA + GASTO_ACT + GASTO_BIENDUR) +
    NPERNOC:(ALOJ_CATEGORIA + es_aloj_pago + PAISDEST + PAQUETE) - 1,
  data = df_v6_all %>% select(all_of(feats_v6))
)
X_xg6_tr <- X_xg6_all[seq_len(n_tr), , drop = FALSE]
X_xg6_te <- X_xg6_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]
dte_x6   <- xgb.DMatrix(X_xg6_te)

oof_x6_z <- numeric(n_tr); tst_x6_z <- numeric(n_te)
for (f in 1:K_FOLDS) {
  idx_tr <- which(folds != f); idx_va <- which(folds == f)
  dtr <- xgb.DMatrix(X_xg6_tr[idx_tr, ], label = y_sqrt[idx_tr])
  dva <- xgb.DMatrix(X_xg6_tr[idx_va, ], label = y_sqrt[idx_va])
  par <- list(
    objective = "reg:squarederror", eval_metric = "rmse", tree_method = "hist",
    eta = 0.025, max_depth = 6L, min_child_weight = 8,
    subsample = 0.8, colsample_bytree = 0.70,
    reg_alpha = 0.3, reg_lambda = 1.5, nthread = N_HILOS
  )
  set.seed(8126 + f)
  mod_x <- xgb.train(par, dtr, nrounds = 3000, evals = list(val = dva),
                     early_stopping_rounds = 90, verbose = 0)
  oof_x6_z[idx_va] <- predict(mod_x, dva)
  tst_x6_z         <- tst_x6_z + predict(mod_x, dte_x6) / K_FOLDS
}
v6_xgb <- reconvertir_sqrt_hetero(oof_x6_z, tst_x6_z)
message(sprintf("  [OK] %-14s | RMSE OOF: %.3f € | %.1f s",
                "v6_xgb_sq_d6", rmse_fn(y_train, v6_xgb$oof), proc.time()[["elapsed"]] - t_xg))

# ------------------------------------------------------------------------------
# 4. Comparativa Nested-OOF (Solo LGB v6 vs. LGB v6 + Ranger vs. + XGB d6)
# ------------------------------------------------------------------------------
eval_blend <- function(M_o, M_t, nombre, pen = 1000) {
  w   <- opt_pesos_reg(M_o, y_train, pen = pen)
  o_i <- as.numeric(M_o %*% w)
  o_n <- numeric(n_tr)
  for (f in 1:K_FOLDS) {
    wf <- opt_pesos_reg(M_o[folds != f, , drop = FALSE], y_train[folds != f], pen = pen)
    o_n[folds == f] <- as.numeric(M_o[folds == f, , drop = FALSE] %*% wf)
  }
  idx_hi <- which(o_i > 1800)
  cat(sprintf("\n--- %s ---\n", nombre))
  print(round(w, 4))
  cat(sprintf("CV (in): %.3f € | Nested-OOF: %.3f € | Cola >1800 sesgo: %+.1f € (RMSE: %.1f €)\n",
              rmse_fn(y_train, o_i), rmse_fn(y_train, o_n),
              mean(o_i[idx_hi] - y_train[idx_hi]), rmse_fn(y_train[idx_hi], o_i[idx_hi])))
  list(oof = o_i, test = pmax(1, as.numeric(M_t %*% w)), w = w)
}

M_lgb6_o <- cbind(tw13 = v6_tw13$oof, tw108 = v6_tw11$oof, pois = v6_pois$oof,
                  sq = v6_sq$oof, l2 = v5_l2$oof, deep = v5_tw12_deep$oof)
M_lgb6_t <- cbind(tw13 = v6_tw13$test, tw108 = v6_tw11$test, pois = v6_pois$test,
                  sq = v6_sq$test, l2 = v5_l2$test, deep = v5_tw12_deep$test)

b1 <- eval_blend(M_lgb6_o, M_lgb6_t, "1) Solo LightGBM v6 (incl. Tw1.08 + Poisson)")
b2 <- eval_blend(cbind(M_lgb6_o, rf = v6_rf$oof), cbind(M_lgb6_t, rf = v6_rf$test),
                 "2) LightGBM v6 + Ranger sqrt")
b3 <- eval_blend(cbind(M_lgb6_o, rf = v6_rf$oof, xgb = v6_xgb$oof),
                 cbind(M_lgb6_t, rf = v6_rf$test, xgb = v6_xgb$test),
                 "3) LightGBM v6 + Ranger sqrt + XGB sqrt d6")

cat("\n=== CHEQUEO EN LOS 5 VIAJES CLAVE DE TEST (vs v5 = 182.29 €) ===\n")
test_feat %>%
  mutate(v5 = round(tst_v5, 1), pois = round(v6_pois$test, 1),
         rf = round(v6_rf$test, 1), xgb_d6 = round(v6_xgb$test, 1),
         b1_lgb = round(b1$test, 1), b3_all = round(b3$test, 1)) %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_006481", "VIAJE_006790", "VIAJE_007187")) %>%
  select(ID, NPERNOC, PAISDEST, GASTO_BIENDUR, v5, pois, rf, xgb_d6, b1_lgb, b3_all) %>%
  print(width = 160)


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


# EXPLORACIÓN

res_v6 <- df_v6_all[seq_len(n_tr), ] %>%
  mutate(
    pred_v6 = b1$oof,
    res     = y_train - pred_v6,   # positivo = subestimamos
    abs_res = abs(res)
  )

# 1. Calibración actual de v6 por tramo de predicción
cat("=== CALIBRACIÓN ACTUAL DE v6 (pred - y) ===\n")
res_v6 %>%
  mutate(tramo = cut(pred_v6, c(-Inf, 200, 500, 1000, 1800, 2800, Inf),
                     labels = c("<=200", "200-500", "500-1000", "1000-1800", "1800-2800", ">2800"))) %>%
  group_by(tramo) %>%
  summarise(n = n(), media_pred = round(mean(pred_v6), 1), media_real = round(mean(y_train), 1),
            sesgo = round(mean(pred_v6 - y_train), 1), rmse = round(sqrt(mean(res^2)), 1),
            .groups = "drop") %>% print()

# 2. Top 12 numéricas correlacionadas con el residuo de v6
cat("\n=== TOP 12 NUMÉRICAS CON CORRELACIÓN RESIDUAL EN v6 ===\n")
num_v6 <- setdiff(names(res_v6)[sapply(res_v6, is.numeric)],
                  c("GASTOFI_TOTAL", "pred_v6", "res", "abs_res"))
map_dfr(num_v6, ~ tibble(
  var     = .x,
  cor_res = round(cor(res_v6[[.x]], res_v6$res,     use = "complete.obs"), 4),
  cor_abs = round(cor(res_v6[[.x]], res_v6$abs_res, use = "complete.obs"), 4)
)) %>%
  arrange(desc(abs(cor_res))) %>%
  head(12) %>% print()

# 3. Top 20 categorías con mayor sesgo residual vivo en v6 (n >= 20)
cat("\n=== TOP 20 CATEGORÍAS CON SESGO RESIDUAL VIVO EN v6 (res = y - pred) ===\n")
fac_v6 <- setdiff(names(res_v6)[sapply(res_v6, is.factor)],
                  c("GRADO_SATISF", "GRADO_SATISF_ESTADO", "FIDELIDAD_DEST"))
map_dfr(fac_v6, function(v) {
  res_v6 %>%
    group_by(nivel = as.character(.data[[v]])) %>%
    summarise(var = v, n = n(),
              sesgo_res = round(mean(res), 1),
              rmse_grp  = round(sqrt(mean(res^2)), 1),
              .groups = "drop") %>%
    filter(n >= 20)
}) %>%
  arrange(desc(abs(sesgo_res))) %>%
  head(20) %>% print(n = 20, width = 140)

# 4. Chequeo rápido de variables económicas/hogar aún sin transformar
cat("\n=== RESIDUO DE v6 POR PODER ADQUISITIVO Y HOGAR (MH, VIVSEC, INGR_HOG) ===\n")
res_v6 %>%
  group_by(INGR_HOG) %>%
  summarise(n = n(), sesgo_res = round(mean(res), 1), rmse = round(sqrt(mean(res^2)), 1), .groups = "drop") %>%
  print()

res_v6 %>%
  mutate(ratio_viaj_hogar = cut(MIEMV / pmax(1, MH), c(-Inf, 0.34, 0.67, 0.99, Inf),
                                labels = c("<=1/3", "1/3-2/3", "2/3-1", "Todo_hogar"))) %>%
  group_by(ratio_viaj_hogar) %>%
  summarise(n = n(), sesgo_res = round(mean(res), 1), rmse = round(sqrt(mean(res^2)), 1), .groups = "drop") %>%
  print()


# VERSIÓN V7

# ------------------------------------------------------------------------------
# 1. Calibración real corregida de v6 (usando tibble con y dentro)
# ------------------------------------------------------------------------------
cat("=== CALIBRACIÓN REAL DE v6 (pred - y) ===\n")
tibble(y = y_train, pred = b1$oof) %>%
  mutate(tramo = cut(pred, c(-Inf, 200, 500, 1000, 1800, 2800, Inf),
                     labels = c("<=200", "200-500", "500-1000", "1000-1800", "1800-2800", ">2800"))) %>%
  group_by(tramo) %>%
  summarise(n = n(), media_pred = round(mean(pred), 1), media_real = round(mean(y), 1),
            sesgo = round(mean(pred - y), 1), rmse = round(sqrt(mean((y - pred)^2)), 1),
            .groups = "drop") %>% print()

# ------------------------------------------------------------------------------
# 2. 6 features dirigidas contra los sesgos vivos de v6
# ------------------------------------------------------------------------------
df_v7_all <- df_v6_all %>%
  mutate(
    # Unifica los 4 indicadores dispersos de viaje laboral/empresa (+42 a +92 €)
    viaje_trabajo_empresa = if_else(
      as.character(TIPOVIAJ) == "Trabajo" |
        as.character(VIAJA_COMPTRABAJO) == "Sí" |
        n_pagos_empresa > 0,
      1L, 0L
    ),
    # Índice compuesto de gama alta para que el árbol agrupe nichos raros caros
    indice_premium = as.integer(estrellas_num >= 4) +
      as.integer(estrellas_num == 5) +
      as.integer(as.character(PAISDEST) %in% c("América", "Resto del mundo")) +
      as.integer(as.character(ALOJ_CATEGORIA) == "Crucero") +
      as.integer(as.character(GASTO_BIENDUR) == "Sí") +
      as.integer(as.character(INGR_HOG) == "5000 euros o más") +
      tiene_paquete +
      as.integer(n_pagos_empresa > 0),
    
    # Escalado de duración de pago con renta y con paquete
    noches_pago_x_ingresos = noches_aloj_pago * ingresos_num,
    noches_x_paquete       = NPERNOC * tiene_paquete,
    
    # Antelaciones separadas de alojamiento y transporte (antes solo teníamos ant_paq_num)
    ant_aloja_num  = map_ant_solo(as.character(ANT_ALOJA)),
    ant_transp_num = map_ant_solo(as.character(ANT_TRANSP))
  )

feats_v7 <- setdiff(names(df_v7_all), cols_excluir_v5)
cats_v7  <- feats_v7[sapply(df_v7_all[feats_v7], is.factor)]

X_v7_all <- df_v7_all %>%
  select(all_of(feats_v7)) %>%
  mutate(across(all_of(cats_v7), ~ as.integer(.x) - 1L)) %>%
  as.matrix()
X_v7_tr <- X_v7_all[seq_len(n_tr), , drop = FALSE]
X_v7_te <- X_v7_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]

# ------------------------------------------------------------------------------
# 3. Inversión insesgada de Taylor (2º orden) con varianza heterocedástica OOF
# ------------------------------------------------------------------------------
reconvertir_pow_hetero <- function(oof_z, tst_z, alpha) {
  y_pow    <- y_train^alpha
  beta     <- 1 / alpha
  c_taylor <- 0.5 * beta * (beta - 1)
  res2     <- (y_pow - oof_z)^2
  
  oof_y <- numeric(n_tr)
  for (f in 1:K_FOLDS) {
    tr_i  <- which(folds != f); va_i <- which(folds == f)
    fit_v <- lm(res2 ~ z, data = data.frame(res2 = res2[tr_i], z = oof_z[tr_i]))
    v_va  <- pmax(0, as.numeric(predict(fit_v, newdata = data.frame(z = oof_z[va_i]))))
    z_va  <- pmax(1, oof_z[va_i])
    oof_y[va_i] <- pmax(1, z_va^beta + c_taylor * (z_va^(beta - 2)) * v_va)
  }
  
  fit_all <- lm(res2 ~ z, data = data.frame(res2 = res2, z = oof_z))
  v_te    <- pmax(0, as.numeric(predict(fit_all, newdata = data.frame(z = tst_z))))
  z_te    <- pmax(1, tst_z)
  tst_y   <- pmax(1, z_te^beta + c_taylor * (z_te^(beta - 2)) * v_te)
  
  list(oof = oof_y, test = tst_y)
}

fit_lgb_v7 <- function(nombre, Xtr, Xte, cats, obj = "regression",
                       tw_power = NULL, alpha_pow = NULL,
                       leaves = 31, min_leaf = 18, l2 = 1.0,
                       lr = 0.025, feat_frac = 0.8, seed_base = 2026) {
  t0 <- proc.time()[["elapsed"]]
  oof_raw <- numeric(n_tr); tst_raw <- numeric(n_te); iters <- integer(K_FOLDS)
  y_tgt <- if (!is.null(alpha_pow)) y_train^alpha_pow else y_train
  
  for (f in 1:K_FOLDS) {
    idx_tr <- which(folds != f); idx_va <- which(folds == f)
    p <- list(
      objective = obj, metric = "rmse", learning_rate = lr,
      num_leaves = leaves, min_data_in_leaf = min_leaf, lambda_l2 = l2,
      feature_fraction = feat_frac, bagging_fraction = 0.8, bagging_freq = 1,
      force_col_wise = TRUE, num_threads = N_HILOS, seed = seed_base + f, verbose = -1
    )
    if (!is.null(tw_power)) p$tweedie_variance_power <- tw_power
    
    dtr <- lgb.Dataset(Xtr[idx_tr, ], label = y_tgt[idx_tr], categorical_feature = cats)
    dva <- lgb.Dataset.create.valid(dtr, Xtr[idx_va, ], label = y_tgt[idx_va])
    mod <- lgb.train(p, dtr, nrounds = 4000, valids = list(v = dva),
                     early_stopping_rounds = 100, verbose = -1)
    iters[f]        <- mod$best_iter
    oof_raw[idx_va] <- predict(mod, Xtr[idx_va, ])
    tst_raw         <- tst_raw + predict(mod, Xte) / K_FOLDS
  }
  
  if (!is.null(alpha_pow)) {
    rec <- reconvertir_pow_hetero(oof_raw, tst_raw, alpha_pow)
    oof <- rec$oof; tst <- rec$test
  } else {
    oof <- pmax(1, oof_raw); tst <- pmax(1, tst_raw)
  }
  
  message(sprintf("  [OK] %-13s | RMSE OOF: %.3f € | iter: %.0f | %.1f s",
                  nombre, rmse_fn(y_train, oof), mean(iters), proc.time()[["elapsed"]] - t0))
  list(oof = oof, test = tst)
}

# ------------------------------------------------------------------------------
# 4. Test A/B de las 6 features nuevas contra v6_sq (151.855 €)
# ------------------------------------------------------------------------------
cat("\n=== A/B FEATURES v7 vs v6 (misma receta pow50: ref 151.855 €) ===\n")
v7_pow50 <- fit_lgb_v7("v7_pow50", X_v7_tr, X_v7_te, cats_v7,
                       obj = "regression", alpha_pow = 0.50,
                       leaves = 31, min_leaf = 15, l2 = 1.5, seed_base = 6026)

if (rmse_fn(y_train, v7_pow50$oof) < rmse_fn(y_train, v6_sq$oof)) {
  cat("-> v7 MEJORA a v6: entrenamos toda la batería sobre v7.\n\n")
  X_use_tr <- X_v7_tr; X_use_te <- X_v7_te; cats_use <- cats_v7
  m_pow50  <- v7_pow50; tag_feat <- "v7"
} else {
  cat("-> v7 NO supera a v6 en pow50: continuamos toda la batería sobre v6 limpia.\n\n")
  X_use_tr <- X_v6_tr; X_use_te <- X_v6_te; cats_use <- cats_v6
  m_pow50  <- v6_sq;    tag_feat <- "v6"
}

# ------------------------------------------------------------------------------
# 5. Batería completa de potencias (0.50, 0.65, 0.75) + Tweedie (1.05, 1.15) + L2
# ------------------------------------------------------------------------------
cat(sprintf("=== ENTRENANDO BATERÍA COMPLETA SOBRE %s ===\n", tag_feat))
m_pow65 <- fit_lgb_v7("pow65",      X_use_tr, X_use_te, cats_use, obj = "regression", alpha_pow = 0.65, leaves = 31, min_leaf = 15, l2 = 1.5, seed_base = 6126)
m_pow65d<- fit_lgb_v7("pow65_deep", X_use_tr, X_use_te, cats_use, obj = "regression", alpha_pow = 0.65, leaves = 45, min_leaf = 10, l2 = 1.0, feat_frac = 0.75, seed_base = 6226)
m_pow75 <- fit_lgb_v7("pow75",      X_use_tr, X_use_te, cats_use, obj = "regression", alpha_pow = 0.75, leaves = 27, min_leaf = 18, l2 = 2.0, seed_base = 6326)
m_tw105 <- fit_lgb_v7("tw105",      X_use_tr, X_use_te, cats_use, obj = "tweedie",    tw_power  = 1.05, leaves = 31, min_leaf = 18, l2 = 0.5, seed_base = 6426)
m_tw120 <- fit_lgb_v7("tw120",      X_use_tr, X_use_te, cats_use, obj = "tweedie",    tw_power  = 1.20, leaves = 31, min_leaf = 22, l2 = 0.3, seed_base = 6526)
m_l2    <- fit_lgb_v7("l2_clean",   X_use_tr, X_use_te, cats_use, obj = "regression",                   leaves = 27, min_leaf = 15, l2 = 2.0, seed_base = 6626)

M_v7_o <- cbind(pow50 = m_pow50$oof, pow65 = m_pow65$oof, pow65d = m_pow65d$oof,
                pow75 = m_pow75$oof, tw105 = m_tw105$oof, tw120 = m_tw120$oof, l2 = m_l2$oof)
M_v7_t <- cbind(pow50 = m_pow50$test, pow65 = m_pow65$test, pow65d = m_pow65d$test,
                pow75 = m_pow75$test, tw105 = m_tw105$test, tw120 = m_tw120$test, l2 = m_l2$test)

# Selección de penalización por Nested-OOF
res_p7 <- map_dfr(c(0, 300, 1000, 2500), function(pen) {
  wa <- opt_pesos_reg(M_v7_o, y_train, pen = pen)
  oi <- as.numeric(M_v7_o %*% wa)
  on <- numeric(n_tr)
  for (f in 1:K_FOLDS) {
    wf <- opt_pesos_reg(M_v7_o[folds != f, , drop = FALSE], y_train[folds != f], pen = pen)
    on[folds == f] <- as.numeric(M_v7_o[folds == f, , drop = FALSE] %*% wf)
  }
  tibble(pen = pen, rmse_in = round(rmse_fn(y_train, oi), 3),
         rmse_nested = round(rmse_fn(y_train, on), 3))
})
cat("\n=== SELECCIÓN DE REGULARIZACIÓN v7 (ref v6 Nested: 151.234 €) ===\n")
print(res_p7)

best_p7 <- res_p7$pen[which.min(res_p7$rmse_nested)]
w_v7    <- opt_pesos_reg(M_v7_o, y_train, pen = best_p7)
oof_v7  <- as.numeric(M_v7_o %*% w_v7)
tst_v7  <- pmax(1, as.numeric(M_v7_t %*% w_v7))

cat("\nPesos finales v7:\n"); print(round(w_v7, 4))
cat(sprintf("RMSE CV (in): %.3f € | Nested-OOF: %.3f €\n",
            rmse_fn(y_train, oof_v7), min(res_p7$rmse_nested)))

# Calibración corregida de v7
cat("\n=== CALIBRACIÓN REAL DE v7 (pred - y) ===\n")
tibble(y = y_train, pred = oof_v7) %>%
  mutate(tramo = cut(pred, c(-Inf, 200, 500, 1000, 1800, 2800, Inf),
                     labels = c("<=200", "200-500", "500-1000", "1000-1800", "1800-2800", ">2800"))) %>%
  group_by(tramo) %>%
  summarise(n = n(), media_pred = round(mean(pred), 1), media_real = round(mean(y), 1),
            sesgo = round(mean(pred - y), 1), rmse = round(sqrt(mean((y - pred)^2)), 1),
            .groups = "drop") %>% print()

# Comparativa en TEST contra v6 (175.66 €) y los 5 viajes clave
diff_76 <- tst_v7 - b1$test
cat(sprintf("\nv7 vs v6 (175.66) en TEST | RMSD: %.2f € | Cor: %.4f | Sesgo: %+.2f €\n",
            sqrt(mean(diff_76^2)), cor(tst_v7, b1$test), mean(diff_76)))

test_feat %>%
  mutate(v6 = round(b1$test, 1), v7 = round(tst_v7, 1),
         pow65 = round(m_pow65$test, 1), pow75 = round(m_pow75$test, 1),
         tw105 = round(m_tw105$test, 1)) %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_006481", "VIAJE_006790", "VIAJE_007187")) %>%
  select(ID, NPERNOC, PAISDEST, GASTO_BIENDUR, v6, v7, pow65, pow75, tw105) %>%
  print(width = 160)

# Exportación de v7
ruta_v7 <- "submissions/submission_lgb_v7.csv"
write.csv(tibble(ID = test_feat$ID, GASTOFI_TOTAL = round(tst_v7, 2)),
          ruta_v7, row.names = FALSE, quote = FALSE)
chk7 <- read.csv(ruta_v7)
stopifnot(identical(names(chk7), c("ID", "GASTOFI_TOTAL")),
          nrow(chk7) == n_te, sum(is.na(chk7$GASTOFI_TOTAL)) == 0)
message("Exportado OK: ", ruta_v7)


# VERSIÓN V6 vs V7

# ------------------------------------------------------------------------------
# 1. Verificación honesta v6 vs v7: fold por fold y sobre cola fija (y > 1800)
# ------------------------------------------------------------------------------
comp_folds <- tibble(
  fold   = 1:K_FOLDS,
  v6     = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], b1$oof[folds == f]), 2)),
  v7     = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], oof_v7[folds == f]), 2)),
  mejora = round(v7 - v6, 2)
)
cat("=== COMPARATIVA FOLD POR FOLD: v7 vs v6 (negativo = v7 gana) ===\n")
print(comp_folds)
cat(sprintf("v7 gana en %d de %d folds | Cola fija y > 1800 (n=%d): v6 = %.2f € vs v7 = %.2f €\n\n",
            sum(comp_folds$mejora < 0), K_FOLDS, sum(y_train > 1800),
            rmse_fn(y_train[y_train > 1800], b1$oof[y_train > 1800]),
            rmse_fn(y_train[y_train > 1800], oof_v7[y_train > 1800])))

cat("CatBoost instalado:", requireNamespace("catboost", quietly = TRUE), "\n\n")

# ------------------------------------------------------------------------------
# 2. A/B de parámetros categóricos de LightGBM (min_data_per_group, cat_smooth, cat_l2)
# ------------------------------------------------------------------------------
fit_lgb_cat <- function(nombre, obj = "regression", tw_power = NULL, alpha_pow = NULL,
                        leaves = 31, min_leaf = 15, l2 = 1.5, lr = 0.02,
                        min_grp = 20L, cat_sm = 3.0, cat_l2 = 3.0,
                        feat_frac = 0.8, bynode = 0.85, seed_base = 6026,
                        guardar_imp = FALSE) {
  t0 <- proc.time()[["elapsed"]]
  oof_raw <- numeric(n_tr); tst_raw <- numeric(n_te); iters <- integer(K_FOLDS)
  y_tgt <- if (!is.null(alpha_pow)) y_train^alpha_pow else y_train
  imp_list <- vector("list", K_FOLDS)
  
  for (f in 1:K_FOLDS) {
    idx_tr <- which(folds != f); idx_va <- which(folds == f)
    p <- list(
      objective = obj, metric = "rmse", learning_rate = lr,
      num_leaves = leaves, min_data_in_leaf = min_leaf, lambda_l2 = l2,
      min_data_per_group = min_grp, cat_smooth = cat_sm, cat_l2 = cat_l2,
      feature_fraction = feat_frac, feature_fraction_bynode = bynode,
      bagging_fraction = 0.8, bagging_freq = 1,
      force_col_wise = TRUE, num_threads = N_HILOS, seed = seed_base + f, verbose = -1
    )
    if (!is.null(tw_power)) p$tweedie_variance_power <- tw_power
    
    dtr <- lgb.Dataset(X_v7_tr[idx_tr, ], label = y_tgt[idx_tr], categorical_feature = cats_v7)
    dva <- lgb.Dataset.create.valid(dtr, X_v7_tr[idx_va, ], label = y_tgt[idx_va])
    mod <- lgb.train(p, dtr, nrounds = 4500, valids = list(v = dva),
                     early_stopping_rounds = 110, verbose = -1)
    iters[f]        <- mod$best_iter
    oof_raw[idx_va] <- predict(mod, X_v7_tr[idx_va, ])
    tst_raw         <- tst_raw + predict(mod, X_v7_te) / K_FOLDS
    if (guardar_imp) imp_list[[f]] <- lgb.importance(mod, percentage = TRUE)
  }
  
  if (!is.null(alpha_pow)) {
    rec <- reconvertir_pow_hetero(oof_raw, tst_raw, alpha_pow)
    oof <- rec$oof; tst <- rec$test
  } else {
    oof <- pmax(1, oof_raw); tst <- pmax(1, tst_raw)
  }
  
  message(sprintf("  [OK] %-16s | RMSE OOF: %.3f € | iter: %.0f | %.1f s",
                  nombre, rmse_fn(y_train, oof), mean(iters), proc.time()[["elapsed"]] - t0))
  list(oof = oof, test = tst, imp = if (guardar_imp) bind_rows(imp_list) else NULL)
}

cat("=== A/B PARÁMETROS CATEGÓRICOS (refs v7: pow50 = 151.525 € | tw105 = 152.047 €) ===\n")
c_pow50 <- fit_lgb_cat("pow50_cat20",  obj = "regression", alpha_pow = 0.50, leaves = 31, min_leaf = 15, l2 = 1.5, min_grp = 20L, cat_sm = 3, cat_l2 = 3, seed_base = 6026, guardar_imp = TRUE)
c_pow40 <- fit_lgb_cat("pow40_cat20",  obj = "regression", alpha_pow = 0.40, leaves = 31, min_leaf = 15, l2 = 1.5, min_grp = 20L, cat_sm = 3, cat_l2 = 3, seed_base = 6076)
c_tw105 <- fit_lgb_cat("tw105_cat20",  obj = "tweedie",    tw_power  = 1.05, leaves = 31, min_leaf = 18, l2 = 0.5, min_grp = 20L, cat_sm = 3, cat_l2 = 3, seed_base = 6426)

# ------------------------------------------------------------------------------
# 3. Impacto inmediato en el ensamble (Nested-OOF) + Top 25 features por ganancia
# ------------------------------------------------------------------------------
M_v8_o <- cbind(M_v7_o, pow50_c = c_pow50$oof, pow40_c = c_pow40$oof, tw105_c = c_tw105$oof)
w_v8   <- opt_pesos_reg(M_v8_o, y_train, pen = 1000)
oof_v8 <- as.numeric(M_v8_o %*% w_v8)
oof_v8_ne <- numeric(n_tr)
for (f in 1:K_FOLDS) {
  wf <- opt_pesos_reg(M_v8_o[folds != f, , drop = FALSE], y_train[folds != f], pen = 1000)
  oof_v8_ne[folds == f] <- as.numeric(M_v8_o[folds == f, , drop = FALSE] %*% wf)
}

cat("\n=== ENSAMBLE v7 + CATEGÓRICOS AFINADOS (ref v7 Nested: 150.626 €) ===\n")
print(round(w_v8, 4))
cat(sprintf("RMSE CV (in): %.3f € | Nested-OOF: %.3f €\n",
            rmse_fn(y_train, oof_v8), rmse_fn(y_train, oof_v8_ne)))

cat("\n=== TOP 25 FEATURES POR GANANCIA MEDIA (pow50_cat20) ===\n")
c_pow50$imp %>%
  group_by(Feature) %>%
  summarise(gain_pct = round(100 * sum(Gain) / K_FOLDS, 2), .groups = "drop") %>%
  arrange(desc(gain_pct)) %>%
  head(25) %>%
  print(n = 25)

# BENCHMARK V6 vs V7

library(dplyr)

sub_v6 <- read.csv("submissions/submission_lgb_v6.csv")
sub_v7 <- read.csv("submissions/submission_lgb_v7.csv")
te_ref <- readRDS("data/processed/test_features.rds")

diff_df <- te_ref %>%
  select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, PAQUETE, GASTO_BIENDUR) %>%
  mutate(
    v6   = sub_v6$GASTOFI_TOTAL,
    v7   = sub_v7$GASTOFI_TOTAL,
    diff = round(v7 - v6, 1)
  )

cat("=== DIFERENCIA (v7 - v6) POR TRAMO DE v6 EN TEST ===\n")
diff_df %>%
  mutate(tramo = cut(v6, c(-Inf, 300, 800, 1500, 2500, Inf),
                     labels = c("<=300", "300-800", "800-1500", "1500-2500", ">2500"))) %>%
  group_by(tramo) %>%
  summarise(n = n(), diff_media = round(mean(diff), 1),
            rmsd = round(sqrt(mean(diff^2)), 1), .groups = "drop") %>%
  print()

cat("\n=== TOP 12 FILAS DE TEST DONDE MÁS DIFIERE v7 DE v6 ===\n")
diff_df %>%
  arrange(desc(abs(diff))) %>%
  head(12) %>%
  print(width = 160)

# VERSIÓN FINAL

# ==============================================================================
# test_diversidad_v8.R — DART + GAM Tweedie acotado sobre los 10 folds de v8
# ==============================================================================

source("scripts/00_setup.R")
suppressPackageStartupMessages(library(mgcv))

stopifnot(
  file.exists("data/processed/resultados_ensamble_v8.rds"),
  file.exists("data/processed/folds_10cv_strat.rds")
)

train_feat <- readRDS("data/processed/train_features.rds")
test_feat  <- readRDS("data/processed/test_features.rds")
folds      <- readRDS("data/processed/folds_10cv_strat.rds")
res_v8     <- readRDS("data/processed/resultados_ensamble_v8.rds")

K_FOLDS <- max(folds)
n_tr    <- nrow(train_feat)
n_te    <- nrow(test_feat)
y_train <- train_feat$GASTOFI_TOTAL
y_sqrt  <- sqrt(y_train)

n_cores <- suppressWarnings(parallel::detectCores(logical = FALSE))
N_HILOS <- min(4L, ifelse(is.na(n_cores) || n_cores < 1L, 4L, as.integer(n_cores)))

rmse_fn <- function(actual, pred) sqrt(mean((actual - pred)^2))

cols_excluir <- c(
  "ID", "GASTOFI_TOTAL",
  "GRADO_SATISF", "GRADO_SATISF_ESTADO", "GRADO_SATISF_NA", "FIDELIDAD_DEST"
)
features <- setdiff(names(train_feat), cols_excluir)
cat_cols <- features[sapply(train_feat[features], is.factor)]

X_all <- bind_rows(
  train_feat %>% select(all_of(features)),
  test_feat  %>% select(all_of(features))
) %>%
  mutate(across(all_of(cat_cols), ~ as.integer(.x) - 1L)) %>%
  as.matrix()

X_tr <- X_all[seq_len(n_tr), , drop = FALSE]
X_te <- X_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]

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
# 1. LightGBM DART (sin early stopping; nrounds controlado + dropout)
# ------------------------------------------------------------------------------
fit_lgb_dart <- function(nombre, obj, tw_power = NULL, target_sqrt = FALSE,
                         nrounds = 750L, lr = 0.045, leaves = 31L,
                         min_leaf = 18L, l2 = 1.0, seed_base = 9100L) {
  t0 <- proc.time()[["elapsed"]]
  oof_raw <- numeric(n_tr); tst_raw <- numeric(n_te)
  y_tgt <- if (target_sqrt) y_sqrt else y_train
  
  for (f in 1:K_FOLDS) {
    idx_tr <- which(folds != f); idx_va <- which(folds == f)
    p <- list(
      boosting = "dart", objective = obj, metric = "rmse",
      learning_rate = lr, num_leaves = leaves, min_data_in_leaf = min_leaf,
      lambda_l2 = l2, drop_rate = 0.10, max_drop = 30L, skip_drop = 0.50,
      feature_fraction = 0.80, bagging_fraction = 0.80, bagging_freq = 1L,
      force_col_wise = TRUE, num_threads = N_HILOS,
      seed = seed_base + f, verbose = -1
    )
    if (!is.null(tw_power)) p$tweedie_variance_power <- tw_power
    
    dtr <- lgb.Dataset(X_tr[idx_tr, ], label = y_tgt[idx_tr], categorical_feature = cat_cols)
    mod <- lgb.train(params = p, data = dtr, nrounds = nrounds, verbose = -1)
    
    oof_raw[idx_va] <- predict(mod, X_tr[idx_va, ])
    tst_raw         <- tst_raw + predict(mod, X_te) / K_FOLDS
  }
  
  if (target_sqrt) {
    rec <- reconvertir_sqrt_hetero(oof_raw, tst_raw)
    oof <- rec$oof; tst <- rec$test
  } else {
    oof <- pmax(1, oof_raw); tst <- pmax(1, tst_raw)
  }
  
  message(sprintf("  [OK] %-16s | RMSE OOF: %.3f € | %.1f s",
                  nombre, rmse_fn(y_train, oof), proc.time()[["elapsed"]] - t0))
  list(oof = oof, test = tst)
}

cat("=== 1) ENTRENANDO LIGHTGBM DART (sqrt_hetero + Tweedie 1.08) ===\n")
r_dart_sq <- fit_lgb_dart("dart_sqrt_h", "regression", target_sqrt = TRUE, nrounds = 850L, lr = 0.045, leaves = 31L, min_leaf = 15L, l2 = 1.5, seed_base = 9100L)
r_dart_tw <- fit_lgb_dart("dart_tw108",  "tweedie",    tw_power = 1.08,    nrounds = 700L, lr = 0.040, leaves = 31L, min_leaf = 20L, l2 = 0.5, seed_base = 9200L)

# ------------------------------------------------------------------------------
# 2. GAM Tweedie con duración acotada al soporte de train (pmin <= 90 noches)
# ------------------------------------------------------------------------------
cat("\n=== 2) ENTRENANDO GAM TWEEDIE ACOTADO (mgcv::bam) ===\n")
t_gam <- proc.time()[["elapsed"]]

prep_gam <- function(df) {
  df %>%
    mutate(
      log_np_cap      = log1p(pmin(NPERNOC, 90)),
      log_np_pago_cap = log1p(pmin(noches_aloj_pago, 90)),
      es_aloj_f       = factor(es_aloj_pago)
    )
}

df_gam_tr <- prep_gam(train_feat)
df_gam_te <- prep_gam(test_feat)

form_gam <- GASTOFI_TOTAL ~
  s(log_np_cap, by = es_aloj_f, k = 7) +
  s(log_np_cap, by = PAISDEST,  k = 5) +
  s(log_np_pago_cap, k = 7) +
  s(inv_viaj, k = 4) +
  s(ingresos_num, k = 5) +
  s(antelacion_max, k = 5) +
  s(n_acti_alto_gasto, k = 5) +
  ALOJ_CATEGORIA + TRANS_CATEGORIA + TIPO_PAQUETE + es_aloj_f + PAISDEST +
  GASTO_PAQ + GASTO_ALOJA + GASTO_TRANS + GASTO_BAREST + GASTO_ACT +
  GASTO_BIENDUR + GASTO_RESTO + PAGO_ALOJA + PAGO_TRANS +
  PERFIL_COMPANIA + canal_reserva + es_multietapa + n_pagos_empresa +
  estrellas_num + es_viajero_solo

oof_gam <- numeric(n_tr); tst_gam <- numeric(n_te)
for (f in 1:K_FOLDS) {
  idx_tr <- which(folds != f); idx_va <- which(folds == f)
  mod_g <- bam(
    form_gam,
    data               = df_gam_tr[idx_tr, ],
    family             = tw(link = "log"),
    method             = "fREML",
    discrete           = TRUE,
    nthreads           = N_HILOS,
    drop.unused.levels = FALSE
  )
  p_va <- as.numeric(predict(mod_g, newdata = df_gam_tr[idx_va, ], type = "response"))
  p_te <- as.numeric(predict(mod_g, newdata = df_gam_te,           type = "response"))
  oof_gam[idx_va] <- pmax(1, ifelse(is.finite(p_va), p_va, median(y_train)))
  tst_gam         <- tst_gam + pmax(1, ifelse(is.finite(p_te), p_te, median(y_train))) / K_FOLDS
}
message(sprintf("  [OK] %-16s | RMSE OOF: %.3f € | %.1f s",
                "gam_tw_acotado", rmse_fn(y_train, oof_gam), proc.time()[["elapsed"]] - t_gam))

# ------------------------------------------------------------------------------
# 3. Evaluación estricta por Nested-OOF y chequeo de extremos en TEST
# ------------------------------------------------------------------------------
opt_pesos_reg <- function(M_sub, y_sub, pen = 1000) {
  m <- ncol(M_sub); u <- rep(1 / m, m)
  obj_fn <- function(theta) {
    e <- exp(theta - max(theta)); w <- e / sum(e)
    mean((y_sub - as.numeric(M_sub %*% w))^2) + pen * sum((w - u)^2)
  }
  o <- optim(rep(0, m), obj_fn, method = "BFGS", control = list(maxit = 2000, reltol = 1e-12))
  e <- exp(o$par - max(o$par)); w <- e / sum(e); names(w) <- colnames(M_sub); w
}

eval_nested <- function(M_o, M_t, titulo, pen = 1000) {
  w   <- opt_pesos_reg(M_o, y_train, pen = pen)
  o_i <- as.numeric(M_o %*% w)
  o_n <- numeric(n_tr)
  for (f in 1:K_FOLDS) {
    wf <- opt_pesos_reg(M_o[folds != f, , drop = FALSE], y_train[folds != f], pen = pen)
    o_n[folds == f] <- as.numeric(M_o[folds == f, , drop = FALSE] %*% wf)
  }
  idx_hi <- which(y_train > 1800)
  cat(sprintf("\n--- %s ---\n", titulo))
  print(round(w, 4))
  cat(sprintf("CV (in): %.3f € | Nested-OOF: %.3f € | Cola fija y > 1800: %.2f €\n",
              rmse_fn(y_train, o_i), rmse_fn(y_train, o_n), rmse_fn(y_train[idx_hi], o_i[idx_hi])))
  list(oof = o_i, test = pmax(1, as.numeric(M_t %*% w)), nested = rmse_fn(y_train, o_n))
}

e_base <- eval_nested(res_v8$M_oof, res_v8$M_test, "Base: solo v8 (LightGBM GBDT)")
e_dart <- eval_nested(
  cbind(res_v8$M_oof, dart_sq = r_dart_sq$oof, dart_tw = r_dart_tw$oof),
  cbind(res_v8$M_test, dart_sq = r_dart_sq$test, dart_tw = r_dart_tw$test),
  "v8 + LightGBM DART"
)
e_full <- eval_nested(
  cbind(res_v8$M_oof, dart_sq = r_dart_sq$oof, dart_tw = r_dart_tw$oof, gam_tw = oof_gam),
  cbind(res_v8$M_test, dart_sq = r_dart_sq$test, dart_tw = r_dart_tw$test, gam_tw = tst_gam),
  "v8 + LightGBM DART + GAM Tweedie acotado"
)

cat("\n=== CHEQUEO DE EXTREMOS EN TEST (garantía anti-explosión) ===\n")
sub_v6 <- if (file.exists("submissions/submission_lgb_v6.csv")) read.csv("submissions/submission_lgb_v6.csv")$GASTOFI_TOTAL else rep(NA_real_, n_te)

test_feat %>%
  mutate(
    v6       = round(sub_v6, 1),
    v8       = round(e_base$test, 1),
    dart_sq  = round(r_dart_sq$test, 1),
    gam_tw   = round(tst_gam, 1),
    v8_dart  = round(e_dart$test, 1),
    v8_full  = round(e_full$test, 1)
  ) %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_007072", "VIAJE_006958", "VIAJE_007187", "VIAJE_007041")) %>%
  select(ID, NPERNOC, PAISDEST, v6, v8, dart_sq, gam_tw, v8_dart, v8_full) %>%
  print(width = 160)



# ÚLTIMO INTENTO

suppressPackageStartupMessages({
  library(glmnet)
  library(Matrix)
})

# 1. Auditoría de seguridad: ¿se disparó el GAM sin converger en alguna fila de TEST?
cat("=== TOP 8 PREDICCIONES DEL GAM SIN CONVERGER EN TEST ===\n")
test_feat %>%
  mutate(v8 = round(e_base$test, 1), gam_raw = round(tst_gam, 1)) %>%
  arrange(desc(gam_raw)) %>%
  select(ID, NPERNOC, PAISDEST, ALOJ_CATEGORIA, PAQUETE, GASTO_BIENDUR, v8, gam_raw) %>%
  head(8) %>%
  print(width = 160)

# 2. GAM Tweedie LIMPIO (sin columnas colineales + select = TRUE para convergencia)
cat("\n=== A) GAM TWEEDIE LIMPIO (sin colinealidad) ===\n")
t0 <- proc.time()[["elapsed"]]
form_gam_clean <- GASTOFI_TOTAL ~
  s(log_np_cap, by = PAISDEST, k = 5) +
  s(log_np_pago_cap, k = 6) +
  s(inv_viaj, k = 4) +
  s(ingresos_num, k = 4) +
  s(antelacion_max, k = 4) +
  s(n_acti_alto_gasto, k = 4) +
  ALOJ_CATEGORIA + TRANS_CATEGORIA + TIPO_PAQUETE + PAISDEST +
  GASTO_ALOJA + GASTO_TRANS + GASTO_BAREST + GASTO_ACT +
  GASTO_BIENDUR + GASTO_RESTO + PAGO_ALOJA + PAGO_TRANS +
  PERFIL_COMPANIA + canal_reserva + es_multietapa + es_viajero_solo

oof_gam_c <- numeric(n_tr); tst_gam_c <- numeric(n_te)
conv_ok <- logical(K_FOLDS)
for (f in 1:K_FOLDS) {
  idx_tr <- which(folds != f); idx_va <- which(folds == f)
  mod_gc <- bam(
    form_gam_clean,
    data = df_gam_tr[idx_tr, ], family = tw(link = "log"),
    method = "fREML", discrete = TRUE, select = TRUE,
    nthreads = N_HILOS, drop.unused.levels = FALSE
  )
  conv_ok[f] <- isTRUE(mod_gc$converged)
  oof_gam_c[idx_va] <- pmax(1, as.numeric(predict(mod_gc, newdata = df_gam_tr[idx_va, ], type = "response")))
  tst_gam_c         <- tst_gam_c + pmax(1, as.numeric(predict(mod_gc, newdata = df_gam_te, type = "response"))) / K_FOLDS
}
message(sprintf("  [OK] gam_clean      | RMSE OOF: %.3f € | Convergidos: %d/%d | Max TEST: %.0f € | %.1f s",
                rmse_fn(y_train, oof_gam_c), sum(conv_ok), K_FOLDS, max(tst_gam_c),
                proc.time()[["elapsed"]] - t0))

# 3. Ridge Poisson acotado (enlace log multiplicativo, inmune a colinealidad)
cat("\n=== B) RIDGE POISSON ACOTADO (glmnet family='poisson', NPERNOC <= 90) ===\n")
t1 <- proc.time()[["elapsed"]]

df_pois_all <- bind_rows(
  train_feat %>% select(all_of(features)),
  test_feat  %>% select(all_of(features))
) %>%
  mutate(
    NPERNOC_cap      = pmin(NPERNOC, 90),
    np_pago_cap      = pmin(noches_aloj_pago, 90),
    log_np_cap       = log1p(NPERNOC_cap),
    log_np_pago_cap  = log1p(np_pago_cap),
    sqrt_np_cap      = sqrt(NPERNOC_cap),
    sqrt_np_pago_cap = sqrt(np_pago_cap)
  ) %>%
  select(-NPERNOC, -noches_aloj_pago, -log_np, -sqrt_np, -sqrt_np_pago,
         -noches_pago_x_alcance, -noches_pago_x_estrellas, -np_pago_por_viaj, -sqrt_np_pago_viaj)

X_p_all <- sparse.model.matrix(
  ~ . +
    log_np_cap:(ALOJ_CATEGORIA + PAISDEST + TRANS_CATEGORIA + es_aloj_pago + PAQUETE +
                  GASTO_ALOJA + GASTO_PAQ + GASTO_ACT + GASTO_BIENDUR) +
    log_np_pago_cap:(ALOJ_CATEGORIA + PAISDEST + es_viajero_solo + INGR_HOG) +
    PAISDEST:(ALOJ_CATEGORIA + TRANS_CATEGORIA + PAQUETE + GASTO_BIENDUR) - 1,
  data = df_pois_all
)
X_p_tr <- X_p_all[seq_len(n_tr), , drop = FALSE]
X_p_te <- X_p_all[(n_tr + 1):(n_tr + n_te), , drop = FALSE]

oof_pois_r <- numeric(n_tr); tst_pois_r <- numeric(n_te)
for (f in 1:K_FOLDS) {
  idx_tr <- which(folds != f); idx_va <- which(folds == f)
  set.seed(2026 + f)
  mod_p <- suppressWarnings(
    cv.glmnet(X_p_tr[idx_tr, ], y_train[idx_tr], family = "poisson", alpha = 0, nfolds = 5)
  )
  oof_pois_r[idx_va] <- pmax(1, as.numeric(predict(mod_p, X_p_tr[idx_va, ], s = "lambda.min", type = "response")))
  tst_pois_r         <- tst_pois_r + pmax(1, as.numeric(predict(mod_p, X_p_te, s = "lambda.min", type = "response"))) / K_FOLDS
}
message(sprintf("  [OK] ridge_poisson  | RMSE OOF: %.3f € | Max TEST: %.0f € | %.1f s",
                rmse_fn(y_train, oof_pois_r), max(tst_pois_r), proc.time()[["elapsed"]] - t1))

# 4. Comparativa estricta Nested-OOF y extremos de TEST
e_gc   <- eval_nested(cbind(res_v8$M_oof, gam_c = oof_gam_c),
                      cbind(res_v8$M_test, gam_c = tst_gam_c),
                      "v8 + GAM Tweedie limpio")
e_pr   <- eval_nested(cbind(res_v8$M_oof, ridge_p = oof_pois_r),
                      cbind(res_v8$M_test, ridge_p = tst_pois_r),
                      "v8 + Ridge Poisson acotado")
e_both <- eval_nested(cbind(res_v8$M_oof, gam_c = oof_gam_c, ridge_p = oof_pois_r),
                      cbind(res_v8$M_test, gam_c = tst_gam_c, ridge_p = tst_pois_r),
                      "v8 + GAM limpio + Ridge Poisson")

cat("\n=== CHEQUEO DE EXTREMOS Y MÁXIMOS EN TEST ===\n")
cat(sprintf("Max en TEST | v6: %.0f | v8: %.0f | v8+GAM_c: %.0f | v8+RidgeP: %.0f | v8+Ambos: %.0f\n",
            max(sub_v6), max(e_base$test), max(e_gc$test), max(e_pr$test), max(e_both$test)))

test_feat %>%
  mutate(
    v6        = round(sub_v6, 1),
    v8        = round(e_base$test, 1),
    gam_c     = round(tst_gam_c, 1),
    ridge_p   = round(tst_pois_r, 1),
    v8_gam_c  = round(e_gc$test, 1),
    v8_ridgeP = round(e_pr$test, 1)
  ) %>%
  filter(ID %in% c("VIAJE_007471", "VIAJE_006962", "VIAJE_007072", "VIAJE_006958", "VIAJE_007187", "VIAJE_007041")) %>%
  select(ID, NPERNOC, PAISDEST, v6, v8, gam_c, ridge_p, v8_gam_c, v8_ridgeP) %>%
  print(width = 160)

# CHECKEO RÁPIDO

# 1. Victorias fold por fold frente a v8 (buscamos >= 7 de 10 folds)
comp_f <- tibble(
  fold    = 1:K_FOLDS,
  v8      = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], e_base$oof[folds == f]), 2)),
  gam_c   = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], e_gc$oof[folds == f]), 2)),
  ridge_p = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], e_pr$oof[folds == f]), 2)),
  ambos   = sapply(1:K_FOLDS, function(f) round(rmse_fn(y_train[folds == f], e_both$oof[folds == f]), 2))
)
cat("=== RMSE POR FOLD (v8 vs candidatos v9) ===\n")
print(comp_f)
cat(sprintf("Folds ganados vs v8 | v8+GAM_c: %d/10 | v8+RidgeP: %d/10 | v8+Ambos: %d/10\n\n",
            sum(comp_f$gam_c < comp_f$v8),
            sum(comp_f$ridge_p < comp_f$v8),
            sum(comp_f$ambos < comp_f$v8)))

# 2. Calibración en cola alta (pred - y): ¿RidgeP vuelve a sesgar >1800 € hacia abajo?
cat("=== SESGO (pred - y) Y RMSE EN COLA ALTA (tramos 1800-2800 y >2800) ===\n")
cands <- list(v8 = e_base$oof, v8_gam_c = e_gc$oof, v8_ridgeP = e_pr$oof, v8_ambos = e_both$oof)
map_dfr(names(cands), function(nm) {
  p <- cands[[nm]]
  tibble(y = y_train, p = p) %>%
    filter(p > 1800) %>%
    mutate(tramo = if_else(p > 2800, ">2800", "1800-2800")) %>%
    group_by(tramo) %>%
    summarise(modelo = nm, n = n(), sesgo = round(mean(p - y), 1),
              rmse = round(sqrt(mean((y - p)^2)), 1), .groups = "drop")
}) %>%
  arrange(tramo, rmse) %>%
  print(n = 12)

# 3. Diferencia media por tramo de TEST frente a v6 (175.66 €)
cat("\n=== DIFERENCIA MEDIA EN TEST vs v6 (175.66 €) ===\n")
tibble(v6 = sub_v6, gam_c = e_gc$test, ridge_p = e_pr$test, ambos = e_both$test) %>%
  mutate(tramo = cut(v6, c(-Inf, 300, 800, 1500, 2500, Inf),
                     labels = c("<=300", "300-800", "800-1500", "1500-2500", ">2500"))) %>%
  group_by(tramo) %>%
  summarise(
    n         = n(),
    d_gam_c   = round(mean(gam_c - v6), 1),
    d_ridge_p = round(mean(ridge_p - v6), 1),
    d_ambos   = round(mean(ambos - v6), 1),
    .groups   = "drop"
  ) %>% print()

# 4. Exportación verificada de los dos candidatos principales
export_sub <- function(pred_vec, ruta) {
  write.csv(tibble(ID = test_feat$ID, GASTOFI_TOTAL = round(pred_vec, 2)),
            ruta, row.names = FALSE, quote = FALSE)
  chk <- read.csv(ruta)
  stopifnot(identical(names(chk), c("ID", "GASTOFI_TOTAL")),
            nrow(chk) == n_te, sum(is.na(chk$GASTOFI_TOTAL)) == 0)
  message("Exportado OK: ", ruta)
}

export_sub(e_gc$test,   "submissions/submission_v9_gam.csv")
export_sub(e_pr$test,   "submissions/submission_v9_ridgeP.csv")
export_sub(e_both$test, "submissions/submission_v9_ambos.csv")


# DATA LEAKAGE?

library(dplyr)

tr <- readRDS("data/processed/train_features.rds")
te <- readRDS("data/processed/test_features.rds")

# 1. ¿El número de ID guarda orden temporal/estructural con el gasto o con test?
tr_id <- as.integer(gsub("\\D", "", tr$ID))
te_id <- as.integer(gsub("\\D", "", te$ID))

cat(sprintf("Rango ID train: %d - %d | Rango ID test: %d - %d\n",
            min(tr_id), max(tr_id), min(te_id), max(te_id)))
cat(sprintf("Correlación ID numérico vs GASTOFI_TOTAL: %.4f\n",
            cor(tr_id, tr$GASTOFI_TOTAL)))

# 2. ¿Hay viajeros del mismo hogar/perfil exacto compartidos entre train y test?
clave_hogar <- intersect(
  c("CCAA_RESIDENCIA", "MH", "EDAD", "SEXO", "NIVELEST", "SITPROF", "TIPHOGAR", "INGR_HOG"),
  names(tr)
)
tr_k <- tr %>% unite("k", all_of(clave_hogar), sep = "|") %>% pull(k)
te_k <- te %>% unite("k", all_of(clave_hogar), sep = "|") %>% pull(k)
cat(sprintf("Filas de test con perfil sociodemográfico exacto en train: %d / %d (%.1f%%)\n",
            sum(te_k %in% tr_k), nrow(te), 100 * mean(te_k %in% tr_k)))


# ÚLTIMA COMPROBACIÓN


# COMPROBACIÓN

library(dplyr)
library(tidyr)

tr     <- readRDS("data/processed/train_features.rds")
te     <- readRDS("data/processed/test_features.rds")
res_v8 <- readRDS("data/processed/resultados_ensamble_v8.rds")

# 1. ¿Son categorías gruesas o perfiles realmente finos?
clave_hogar <- intersect(
  c("CCAA_RESIDENCIA", "MH", "EDAD", "SEXO", "NIVELEST", "SITPROF",
    "TIPHOGAR", "INGR_HOG", "VIVSEC", "PAISNAC", "ESTCIV", "TAMAMU"),
  names(tr)
)
cat("Columnas sociodemográficas disponibles y su nº de niveles únicos en train:\n")
print(sapply(tr[clave_hogar], function(x) length(unique(x))))

tr_k <- tr %>% unite("k", all_of(clave_hogar), sep = "|", remove = FALSE) %>% pull(k)
te_k <- te %>% unite("k", all_of(clave_hogar), sep = "|", remove = FALSE) %>% pull(k)

cat(sprintf("\nPerfiles únicos en train: %d / %d | Coincidencias exactas test -> train: %d / %d (%.1f%%)\n",
            length(unique(tr_k)), nrow(tr), sum(te_k %in% tr_k), nrow(te), 100 * mean(te_k %in% tr_k)))

# 2. Prueba de fuego: ¿correlacionan los residuos de v8 entre viajes del MISMO perfil (LOO)?
df_check <- tibble(
  k      = tr_k,
  k_dest = paste(tr_k, tr$PAISDEST, tr$PROVDEST, tr$ALOJAPRIN, sep = "|"),
  y      = tr$GASTOFI_TOTAL,
  pred   = res_v8$oof,
  res    = y - pred
)

eval_loo <- function(df, col_grp, etiqueta) {
  d <- df %>%
    group_by(.data[[col_grp]]) %>%
    mutate(
      n_grp   = n(),
      loo_res = if_else(n_grp > 1, (sum(res) - res) / (n_grp - 1), NA_real_)
    ) %>%
    ungroup() %>%
    filter(n_grp > 1)
  
  r_cor <- cor(d$res, d$loo_res)
  # Regresión simple res ~ loo_res para ver cuánto bajaría el RMSE global si tuviera señal
  b <- coef(lm(res ~ 0 + loo_res, data = d))[1]
  pred_adj <- df$pred
  idx <- which(df[[col_grp]] %in% d[[col_grp]])
  # Recálculo exacto LOO sobre todo train
  loo_all <- df %>%
    group_by(.data[[col_grp]]) %>%
    mutate(loo_res = if_else(n() > 1, (sum(res) - res) / (n() - 1), 0)) %>%
    pull(loo_res)
  
  rmse_base <- sqrt(mean((df$y - df$pred)^2))
  rmse_adj  <- sqrt(mean((df$y - (df$pred + b * loo_all))^2))
  
  cat(sprintf("%-28s | filas n>=2: %4d | cor(res, loo_res): %+.4f | beta: %.3f | RMSE: %.3f -> %.3f €\n",
              etiqueta, nrow(d), r_cor, b, rmse_base, rmse_adj))
}

cat("\n=== TEST DE SEÑAL RESIDUAL INTRA-PERFIL (Leave-One-Out) ===\n")
eval_loo(df_check, "k",      "Mismo perfil sociodem.")
eval_loo(df_check, "k_dest", "Mismo perfil + destino/aloj.")

# 3. ¿Cuántas filas de test comparten perfil + destino/alojamiento exacto con train?
te_kd <- paste(te_k, te$PAISDEST, te$PROVDEST, te$ALOJAPRIN, sep = "|")
cat(sprintf("\nTest con mismo perfil + mismo destino/aloj. en train: %d / %d (%.1f%%)\n",
            sum(te_kd %in% df_check$k_dest), nrow(te), 100 * mean(te_kd %in% df_check$k_dest)))


# PARTE 2

library(dplyr)
library(tidyr)

tr     <- readRDS("data/processed/train_features.rds")
te     <- readRDS("data/processed/test_features.rds")
res_v8 <- readRDS("data/processed/resultados_ensamble_v8.rds")

clave_hogar <- intersect(
  c("CCAA_RESIDENCIA", "MH", "EDAD", "SEXO", "NIVELEST", "SITPROF",
    "TIPHOGAR", "INGR_HOG", "VIVSEC", "PAISNAC", "TAMAMU"),
  names(tr)
)

tr_k <- tr %>% unite("k", all_of(clave_hogar), sep = "|", remove = FALSE) %>% pull(k)
te_k <- te %>% unite("k", all_of(clave_hogar), sep = "|", remove = FALSE) %>% pull(k)

df_check <- tibble(
  ID     = tr$ID,
  NPERNOC = tr$NPERNOC,
  PAISDEST = tr$PAISDEST,
  k      = tr_k,
  k_dest = paste(tr_k, tr$PAISDEST, tr$PROVDEST, tr$ALOJAPRIN, sep = "|"),
  k_trip = paste(tr_k, tr$PAISDEST, tr$PROVDEST, tr$ALOJAPRIN, tr$NPERNOC, tr$TRANSPRIN, sep = "|"),
  y      = tr$GASTOFI_TOTAL,
  pred   = res_v8$oof,
  res    = y - pred
)

te_kd <- paste(te_k, te$PAISDEST, te$PROVDEST, te$ALOJAPRIN, sep = "|")
te_kt <- paste(te_k, te$PAISDEST, te$PROVDEST, te$ALOJAPRIN, te$NPERNOC, te$TRANSPRIN, sep = "|")

eval_loo <- function(df, col_grp, te_vec, etiqueta) {
  d_all <- df %>%
    group_by(.data[[col_grp]]) %>%
    mutate(
      n_grp   = n(),
      loo_res = if (n() > 1) (sum(res) - res) / (n() - 1) else 0,
      loo_y   = if (n() > 1) (sum(y)   - y)   / (n() - 1) else NA_real_
    ) %>%
    ungroup()
  
  d_rep <- d_all %>% filter(n_grp > 1)
  r_cor <- cor(d_rep$res, d_rep$loo_res)
  b     <- coef(lm(res ~ 0 + loo_res, data = d_rep))[1]
  
  rmse_base <- sqrt(mean((d_all$y - d_all$pred)^2))
  rmse_adj  <- sqrt(mean((d_all$y - (d_all$pred + b * d_all$loo_res))^2))
  rmse_sub_b <- sqrt(mean((d_rep$y - d_rep$pred)^2))
  rmse_sub_a <- sqrt(mean((d_rep$y - (d_rep$pred + b * d_rep$loo_res))^2))
  pct_te     <- 100 * mean(te_vec %in% df[[col_grp]])
  
  cat(sprintf(
    "%-26s | tr n>=2: %4d | te match: %4d (%.1f%%) | cor: %+.4f | beta: %.3f | Sub RMSE: %.1f->%.1f | Global: %.3f->%.3f €\n",
    etiqueta, nrow(d_rep), sum(te_vec %in% df[[col_grp]]), pct_te,
    r_cor, b, rmse_sub_b, rmse_sub_a, rmse_base, rmse_adj
  ))
}

cat("=== TEST DE SEÑAL RESIDUAL INTRA-PERSONA (Leave-One-Out sobre residuos v8) ===\n")
eval_loo(df_check, "k",      te_k,  "1) Mismo perfil (11 cols)")
eval_loo(df_check, "k_dest", te_kd, "2) + destino/prov/aloj")
eval_loo(df_check, "k_trip", te_kt, "3) + noches y transporte")

# Ejemplos reales de parejas con mismo perfil + destino/alojamiento y gasto > 800 €
cat("\n=== EJEMPLOS DE VIAJES DEL MISMO PERFIL + DESTINO EN TRAIN (y > 800 €) ===\n")
df_check %>%
  group_by(k_dest) %>%
  filter(n() >= 2, max(y) > 800) %>%
  arrange(k_dest, NPERNOC) %>%
  mutate(grp_id = cur_group_id()) %>%
  ungroup() %>%
  select(grp_id, ID, NPERNOC, PAISDEST, y, pred, res) %>%
  mutate(pred = round(pred, 1), res = round(res, 1)) %>%
  head(16) %>%
  print(n = 16)







# 1. En train: ¿qué % de parejas k_trip tienen EXACTAMENTE el mismo gasto (diferencia < 1 €)?
clones_tr <- df_check %>%
  group_by(k_trip) %>%
  filter(n() >= 2) %>%
  summarise(
    n = n(),
    rango_y = max(y) - min(y),
    media_y = mean(y),
    .groups = "drop"
  )
cat(sprintf("Grupos k_trip en train: %d | Con rango de gasto < 1 € (clones exactos): %d (%.1f%%) | Max gasto en clones: %.0f €\n\n",
            nrow(clones_tr), sum(clones_tr$rango_y < 1),
            100 * mean(clones_tr$rango_y < 1), max(clones_tr$media_y)))

# 2. En test: ¿cuántos de los 230 k_trip y 304 k_dest son viajes caros (pred v8 > 800 €)?
te_info <- tibble(
  ID     = te$ID,
  NPERNOC = te$NPERNOC,
  PAISDEST = te$PAISDEST,
  ALOJAPRIN = te$ALOJAPRIN,
  k_dest = te_kd,
  k_trip = te_kt,
  pred_v8 = round(res_v8$pred, 1)
) %>%
  left_join(
    df_check %>% group_by(k_trip) %>% summarise(n_tr_trip = n(), y_tr_trip = round(mean(y), 1), .groups = "drop"),
    by = "k_trip"
  ) %>%
  left_join(
    df_check %>% group_by(k_dest) %>% summarise(n_tr_dest = n(), ratio_tr_dest = round(mean(y / pred), 3), .groups = "drop"),
    by = "k_dest"
  )

cat(sprintf("En TEST con pred_v8 > 800 € | Coincidencia k_trip: %d | Coincidencia k_dest: %d\n",
            sum(!is.na(te_info$y_tr_trip) & te_info$pred_v8 > 800),
            sum(!is.na(te_info$ratio_tr_dest) & te_info$pred_v8 > 800)))

cat("\n=== VIAJES CAROS DE TEST (pred_v8 > 800 €) CON CLON EXACTO (k_trip) EN TRAIN ===\n")
te_info %>%
  filter(!is.na(y_tr_trip), pred_v8 > 800) %>%
  arrange(desc(pred_v8)) %>%
  select(ID, NPERNOC, PAISDEST, pred_v8, n_tr_trip, y_tr_trip) %>%
  print(n = 20, width = 140)

cat("\n=== VIAJES CAROS DE TEST (pred_v8 > 1200 €) CON MISMO PERFIL+DESTINO (k_dest) EN TRAIN ===\n")
te_info %>%
  filter(is.na(y_tr_trip), !is.na(ratio_tr_dest), pred_v8 > 1200) %>%
  arrange(desc(pred_v8)) %>%
  select(ID, NPERNOC, PAISDEST, pred_v8, n_tr_dest, ratio_tr_dest) %>%
  print(n = 20, width = 140)

