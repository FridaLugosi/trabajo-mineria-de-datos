# 1. ¿Qué viajes tienen NA en GRADO_SATISF / FIDELIDAD_DEST? (36.6%)
tr_raw %>%
  group_by(TIPOVIAJ) %>%
  summarise(n = n(), pct_na_satisf = round(100 * mean(is.na(GRADO_SATISF)), 1), .groups = "drop") %>%
  arrange(desc(pct_na_satisf)) %>% print()

tr_raw %>%
  group_by(ALOJAPRIN) %>%
  summarise(n = n(), pct_na_satisf = round(100 * mean(is.na(GRADO_SATISF)), 1), .groups = "drop") %>%
  arrange(desc(pct_na_satisf)) %>% print(n = 20)

# 2. Valores exactos de ANT_* (comprobar que map_antelacion() no pierde ninguno)
list(
  ANT_ALOJA  = sort(unique(na.omit(tr_raw$ANT_ALOJA))),
  ANT_TRANSP = sort(unique(na.omit(tr_raw$ANT_TRANSP))),
  ANT_PAQ    = sort(unique(na.omit(tr_raw$ANT_PAQ)))
)

# 3. Las filas con PAQUETE == "Sí" donde falta ANT_PAQ
tr_raw %>%
  filter(PAQUETE == "Sí", is.na(ANT_PAQ)) %>%
  count(PAQ_ALOJA, PAQ_TRANSP, GASTO_PAQ)



# Confirmar filtro exacto de GRADO_SATISF por MOTIV y qué significa "No procede" en gasto
tr_raw %>%
  group_by(MOTIV) %>%
  summarise(n = n(), pct_na_satisf = round(100 * mean(is.na(GRADO_SATISF)), 1), .groups = "drop") %>%
  arrange(desc(pct_na_satisf)) %>% print(n = 25)

tr_raw %>%
  filter(ANT_ALOJA == "No procede" | is.na(ANT_ALOJA)) %>%
  mutate(estado_ant = replace_na(ANT_ALOJA, "NA_raw")) %>%
  group_by(estado_ant, GASTO_ALOJA) %>%
  summarise(n = n(), media_gasto = round(mean(GASTOFI_TOTAL), 1), .groups = "drop") %>% print()












# A) Viajes muy largos en TEST (> 60 noches): ¿son gratis o de pago?
te_raw %>%
  filter(NPERNOC > 60) %>%
  arrange(desc(NPERNOC)) %>%
  select(ID, NPERNOC, PAISDEST, CCAADEST, ALOJAPRIN, GASTO_ALOJA, TRANSPRIN, PAQUETE, TIPOVIAJ) %>%
  print(n = 30)

# B) Comparar con los viajes > 60 noches en TRAIN (y cuánto gastaron)
tr_raw %>%
  filter(NPERNOC > 60) %>%
  arrange(desc(NPERNOC)) %>%
  select(ID, GASTOFI_TOTAL, NPERNOC, PAISDEST, ALOJAPRIN, GASTO_ALOJA, TRANSPRIN) %>%
  print(n = 30)

# C) Edad real de los 37 NAs en RELAECON / NIVELEST / SITPROF
raw_all %>%
  filter(is.na(RELAECON)) %>%
  count(EDAD, NIVELEST, SITPROF) %>%
  print()

# D) Bloque 5 corregido con MH (si aún no lo corriste)
demo_cols <- c("CCAA_RESIDENCIA", "EDAD", "SEXO", "MH", "INGR_HOG", "NIVELEST", "RELAECON", "SITPROF")
perfiles_tr <- tr_raw %>% select(all_of(demo_cols)) %>% distinct() %>% nrow()
perfiles_te <- te_raw %>% select(all_of(demo_cols)) %>% distinct() %>% nrow()
solape <- inner_join(
  tr_raw %>% select(all_of(demo_cols)) %>% distinct(),
  te_raw %>% select(all_of(demo_cols)) %>% distinct(),
  by = demo_cols
) %>% nrow()
cat(sprintf("Perfiles demográficos únicos: train=%d/%d | test=%d/%d | solape=%d\n",
            perfiles_tr, nrow(tr_raw), perfiles_te, nrow(te_raw), solape))




# ------------------------------------------------------------------------------
# 1. Bloque 6 pendiente: Adversarial Validation (TRAIN vs. TEST)
# ------------------------------------------------------------------------------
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

cat(sprintf("\nAUC Adversarial Validation: %.4f (0.50 = split aleatorio; >0.60 = shift real)\n", auc_adv))
print(head(lgb.importance(mod_adv), 10))

# ------------------------------------------------------------------------------
# 2. Rango numérico de IDs (¿split secuencial o aleatorio?)
# ------------------------------------------------------------------------------
id_tr <- as.integer(gsub("\\D", "", tr_raw$ID))
id_te <- as.integer(gsub("\\D", "", te_raw$ID))
cat(sprintf("\nRango IDs | Train: %d..%d (mediana %.0f) | Test: %d..%d (mediana %.0f)\n",
            min(id_tr), max(id_tr), median(id_tr), min(id_te), max(id_te), median(id_te)))

# ------------------------------------------------------------------------------
# 3. Contradicciones ALOJAPRIN gratuito vs. GASTO_ALOJA == "Sí" (en train)
# ------------------------------------------------------------------------------
aloj_gratuitos <- c(
  "Vivienda en propiedad",
  "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
  "Viviendas intercambiadas",
  "Viviendas de uso compartido (multipropiedad)",
  "Otros alojamientos no de mercado"
)

cat("\nGasto medio según ALOJAPRIN gratuito/pago cruzado con GASTO_ALOJA:\n")
tr_raw %>%
  mutate(aloj_grat = ALOJAPRIN %in% aloj_gratuitos) %>%
  group_by(aloj_grat, GASTO_ALOJA) %>%
  summarise(n = n(), media = round(mean(GASTOFI_TOTAL), 1),
            mediana = round(median(GASTOFI_TOTAL), 1), .groups = "drop") %>%
  print()

# ------------------------------------------------------------------------------
# 4. Chequeo rápido de las candidatas a mediador/collider vs. GASTOFI_TOTAL
# ------------------------------------------------------------------------------
cat("\nGasto medio por cada flag GASTO_* (solo train):\n")
gasto_flags <- grep("^GASTO_", cols_comunes, value = TRUE)
map_dfr(gasto_flags, function(v) {
  tr_raw %>%
    group_by(valor = replace_na(.data[[v]], "NA")) %>%
    summarise(var = v, n = n(), media = round(mean(GASTOFI_TOTAL), 1), .groups = "drop")
}) %>% print(n = 30)

