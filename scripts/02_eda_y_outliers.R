# ==============================================================================
# 02_eda_y_outliers.R — EDA de la variable objetivo y análisis de outliers
# ==============================================================================

source("scripts/00_setup.R")

train <- readRDS("data/processed/datos_train_limpio.rds")

# ------------------------------------------------------------------------------
# 1. Resumen estadístico de la variable objetivo (GASTOFI_TOTAL)
# ------------------------------------------------------------------------------
resumen_target <- train %>%
  summarise(
    n         = n(),
    min       = min(GASTOFI_TOTAL),
    negativos = sum(GASTOFI_TOTAL < 0),
    ceros     = sum(GASTOFI_TOTAL == 0),
    pct_ceros = round(mean(GASTOFI_TOTAL == 0) * 100, 2),
    media     = round(mean(GASTOFI_TOTAL), 2),
    mediana   = round(median(GASTOFI_TOTAL), 2),
    sd        = round(sd(GASTOFI_TOTAL), 2),
    p90       = quantile(GASTOFI_TOTAL, 0.90),
    p95       = quantile(GASTOFI_TOTAL, 0.95),
    p99       = quantile(GASTOFI_TOTAL, 0.99),
    max       = max(GASTOFI_TOTAL)
  )

print(resumen_target)

# ------------------------------------------------------------------------------
# 2. Comparación visual: escala original vs. log1p(GASTOFI_TOTAL)
# ------------------------------------------------------------------------------
p1 <- ggplot(train, aes(x = GASTOFI_TOTAL)) +
  geom_histogram(bins = 60, fill = "#2b5c8f", color = "white", alpha = 0.9) +
  geom_vline(aes(xintercept = median(GASTOFI_TOTAL)), color = "red", linetype = "dashed") +
  labs(
    title = "Distribución Original (Euros)",
    subtitle = "Línea roja = Mediana",
    x = "GASTOFI_TOTAL (€)", y = "Frecuencia"
  ) +
  theme_minimal()

p2 <- ggplot(train, aes(x = log1p(GASTOFI_TOTAL))) +
  geom_histogram(bins = 60, fill = "#2e8b57", color = "white", alpha = 0.9) +
  geom_vline(aes(xintercept = median(log1p(GASTOFI_TOTAL))), color = "red", linetype = "dashed") +
  labs(
    title = "Transformación log1p(GASTOFI_TOTAL)",
    subtitle = "Escala simétrica para diagnóstico",
    x = "log(1 + GASTOFI_TOTAL)", y = "Frecuencia"
  ) +
  theme_minimal()

print(p1 + p2)

# ------------------------------------------------------------------------------
# 3. Inspección de extremos (Top 1% más caro) y relación con pernoctaciones
# ------------------------------------------------------------------------------
umbral_p99 <- quantile(train$GASTOFI_TOTAL, 0.99)

outliers_extremos <- train %>%
  filter(GASTOFI_TOTAL > umbral_p99) %>%
  arrange(desc(GASTOFI_TOTAL)) %>%
  select(GASTOFI_TOTAL, NPERNOC, PAISDEST, CCAADEST, ALOJAPRIN, NESTR_PPAL, TRANSPRIN, PAQUETE, VIAJA_SOLO)

cat("\n--- Top 15 viajes más caros (Percentil 99) ---\n")
print(head(outliers_extremos, 15))

p_scatter <- ggplot(train, aes(x = NPERNOC, y = GASTOFI_TOTAL)) +
  geom_point(color = "#2b5c8f", size = 1.8, alpha = 0.5) +
  labs(
    title = "Pernoctaciones vs. Gasto Total",
    x = "Número de pernoctaciones (NPERNOC)",
    y = "GASTOFI_TOTAL (€)"
  ) +
  theme_minimal()

print(p_scatter)

# ------------------------------------------------------------------------------
# 4. Detección univariante (IQR) y multivariante (Isolation Forest)
# ------------------------------------------------------------------------------
# A. Regla IQR sobre GASTOFI_TOTAL
q1 <- quantile(train$GASTOFI_TOTAL, 0.25)
q3 <- quantile(train$GASTOFI_TOTAL, 0.75)
iqr_val <- q3 - q1
n_outliers_iqr <- sum(train$GASTOFI_TOTAL < (q1 - 1.5 * iqr_val) | train$GASTOFI_TOTAL > (q3 + 1.5 * iqr_val))
cat(sprintf("\nOutliers univariantes por IQR (1.5x): %d (%.1f%%)\n",
            n_outliers_iqr, 100 * n_outliers_iqr / nrow(train)))

# B. Isolation Forest sobre variables numéricas continuas
df_num <- train %>%
  select(where(is.numeric), -any_of("GRADO_SATISF_NA"))

set.seed(123)
iso_model <- isolation.forest(df_num, ntrees = 100, nthreads = 1)
iso_score <- predict(iso_model, df_num)
umbral_iso <- quantile(iso_score, 0.95)

train_iso <- train %>%
  mutate(iso_score = iso_score, iso_outlier = iso_score > umbral_iso)

cat("Conteo Isolation Forest (Top 5% anomalías):\n")
print(table(train_iso$iso_outlier))

# Conclusión técnica:
# No hay negativos ni ceros. Los extremos corresponden a viajes largos, al extranjero
# o de alta gama. DECISIÓN: No se eliminan ni winsorizan; se modelan con pérdida
# Tweedie en el pipeline predictivo (script 04).
message("02_eda_y_outliers completado.")