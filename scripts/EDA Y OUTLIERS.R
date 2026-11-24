library(tidyverse)
library(patchwork) # Si no lo tienes, puedes imprimir p1 y p2 por separado

# Asegúrate de trabajar solo con el conjunto de entrenamiento
# train <- datos_limpios %>% filter(!is.na(GASTOFI_TOTAL))

# 1. Estadísticos básicos, ceros y cuantiles detallados
resumen_target <- train %>%
  summarise(
    n = n(),
    min = min(GASTOFI_TOTAL),
    negativos = sum(GASTOFI_TOTAL < 0),
    ceros = sum(GASTOFI_TOTAL == 0),
    pct_ceros = round(mean(GASTOFI_TOTAL == 0) * 100, 2),
    media = mean(GASTOFI_TOTAL),
    mediana = median(GASTOFI_TOTAL),
    sd = sd(GASTOFI_TOTAL),
    p90 = quantile(GASTOFI_TOTAL, 0.90),
    p95 = quantile(GASTOFI_TOTAL, 0.95),
    p99 = quantile(GASTOFI_TOTAL, 0.99),
    max = max(GASTOFI_TOTAL)
  )

print(resumen_target)

# 2. Comparación visual: Escala original vs. log1p(GASTOFI_TOTAL)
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
    subtitle = "Mucho más simétrica y manejable",
    x = "log(1 + GASTOFI_TOTAL)", y = "Frecuencia"
  ) +
  theme_minimal()

p1 + p2

# 3. Inspección de viajes con gasto 0 (¿Tienen sentido lógico?)
train %>%
  filter(GASTOFI_TOTAL == 0) %>%
  select(NPERNOC, ALOJAPRIN, TRANSPRIN, PAGO_ALOJA, PAGO_TRANS, PAGO_MANUT, MOTIV) %>%
  head(15)

# 4. Inspección de outliers extremos (Top 1% más caros)
umbral_p99 <- quantile(train$GASTOFI_TOTAL, 0.99)

outliers_extremos <- train %>%
  filter(GASTOFI_TOTAL > umbral_p99) %>%
  arrange(desc(GASTOFI_TOTAL)) %>%
  select(GASTOFI_TOTAL, NPERNOC, PAISDEST, CCAADEST, ALOJAPRIN, NESTR_PPAL, TRANSPRIN, PAQUETE, VIAJA_SOLO)

print(head(outliers_extremos, 20))

#La conclusiones que sacamos es que el EDA de la variable respuesta nos ha dicho que no hay valores negativos y que no hay viajes que cuesten 0 eurosq hemos vsito que hay una fuerte asimetria positiva con una cola larga a la derecha, los outliers són reales, ya que los viajes que son muy caros son vaijes que logicamente son caros viajes muy largos muy lejos... Los errores en la cola derecha por culpa del RMSE pesan muchopor eso es necesario utilizar el LOG(GASTOFI_TOTAL)