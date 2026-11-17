#1. Agrupar niveles con frecuencia muy baja (Categóricas)
#Aqui miramos que niveles tiene freq min de un nivel nivel mas raro
library(tidyverse)

train <- readRDS("datos_train_limpio.rds")
test  <- readRDS("datos_test_limpio.rds")

# Unimos temporalmente para que los niveles y nuevas variables sean idénticos en ambos
datos <- bind_rows(
  train %>% mutate(df_type = "train"),
  test  %>% mutate(df_type = "test")
)

# 1. Detectamos todas las categóricas (texto o factor) quitando ID, target y df_type
vars_cat <- datos %>% 
  select(where(~ is.character(.) || is.factor(.)), -any_of(c("ID", "GASTOFI_TOTAL", "df_type"))) %>% 
  names()

# 2. Sacamos el resumen de niveles y frecuencias mínimas
resumen_niveles <- map_dfr(vars_cat, function(v) {
  conteos <- table(datos[[v]])
  tibble(
    variable = v,
    n_niveles = length(conteos),
    min_freq = min(conteos),
    nivel_mas_raro = names(which.min(conteos))
  )
}) %>% 
  arrange(min_freq, desc(n_niveles))

print(resumen_niveles, n = Inf)

# 1. Agrupación automática en geográficas (niveles con menos de 20 viajes -> "Otros")
datos <- datos %>%
  mutate(
    PROVDEST = fct_lump_min(as.factor(PROVDEST), min = 20, other_level = "Otros"),
    CCAADEST = fct_lump_min(as.factor(CCAADEST), min = 20, other_level = "Otros")
  )

# 2. Inspeccionamos las 7 variables clave con niveles raros para agruparlas con lógica de gasto
vars_inspeccionar <- c("MOTIV", "TRANSPRIN", "ALOJAPRIN", "TIPOVIAJ", 
                       "NESTR_PPAL", "ANT_PAQ", "RESERV_TRANSP")

for (v in vars_inspeccionar) {
  cat("\n==============================\nVARIABLE:", v, "\n")
  datos %>% count(.data[[v]], sort = TRUE) %>% print(n = Inf)
}

#Miramos las correlaciones para juntar variables 

library(tidyverse)

# Quitamos ID, target y df_type para mirar SOLO predictoras entre sí
pred <- datos %>% select(-any_of(c("ID", "GASTOFI_TOTAL", "df_type")))

# ==============================================================================
# 1. NUMÉRICAS + BINARIAS ("Sí"/"No") -> Correlación de Spearman
# ==============================================================================
num_bin <- pred %>%
  mutate(across(where(~ is.character(.) || is.factor(.)), 
                ~ ifelse(. == "Sí", 1, ifelse(. == "No", 0, NA)))) %>%
  select(where(is.numeric)) %>%
  select(where(~ sum(!is.na(.)) > 100))

cor_mat <- cor(num_bin, use = "pairwise.complete.obs", method = "spearman")

pares_num <- as.data.frame(as.table(cor_mat)) %>%
  filter(Var1 != Var2) %>%
  mutate(par = paste(pmin(as.character(Var1), as.character(Var2)),
                     pmax(as.character(Var1), as.character(Var2)), sep = "  <-->  ")) %>%
  distinct(par, .keep_all = TRUE) %>%
  filter(abs(Freq) >= 0.45) %>%
  arrange(desc(abs(Freq))) %>%
  select(par, r_spearman = Freq)

cat("=== PARES NUMÉRICOS / BINARIOS CON |r| >= 0.45 ===\n")
print(pares_num, n = Inf)

# ==============================================================================
# 2. TODAS LAS CATEGÓRICAS -> V de Cramér (0 = independientes, 1 = idénticas)
# ==============================================================================
cramers_v <- function(x, y) {
  tbl <- table(x, y)
  chi2 <- suppressWarnings(chisq.test(tbl, correct = FALSE)$statistic)
  n <- sum(tbl)
  k <- min(nrow(tbl) - 1, ncol(tbl) - 1)
  if (k == 0) return(NA_real_)
  as.numeric(sqrt(chi2 / (n * k)))
}

vars_cat <- pred %>% select(where(~ is.character(.) || is.factor(.))) %>% names()

pares_cat <- combn(vars_cat, 2, simplify = FALSE) %>%
  map_dfr(function(p) {
    tibble(
      var1 = p[1],
      var2 = p[2],
      cramer_v = cramers_v(pred[[p[1]]], pred[[p[2]]])
    )
  }) %>%
  filter(cramer_v >= 0.65) %>%
  arrange(desc(cramer_v))

cat("\n=== PARES CATEGÓRICOS CON V DE CRAMÉR >= 0.65 ===\n")
print(pares_cat, n = Inf)


#Juntamos las variables acabadas en DEST Con este primer cambio has quitado 4 variables (CCAADEST, PROVDEST, PAISDEST, DESTESP) y has creado 2 (DESTINO_PROV y DESTINO_CCAA), así que tienes 2 columnas menos que al principio y toda la info de destino condensada.

datos <- datos %>%
  mutate(
    # 1. Nivel fino (Provincia en España + Continente si es extranjero) -> 100% de PROVDEST + PAISDEST
    DESTINO_PROV = case_when(
      PAISDEST == "España" ~ paste0("ESP_", PROVDEST),
      TRUE                 ~ paste0("EXT_", PAISDEST)
    ),
    # 2. Nivel grueso (Comunidad en España + Continente si es extranjero) -> útil por si alguna provincia tiene pocos casos
    DESTINO_CCAA = case_when(
      PAISDEST == "España" ~ paste0("ESP_", CCAADEST),
      TRUE                 ~ paste0("EXT_", PAISDEST)
    )
  ) %>%
  # Ahora sí puedes borrar las 4 originales porque toda su info está en esas dos
  select(-CCAADEST, -PROVDEST, -PAISDEST, -DESTESP)


#JUntamos ajolajamiento + estrellas

datos <- datos %>%
  mutate(
    ALOJAMIENTO_COMPLETO = case_when(
      ALOJAPRIN == "Hotel o apartahotel" ~ paste0("Hotel_", NESTR_PPAL),
      TRUE                               ~ as.character(ALOJAPRIN)
    )
  ) %>%
  select(-ALOJAPRIN, -NESTR_PPAL)

#Juntamos avio con low cost o no y tren con ave o no

datos <- datos %>%
  mutate(
    TRANSPORTE_COMPLETO = case_when(
      TRANSPRIN == "Transporte aéreo" & LOW_COST == "Sí" ~ "Avion_LowCost",
      TRANSPRIN == "Transporte aéreo"                    ~ "Avion_Regular",
      TRANSPRIN == "Tren" & AVE == "Sí"                  ~ "Tren_AVE",
      TRANSPRIN == "Tren"                                ~ "Tren_Normal",
      TRUE                                               ~ as.character(TRANSPRIN)
    )
  ) %>%
  select(-TRANSPRIN, -LOW_COST, -AVE)

#Hemos visto que la correlacion v de creamer entre nacio i paisnacio diuen el mateix
datos <- datos %>%
  select(-PAISNACIO)

# Has borrado el duplicado GASTO_PAQ y resumido PAQUETE más las 4 columnas PAQ_* en TIENE_PAQUETE (0/1) y NUM_SERVICIOS_PAQ (contador de 0 a 4 según cuántos servicios incluye el paquete: transporte, alojamiento, comidas y actividades).


datos <- datos %>%
  mutate(
    # 1. Pasamos PAQUETE a binario limpio (1 = Sí, 0 = No / No sabe)
    TIENE_PAQUETE = ifelse(PAQUETE == "Sí", 1L, 0L),
    
    # 2. Contamos cuántos servicios incluye el paquete (de 0 a 4)
    NUM_SERVICIOS_PAQ = rowSums(
      across(c(PAQ_TRANSP, PAQ_ALOJA, PAQ_COMBEB, PAQ_ACT), ~ . == "Sí"),
      na.rm = TRUE
    )
  ) %>%
  # 3. Borramos las 6 columnas originales de texto
  select(-PAQUETE, -GASTO_PAQ, -PAQ_TRANSP, -PAQ_ALOJA, -PAQ_COMBEB, -PAQ_ACT)

#


datos <- datos %>%
  mutate(
    PERFIL_LABORAL = case_when(
      RELAECON == "Ocupado" ~ paste0("Ocupado_", SITPROF),
      TRUE                  ~ as.character(RELAECON)
    )
  ) %>%
  select(-RELAECON, -SITPROF, -URBA, -CONV)


# si paga alojamiento transporte o mautencio o sea 0 1 2 o 3

datos <- datos %>%
  mutate(
    NUM_PAGOS_PROPIOS = rowSums(
      across(c(PAGO_ALOJA, PAGO_TRANS, PAGO_MANUT), ~ str_detect(., "Informante")),
      na.rm = TRUE
    )
  ) %>%
  select(-PAGO_ALOJA, -PAGO_TRANS, -PAGO_MANUT)


# juntar todos con los uqe viaja

datos <- datos %>%
  mutate(
    GRUPO_VIAJE = case_when(
      VIAJA_SOLO == "Desconocido"   ~ "Desconocido",
      VIAJA_SOLO == "Sí"            ~ "Solo",
      VIAJA_COMPTRABAJO == "Sí"     ~ "Companeros_Trabajo",
      VIAJA_HIJOS == "Sí"           ~ "Familia_con_Hijos",
      VIAJA_PAREJA == "Sí" & VIAJA_AMIGOS == "No" & VIAJA_OTROSFAMILIARES == "No" ~ "Solo_Pareja",
      VIAJA_AMIGOS == "Sí"          ~ "Amigos_o_Mixto",
      VIAJA_OTROSFAMILIARES == "Sí" ~ "Otros_Familiares",
      TRUE                          ~ "Otros_Grupos"
    )
  ) %>%
  select(-starts_with("VIAJA_"))

#creem logaritme de npernoc

datos <- datos %>%
  mutate(LOG_NPERNOC = log1p(NPERNOC))


# creem la proporcio de menors al viatje i la porporcio del habitants que van al viatje (si va nomes 1 dels 4 integrants no podra gastarse tots els diners ja que te persones a casa que han de menjar)

datos <- datos %>%
  mutate(
    PROP_MENORS_VIATGE = ifelse(MIEMV > 0, MIEMV_15MENOS / MIEMV, 0),
    PROP_LLAR_VIATJA   = ifelse(MH > 0, MIEMV / MH, 1)
  )

#Perfecte, deixem estar aquelles ràtios i anem a INGR_HOG (ingressos mensuals nets de la llar) creuada amb MH (membres de la llar).

datos <- datos %>%
  mutate(
    INGR_HOG_NUM = case_when(
      INGR_HOG == "Hasta 999 euros"      ~ 750,
      INGR_HOG == "De 1000 a 1499 euros" ~ 1250,
      INGR_HOG == "De 1500 a 2499 euros" ~ 2000,
      INGR_HOG == "De 2500 a 3499 euros" ~ 3000,
      INGR_HOG == "De 3500 a 4999 euros" ~ 4250,
      INGR_HOG == "5000 euros o más"     ~ 6000,
      INGR_HOG == "No contesta"          ~ 2000
    ),
    RENDA_PER_CAPITA = INGR_HOG_NUM / MH
  )
