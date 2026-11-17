
# 1. Carga y unificación de datos
train <- read_csv("train.csv") %>% mutate(df_type = "train")
test <- read_csv("test.csv") %>% mutate(df_type = "test")

datos <- bind_rows(train, test)

library(tidyverse)
library(skimr)
library(visdat)

# 1. Carga mejorada (capturando blancos y "NA" como nulos)
train <- read_csv("train.csv", na = c("", "NA", " ", "N/A")) %>% mutate(df_type = "train")
test <- read_csv("test.csv", na = c("", "NA", " ", "N/A")) %>% mutate(df_type = "test")

datos <- bind_rows(train, test)

# 2. Vistazo general a la estructura (tipos de dato por columna)
glimpse(datos)

#Quitamos las variables que son un solo número

datos <- datos %>%
  select(-ANYO, -MES)

# 3. Resumen estadístico completo y recuento de NAs
# skim() te dará una tabla brutal con el % de NAs, medias, percentiles e incluso mini-histogramas
skim(datos)

#Los NA de viaja_ son de personas que se saltaron todo el bloque entero por lo tanto de se tranforman a desconocido

datos <- datos %>%
  mutate(
    # Transformamos los NA del bloque VIAJA_ en una nueva categoría
    across(starts_with("VIAJA_"), ~replace_na(.x, "Desconocido"))
  )
#Los NA de la variable PAQUETE han sido creador por culpa de que no han sido contestados es diferente a low_cost...
datos <- datos %>%
  mutate(PAQUETE = replace_na(PAQUETE, "Desconocido"))

#En nestr_ppal se pasan todos los NA a no aplica ya que solo hay NA's cuando no duerme en hoteles o apartahotel pasa lo mismo en low_cost si no coje avion es no aplica AVE es igual


# el questionario solo pregunta quien pago si es un viaje de trabajo
datos <- datos %>%
  mutate(
    NESTR_PPAL = replace_na(NESTR_PPAL, "No aplica"),
    LOW_COST = replace_na(LOW_COST, "No aplica"),
    AVE = replace_na(AVE, "No aplica"),
    across(starts_with("PAQ_"), ~replace_na(.x, "No aplica"))
  )

#Hemos descubierto que esto solo se reponde si es un viaje de trabajo 

datos <- datos %>%
  mutate(
    # 1. ALOJAMIENTO
    PAGO_ALOJA = case_when(
      !is.na(PAGO_ALOJA) ~ PAGO_ALOJA,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_ALOJA == "No" ~ "No aplica",
      is.na(PAGO_ALOJA) ~ "Desconocido"
    ),
    
    # 2. TRANSPORTE
    PAGO_TRANS = case_when(
      !is.na(PAGO_TRANS) ~ PAGO_TRANS,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_TRANS == "No" ~ "No aplica",
      is.na(PAGO_TRANS) ~ "Desconocido"
    ),
    
    # 3. MANUTENCIÓN
    PAGO_MANUT = case_when(
      !is.na(PAGO_MANUT) ~ PAGO_MANUT,
      !TIPOVIAJ %in% c("Trabajo", "Desplazamiento al centro de trabajo") ~ "No aplica",
      GASTO_BAREST == "No" ~ "No aplica",
      is.na(PAGO_MANUT) ~ "Desconocido"
    )
  )
# El INE asume que si alguien viaja por un desplazamiento rutinario a su centro de trabajo, es imposible que lo haga contratando un paquete turístico.
datos <- datos %>%
  mutate(
    GASTO_PAQ = case_when(
      !is.na(GASTO_PAQ) ~ GASTO_PAQ,
      # Los 134 que van al centro de trabajo no gastan en paquetes turísticos
      TIPOVIAJ == "Desplazamiento al centro de trabajo" & is.na(GASTO_PAQ) ~ "No",
      
      # Por si hubiera algún otro NA despistado
      is.na(GASTO_PAQ) ~ "Desconocido"
    )
  )

datos <- datos %>%
  mutate(
    # 1. ANTELACIÓN DEL ALOJAMIENTO
    ANT_ALOJA = case_when(
      !is.na(ANT_ALOJA) ~ ANT_ALOJA,
      
      # Si no duermen, no hay reserva
      NPERNOC == 0 ~ "No aplica",
      
      # Si el hotel va en el paquete, se gestiona en las variables _PAQ
      PAQ_ALOJA == "Sí" ~ "No aplica",
      
      # Si van a su casa o de invitados, no hay reserva de mercado
      ALOJAPRIN %in% c("Vivienda en propiedad", 
                       "Viviendas de familiares, amigos o empresa cedidas gratuitamente", 
                       "Viviendas de uso compartido (multipropiedad)",
                       "Otros alojamientos no de mercado",
                       "Viviendas intercambiadas") ~ "No aplica",
      
      # Los que durmieron en hotel/apartamento de pago y lo dejaron en blanco
      is.na(ANT_ALOJA) ~ "Desconocido"
    ),
    
    # 2. MÉTODO DE RESERVA DEL ALOJAMIENTO (Reglas idénticas)
    RESERV_ALOJA = case_when(
      !is.na(RESERV_ALOJA) ~ RESERV_ALOJA,
      
      NPERNOC == 0 ~ "No aplica",
      PAQ_ALOJA == "Sí" ~ "No aplica",
      ALOJAPRIN %in% c("Vivienda en propiedad",
                       "Viviendas de familiares, amigos o empresa cedidas gratuitamente",
                       "Viviendas de uso compartido (multipropiedad)",
                       "Otros alojamientos no de mercado",
                       "Viviendas intercambiadas") ~ "No aplica",
      
      is.na(RESERV_ALOJA) ~ "Desconocido"
    )
  )
datos <- datos %>%
  mutate(
    # 1. ANTELACIÓN DEL ALOJAMIENTO
    ANT_ALOJA = case_when(
      !is.na(ANT_ALOJA) ~ ANT_ALOJA,
      
      # Si no duermen, no hay reserva
      NPERNOC == 0 ~ "No aplica",
      
      # Si el hotel va en el paquete, se gestiona en las variables _PAQ
      PAQ_ALOJA == "Sí" ~ "No aplica",
      
      # Si van a su casa o de invitados, no hay reserva de mercado
      ALOJAPRIN %in% c("Vivienda en propiedad", 
                       "Viviendas de familiares, amigos o empresa cedidas gratuitamente", 
                       "Viviendas de uso compartido (multipropiedad)",
                       "Otros alojamientos no de mercado",
                       "Viviendas intercambiadas") ~ "No aplica",
      
      # Los que durmieron en hotel/apartamento de pago y lo dejaron en blanco
      is.na(ANT_ALOJA) ~ "Desconocido"
    ),
    
    # 2. MÉTODO DE RESERVA DEL ALOJAMIENTO (Reglas idénticas)
    RESERV_ALOJA = case_when(
      !is.na(RESERV_ALOJA) ~ RESERV_ALOJA,
      
      NPERNOC == 0 ~ "No aplica",
      PAQ_ALOJA == "Sí" ~ "No aplica",
      ALOJAPRIN %in% c("Vivienda en propiedad", 
                       "Viviendas de familiares, amigos o empresa cedidas gratuitamente", 
                       "Viviendas de uso compartido (multipropiedad)",
                       "Otros alojamientos no de mercado",
                       "Viviendas intercambiadas") ~ "No aplica",
      
      is.na(RESERV_ALOJA) ~ "Desconocido"
    )
  )
datos <- datos %>%
  mutate(
    PPAL_TRANSP_PAQ = case_when(
      # 1. Si ya han contestado (los 188 casos), lo dejamos tal cual
      !is.na(PPAL_TRANSP_PAQ) ~ PPAL_TRANSP_PAQ,
      
      # 2. Si su paquete NO incluía transporte (o ni siquiera tenían paquete) -> No aplica
      PAQ_TRANSP %in% c("No", "No aplica") ~ "No aplica",
      
      # (Opcional) Si PAQ_TRANSP era "Sí" pero se dejaron esta en blanco
      is.na(PPAL_TRANSP_PAQ) ~ "Desconocido"
    )
  )
datos %>%
  filter(is.na(ANT_TRANSP)) %>%
  count(TRANSPRIN, PAQ_TRANSP, sort = TRUE)

datos <- datos %>%
  mutate(
    # Antelación de la contratación del transporte[cite: 1]
    ANT_TRANSP = case_when(
      !is.na(ANT_TRANSP) ~ ANT_TRANSP,
      PAQ_TRANSP == "Sí" ~ "No aplica",
      TRANSPRIN == "Automóvil u otros vehículos particulares propios o cedidos" ~ "No aplica",
      is.na(ANT_TRANSP) ~ "Desconocido"
    ),
    
    # Modalidad de reserva del transporte[cite: 1]
    RESERV_TRANSP = case_when(
      !is.na(RESERV_TRANSP) ~ RESERV_TRANSP,
      PAQ_TRANSP == "Sí" ~ "No aplica",
      TRANSPRIN == "Automóvil u otros vehículos particulares propios o cedidos" ~ "No aplica",
      is.na(RESERV_TRANSP) ~ "Desconocido"
    )
  )
datos %>%
  filter(is.na(PPAL_ALOJA_PAQ)) %>%
  count(PAQUETE, PAQ_ALOJA, NPERNOC == 0, sort = TRUE)
datos <- datos %>%
  mutate(
    PPAL_ALOJA_PAQ = case_when(
      !is.na(PPAL_ALOJA_PAQ) ~ PPAL_ALOJA_PAQ,
      NPERNOC == 0 ~ "No aplica",
      PAQUETE == "No" ~ "No aplica",
      PAQ_ALOJA %in% c("No", "No aplica") ~ "No aplica",
      is.na(PPAL_ALOJA_PAQ) ~ "Desconocido"
    )
  )
datos %>%
  filter(is.na(ANT_PAQ)) %>%
  count(PAQUETE, useNA = "always")
datos <- datos %>%
  mutate(
    # Antelación en la contratación del paquete turístico[cite: 1]
    ANT_PAQ = case_when(
      !is.na(ANT_PAQ) ~ ANT_PAQ,
      PAQUETE == "No" ~ "No aplica",
      is.na(ANT_PAQ) ~ "Desconocido"
    ),
    
    # Modalidad utilizada para reservar el paquete turístico[cite: 1]
    RESERV_PAQ = case_when(
      !is.na(RESERV_PAQ) ~ RESERV_PAQ,
      PAQUETE == "No" ~ "No aplica",
      is.na(RESERV_PAQ) ~ "Desconocido"
    )
  )
datos %>%
  filter(is.na(ACTI_GOLF)) %>%
  count(TIPOVIAJ, MOTIV, NPERNOC == 0, sort = TRUE)
datos <- datos %>%
  mutate(
    across(starts_with("ACTI_"), ~replace_na(.x, "Desconocido"))
  )
datos %>%
  filter(is.na(FIDELIDAD_DEST)) %>%
  count(TIPOVIAJ, ALOJAPRIN, NPERNOC == 0, sort = TRUE)
datos <- datos %>%
  mutate(
    FIDELIDAD_DEST = case_when(
      !is.na(FIDELIDAD_DEST) ~ FIDELIDAD_DEST,
      TIPOVIAJ == "Desplazamiento al centro de trabajo" ~ "No aplica", # <-- Ajustar según lo que salga
      is.na(FIDELIDAD_DEST) ~ "Desconocido"
    )
  )
datos <- datos %>%
  mutate(
    NIVELEST = case_when(
      !is.na(NIVELEST) ~ NIVELEST,
      EDAD < 15 ~ "No aplica", # <-- Ajusta el corte (15 o 16) según lo que te salga arriba
      is.na(NIVELEST) ~ "Desconocido"
    ),
    
    RELAECON = case_when(
      !is.na(RELAECON) ~ RELAECON,
      EDAD < 15 ~ "No aplica", # <-- Mismo corte de edad
      is.na(RELAECON) ~ "Desconocido"
    )
  )
datos <- datos %>%
  mutate(
    SITPROF = case_when(
      !is.na(SITPROF) ~ SITPROF,
      RELAECON %in% c("Jubilado", "Resto inactivos", "Parado") ~ "No aplica",
      is.na(SITPROF) ~ "Desconocido"
    )
  )
datos %>%
  filter(is.na(GRADO_SATISF)) %>%
  count(TIPOVIAJ, is.na(FIDELIDAD_DEST), sort = TRUE)
datos <- datos %>%
  mutate(
    GRADO_SATISF_NA = if_else(is.na(GRADO_SATISF), 1L, 0L),
    GRADO_SATISF = replace_na(GRADO_SATISF, median(GRADO_SATISF, na.rm = TRUE))
  )

# ==============================================================================
# 8. PREPARACIÓN FINAL Y SEPARACIÓN EN TRAIN Y TEST
# ==============================================================================

# 1. Asegurar que no queda ningún NA suelto en las variables predictoras
# (GASTOFI_TOTAL seguirá teniendo NAs únicamente en las filas de test)
datos <- datos %>%
  mutate(
    across(where(is.character) & !all_of(c("ID", "df_type")), ~replace_na(.x, "Desconocido")),
    across(where(is.character) & !all_of(c("ID", "df_type")), as.factor)
  )

# 2. Separar de nuevo en train y test
train_limpio <- datos %>%
  filter(df_type == "train") %>%
  select(-df_type)

test_limpio <- datos %>%
  filter(df_type == "test") %>%
  select(-df_type, -GASTOFI_TOTAL) # Eliminamos el target vacío de test

# 3. Verificación final antes de guardar
stopifnot(sum(is.na(train_limpio)) == 0)
stopifnot(sum(is.na(test_limpio)) == 0)
cat("Filas train:", nrow(train_limpio), "| Filas test:", nrow(test_limpio), "\n")

# 4. Guardar en formato .rds (conserva los tipos de datos y niveles de los factores)
saveRDS(train_limpio, "datos_train_limpio.rds")
saveRDS(test_limpio, "datos_test_limpio.rds")
