# Elobjectivo de este script es encontra outliers.
# usamos univariate y multivariate algorithmos

  
datos_limpios <- read_csv("data/processed/datos_limpios.csv")
summary(datos_limpios)
head(datos_limpios)

#solo usamos el limpio data de train

datos_limpios_train <- head(datos_limpios, -1510) # removed the test rows of the cleaned data
  

# Boxplot de variable objetivo

library(ggplot2)

ggplot(datos_limpios_train, aes(y = GASTOFI_TOTAL)) + #boxplot of target variable
  geom_boxplot()


# Histogram de variable objetivo
library(ggplot2)

ggplot(datos_limpios_train, aes(x = GASTOFI_TOTAL)) + 
  geom_histogram(binwidth = 5, 
                 fill = "lightblue", 
                 color = "black") +
  labs(title = "GASTOFI_TOTAL", 
       x = "Values", 
       y = "Frequency")



# Histogram de todos los variables numericas





# seleccionar solo las variables numerical y convertio en long format
datos_limpios_long <- datos_limpios_train %>%
  select(where(is.numeric)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value")


ggplot(datos_limpios_long, aes(x = value)) +
  geom_histogram(bins = 30, fill = "lightblue", color = "black") +
  facet_wrap(~ variable, scales = "free") +
  theme_minimal() +
  labs(title = "Histograms of Numeric Variables", x = "Value", y = "Frequency")




# Boxplots de todos varaibles numericas

ggplot(datos_limpios_long, aes(y = value)) +
  geom_boxplot(fill = "lightgreen") +
  facet_wrap(~ variable, scales = "free") +
  theme_minimal() +
  labs(title = "Boxplots of Numeric Variables", y = "Value") +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank()) # Hides empty x-axis labels




# Scatterplot Pernoctationes vs. GASTOFI_TOTAL"


ggplot(datos_limpios_train, aes(x = NPERNOC, y = GASTOFI_TOTAL)) + 
  geom_point(color = "blue", size = 2, alpha = 0.7) + # Scatterplot of Numero de pernoctationes vs. Gasto 
  labs(title = "Scatterplot Pernoctationes vs. GASTOFI_TOTAL", 
       x = "X Numero de pernoctationes ", 
       y = "Y Gasto") +
  theme_minimal()



# outlier univariante 

get_outliers <- function(data, column) {
  col <- enquo(column)
  Q1 <- quantile(data %>% pull(!!col), 0.25, na.rm = TRUE)
  Q3 <- quantile(data %>% pull(!!col), 0.75, na.rm = TRUE)
 IQR_value <- Q3 - Q1 
 
 lower_bound <- Q1 - 1.5 * IQR_value
 upper_bound <- Q3 + 1.5 * IQR_value
 
 outliers_df <- data %>% 
   filter(!!col < lower_bound | !!col > upper_bound)
 return(outliers_df)
  
}

get_outliers(data = dataos_limpios, column = GASTOFI_TOTAL)




datos_limpios_train





# outliers multivariante con isotree

install.packages("isotree")
library(isotree)

# Subset only numeric columns
df_numeric <- datos_limpios_train[sapply(datos_limpios_train, is.numeric)]

# Fit the Isolation Forest model
iso_model <- isolation.forest(df_numeric, ntrees = 100, nthreads = 1)

# Generate anomaly scores (scores closer to 1 indicate anomalies)
datos_limpios_train$iso_score <- predict(iso_model, df_numeric)

# Flag top 5% as outliers (example threshold)
threshold_iso <- quantile(datos_limpios_train$iso_score, 0.95)
datos_limpios_train$iso_outlier <- datos_limpios_train$iso_score > threshold_iso

datos_limpios_train$iso_outlier
table(datos_limpios_train$iso_outlier)


# Filter keeps only the rows where the condition is met
limpio_outliers <- datos_limpios_train %>% 
  filter(iso_outlier == TRUE)

limpio_outliers


# Plot Numero de pernoctationes vs. Gasto

ggplot(limpio_outliers, aes(x = NPERNOC, y = GASTOFI_TOTAL)) + 
  geom_point(color = "blue", size = 2, alpha = 0.7) + # Scatterplot of Numero de pernoctationes vs. Gasto 
  labs(title = "Scatterplot Title", 
       x = "X Numero de pernoctationes ", 
       y = "Y Gasto") +
  theme_minimal()



# Zoom of the same scatter plot on the bottom left part 


ggplot(limpio_outliers, aes(x = NPERNOC, y = GASTOFI_TOTAL)) + 
  geom_point(color = "blue", size = 2, alpha = 0.7) + 
  coord_cartesian(xlim = c(0, 15), ylim = c(0, 500)) + # Reemplaza con tus valores límite
  labs(title = "Zoom for left skewed ( `low value´) outliers", 
       x = "X Numero de pernoctationes", 
       y = "Y Gasto") +
  theme_minimal()