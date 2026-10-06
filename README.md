# Proyecto de Machine Learning: Modelos Predictivos en R

Este repositorio contiene un proyecto práctico de Machine Learning enfocado en la limpieza de datos, análisis exploratorio (EDA) y la construcción de modelos predictivos utilizando R.

🔗 **Fuente de Datos e Información del Proyecto:** 
[**INSERTAR ENLACE AQUÍ**] -> *De aquí se saca la información que necesitáis para trabajar en vuestras respectivas partes.*

---

## 👥 Roles y Responsabilidades del Equipo

Para dividir el trabajo de manera eficiente, cada miembro tiene asignadas tareas específicas dentro del flujo de preparación y análisis de datos:

*   **🧹 Limpieza de Datos (Data Wrangling)**
    *   **Asignado a:** Jeremy
    *   **Misión:** Cargar los datos crudos (raw), estandarizar nombres de columnas, corregir tipos de variables (ej. convertir texto a factor o fecha) y preparar la estructura base unificada.
*   **🕵️‍♀️️ Gestión de Missings (Valores Nulos)**
    *   **Asignado a:** Iris, Jeremy & Frida
    *   **Misión:** Identificar cuántos datos faltan y decidir qué hacer con ellos. Aplicar técnicas de imputación (media, mediana, k-NN) o descartar registros/variables para asegurar que los modelos predictivos no den error.
*   **🚨 Tratamiento de Outliers (Valores Atípicos)**
    *   **Asignado a:** Piet & Pau
    *   **Misión:** Detectar valores extremos que se salgan de lo normal en las variables numéricas. Deberán analizar si son errores de medición o casos reales y decidir la mejor estrategia (transformar, limitar o eliminar) para no sesgar los algoritmos.
*   **📊 AED (Análisis Exploratorio de Datos)**
    *   **Asignado a:** Frida
    *   **Misión:** Explorar el conjunto de datos limpio para entender las distribuciones, descubrir patrones, visualizar relaciones y correlaciones entre variables, y generar gráficos que nos den los primeros insights del proyecto.

---

## 📂 Estructura del Proyecto

- `data/`: Contiene los conjuntos de datos sin procesar (`raw/`) y limpios (`processed/`). *(Nota: Los datos locales están excluidos en el .gitignore para evitar subidas masivas)*.
- `scripts/`: Scripts de R numerados por orden lógico de ejecución.
  - `01_base_de_datos.R`: Data wrangling, imputación de nulos, outliers y limpieza general.
  - `02_eda.R`: Análisis Exploratorio de Datos.
  - `03_modelos.R`: Entrenamiento, ajuste de hiperparámetros y evaluación de algoritmos.
- `output/`: Gráficos exportados (`plots/`) y modelos serializados (`models/`).

---

## ⚠️ Guía de Trabajo con Git (Para el Equipo)

Para mantener el código ordenado y no pisarnos el trabajo los unos a los otros, vamos a seguir estas reglas de oro:

1. **PROHIBIDO trabajar en la rama `main`:** 
   La rama `main` es sagrada y solo debe contener código que funciona perfectamente. Nunca hagas commits directamente en ella.

2. **Muévete a tu propia rama:**
   Ya he creado una rama en el repositorio para cada uno de vosotros. Una vez clones el proyecto en tu ordenador, abre la terminal y entra en tu rama usando:
   `git checkout el-nombre-de-tu-rama`
   *(Asegúrate de no usar `-b`, simplemente pon `git checkout` y tu nombre de rama asignada).*

3. **Sincroniza antes de trabajar (MUY IMPORTANTE):**
   Cada vez que abras RStudio para trabajar, asegúrate de traer los últimos cambios que hayan subido los demás a la rama principal. Estando en tu rama, ejecuta siempre:
   `git pull origin main` 

4. **Sube tus cambios y pide revisión (Pull Request):**
   Como tu rama ya existe en GitHub, el proceso de subida es el estándar. Simplemente haz tus commits y súbelos con:
   `git push`
   Luego, ve a GitHub y abre un **Pull Request (PR)** para proponer que tu trabajo se integre a `main`.

---

## ⚙️ Dependencias

Para ejecutar el código, asegúrate de tener instaladas las siguientes librerías en R:

```R
# Ejecuta esto en tu consola de R si te faltan paquetes
install.packages(c("tidyverse", "tidymodels", "corrplot", "skimr"))
```