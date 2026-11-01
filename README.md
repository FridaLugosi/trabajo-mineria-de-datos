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
*   **🕵️‍♀ Gestión de Missings (Valores Nulos)**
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

- `data/`: Todo lo relacionado con bases de datos va aquí dentro para no ensuciar el proyecto.
  - `raw/`: Datos originales e intocables (`train.csv` y `test.csv` - **Pendientes de subir**).
  - `processed/`: Datos ya limpios y unificados listos para el EDA y los modelos.
  *(Nota: Los archivos dentro de estas carpetas están excluidos en el .gitignore para evitar subidas masivas a GitHub)*.
- `scripts/`: Scripts de R numerados por orden lógico de ejecución.
  - `00_setup.R`: Instalación y carga automática de librerías para todo el equipo.
  - `01_base_de_datos.R`: Data wrangling, imputación de nulos, outliers y limpieza general.
  - `02_eda.R`: Análisis Exploratorio de Datos. (todavía por crear)
  - `03_modelos.R`: Entrenamiento, ajuste de hiperparámetros y evaluación de algoritmos. (todavía por crear)
- `output/`: Gráficos exportados (`plots/`) y modelos serializados (`models/`).

---

## ⚠️ Guía de Trabajo con Git (Para el Equipo)

¿Por qué usamos ramas? Tener tu propia rama (branch) es como tener una copia aislada y segura del proyecto. Puedes hacer cambios, probar cosas o romper el código sin que afecte al trabajo de los demás. Solo cuando estés seguro de que funciona, lo pasaremos a la rama principal.

Para no pisarnos el trabajo, vamos a seguir estas reglas de oro:

1. **PROHIBIDO trabajar en la rama `main`:** 
   La rama `main` es sagrada y solo debe contener código que funciona perfectamente. Nunca hagas commits directamente en ella.

2. **Muévete a tu propia rama:**
   Las ramas individuales ya están creadas. Cada uno debe usar EXCLUSIVAMENTE la rama que lleva su nombre: `jeremy`, `frida`, `piet`, `pau` o `iris`. 
   Una vez clones el proyecto en tu ordenador, abre la terminal y entra en tu rama usando (sustituyendo por tu nombre):
   `git checkout frida`
   *(Asegúrate de no usar `-b`, simplemente pon `git checkout` y tu nombre).*

3. **Sincroniza antes de trabajar (MUY IMPORTANTE):**
   Cada vez que abras RStudio para trabajar, asegúrate de traer los últimos cambios que hayan subido los demás a la rama principal. **Estando siempre en tu propia rama**, ejecuta:
   `git pull origin main` 
   *(Esto coge las novedades validadas de todo el equipo y las mete en tu entorno de trabajo).*

4. **Sube tus cambios y pide revisión (Pull Request):**
   Como tu rama ya existe en GitHub, el proceso de subida es el estándar. Simplemente haz tus commits y súbelos con:
   `git push`
   Luego, ve a GitHub y abre un **Pull Request (PR)** para proponer que tu trabajo se integre a `main`.

---

## ⚙️ Dependencias

Ya no es necesario que instales los paquetes manualmente. Simplemente abre tu script y ejecuta la siguiente línea de código al principio. Esto instalará automáticamente cualquier librería que te falte y la cargará en tu entorno:

```R
source("scripts/00_setup.R")
