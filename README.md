# Predicción del Gasto Turístico Total (`GASTOFI_TOTAL`)

Repositorio del proyecto de Minería de Datos (**Grupo 7**) centrado en la predicción del gasto turístico total por persona sobre microdatos de la **Encuesta de Turismo de Residentes (ETR, INE)** bajo métrica **RMSE**.

Incluye un pipeline reproducible en **R** desde la limpieza estructural sin fuga de datos hasta un ensamble **LightGBM (`v8`)** de 180 modelos con validación cruzada estratificada y optimización de pesos fuera de muestra (**Nested-OOF**).

> 🔗 **Fuente de Datos / Competición:** [INSERTAR ENLACE DE KAGGLE O ETR (INE) AQUÍ]

---

## 📊 Resumen de resultados

Dataset: **6.034 viajes** en `train.csv` y **1.509 viajes** en `test.csv` · Métrica: **RMSE (€)**.

| Versión | Descripción | CV 10-Fold OOF | Nested-OOF | Public LB | Private LB |
| :--- | :--- | :---: | :---: | :---: | :---: |
| **`v1` Baseline** | LightGBM base (categóricas nativas) | 154,40 € | — | 186,60 € | — |
| **`v5`** | LightGBM puro + `inv_viaj` | — | — | 182,29 € | — |
| **`v6` (Selección Kaggle)** | FE guiado por residuos (`03_`) + `Tweedie 1.08` / `Poisson` | — | — | **175,66 €** (2.º) | **146,15 €** (5.º) |
| **`v8` Final (Reproducible)** | Ensamble 6 recetas LightGBM · *3-seed bagging* (180 modelos) | **150,16 €** | **150,74 €** | 176,45 € | *[completar]* |
| *`stack_v3` (no seleccionado)* | *Referencia con alta compresión de cola (+61,9 € de brecha)* | — | — | *190,73 €* | *128,82 €* |

- **Mejora real en Public LB (`v1` → `v6`):** `-10,94 €` (`186,60 €` → `175,66 €`).
- **Estabilidad entre particiones:** `v8` presenta una media de `149,0 €` por fold (`SD = 19,5 €`, rango `127–192 €`), coherente con el salto observado entre Public LB y Private LB.

---

## 👥 Equipo

- **Jeremy (Heinz Jeremy Calderón Peña)** — Limpieza estructural INE, gestión de missings, ingeniería de variables y modelado/ensamble.
- **Pau (Pau Mateu)** — Análisis exploratorio (EDA), detección y análisis de outliers, pruebas de modelos clásicos y validación.

---

## 📂 Estructura del proyecto

```text
.
├── data/
│   ├── raw/                  # Datos originales e intocables (train.csv y test.csv)
│   └── processed/            # Datos limpios y con features (excluidos en .gitignore)
├── scripts/
│   ├── 00_setup.R            # Instalación y carga automática de librerías
│   ├── 01_limpieza.R         # Imputación estructural INE sin leakage (0 NAs)
│   ├── 02_eda_y_outliers.R   # EDA, anatomía de la cola, outliers y soporte
│   ├── 03_feature_engineering.R # 33 variables propias guiadas por residuos
│   └── 04_modelado_ensamble.R   # Ensamble final v8 (10-Fold, 6 recetas, 3 semillas)
├── output/
│   ├── plots/                # Gráficos exportados
│   └── models/               # Modelos serializados y predicciones
└── presentacion.qmd          # Diapositivas en Quarto (junto con custom.scss, si aplica)
```

> *Nota:* los archivos de `data/` están excluidos mediante `.gitignore` para evitar subir datasets pesados al repositorio.

---

## 🚀 Cómo reproducir el pipeline

1. Coloca `train.csv` y `test.csv` dentro de `data/raw/`.
2. Ejecuta los scripts en orden desde la raíz del proyecto:

```r
source("scripts/00_setup.R")
source("scripts/01_limpieza.R")
source("scripts/02_eda_y_outliers.R")
source("scripts/03_feature_engineering.R")
source("scripts/04_modelado_ensamble.R")
```

### ⚙️ Dependencias

No es necesario instalar paquetes manualmente. `source("scripts/00_setup.R")` se encarga de comprobar, instalar (si falta alguno) y cargar automáticamente todas las librerías requeridas.

---

## 🧠 Decisiones metodológicas clave

1. **Imputación estructural sin fugas (`01_limpieza.R`):**
   - La mayoría de `NA` en la ETR son saltos lógicos del cuestionario (desplazamientos laborales, motivos de salud, menores de 15 años, tipo de alojamiento o paquete), no pérdidas aleatorias. Se distinguen explícitamente `"No aplica"` y `"Desconocido"`.
   - `GRADO_SATISF` se imputa con la mediana calculada **solo sobre `train`** más un flag de estado (sin *leakage*).
   - Se eliminan constantes (`ANYO`, `MES`), se alinean factores entre `train` y `test` y se exporta con **0 NAs**.

2. **Análisis de la cola y outliers reales (`02_eda_y_outliers.R`):**
   - `GASTOFI_TOTAL` no tiene ceros ni negativos (mediana: `346 €`, media: `509 €`, p99: `2.976 €`, máx.: `6.058 €`) y es casi simétrico en escala `log1p` (estructura multiplicativa).
   - El **~11,8%** de viajes `> 1.000 €` concentra el **71% del MSE** (`> 1.800 €`: `3,2%` de viajes, `45,7%` del MSE).
   - La auditoría con **IQR (1,5×)** (`327` viajes, `5,4%`) e **Isolation Forest** (Top `5%`) confirma que son viajes reales (intercontinentales, cruceros, hoteles 5 estrellas): **no se eliminan ni winsorizan**.
   - **Alerta de soporte:** `test.csv` alcanza **174 noches** (`NPERNOC`) frente a **93** en `train.csv`.

3. **Ingeniería guiada por residuos (`03_feature_engineering.R`):**
   - Creación de **33 variables propias** (de 93 a 126 columnas limpias, sin datos externos), destacando:
     - `noches_pago_x_alcance` (`r = 0,77`, ~42% de ganancia frente a `r = 0,44` de `NPERNOC`).
     - `noches_pago_x_estrellas`.
     - `inv_viaj` y `np_pago_por_viaj` (economías de escala, protegido cuando `PAQUETE == "Sí"`).
     - `es_aloj_pago` y `ALOJ_CATEGORIA` (reclasificando cruceros como alojamiento de pago: `-0,51 €` en A/B).
     - `n_partidas_gasto`, `n_pagos_empresa`, `ant_paq_num` y `es_multietapa`.
   - Exclusión validada por A/B de variables post-viaje (`GRADO_SATISF`, `FIDELIDAD_DEST`: **`-1,37 €`** en 10 folds).

4. **Auditoría de integridad:**
   - Sin fuga lineal en `ID` (`r = -0,011`).
   - Revisión de viajes repetidos/clones domésticos propios de la ETR (`0` coincidencias `> 800 €` en `test`).

---

## 🧩 Arquitectura del ensamble final (`v8`)

- **Validación:** 10-Fold estratificado por deciles de `GASTOFI_TOTAL`.
- **Diversidad de pérdidas:** 6 recetas LightGBM puras con manejo nativo de categóricas.
- **Estabilidad:** *3-seed bagging* (`3 semillas ×
