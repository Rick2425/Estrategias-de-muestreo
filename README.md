<div align="center">

# 📊 Estrategias de Muestreo Aplicadas a Salud Rural — ENDES 2025

**Análisis estadístico mediante Muestreo Aleatorio Estratificado (MAE) y Muestreo por Conglomerados sobre indicadores de salud no transmisible en el ámbito rural del Perú.**

![R](https://img.shields.io/badge/R-276DC3?style=for-the-badge&logo=r&logoColor=white)
![ENDES 2025](https://img.shields.io/badge/Fuente-INEI%20ENDES%202025-005A9C?style=for-the-badge)
![UNALM](https://img.shields.io/badge/UNALM-Estad%C3%ADstica%20e%20Inform%C3%A1tica-1B5E20?style=for-the-badge)
![Ciclo](https://img.shields.io/badge/Ciclo-2026--II-455A64?style=for-the-badge)

</div>

---

## 🎯 Descripción del Proyecto

Este repositorio centraliza el flujo completo de investigación desarrollado para el curso de **Estrategias de Muestreo** en la **Universidad Nacional Agraria La Molina (UNALM)**. A partir del marco muestral rural depurado de la **Encuesta Demográfica y de Salud Familiar (ENDES 2025)** del INEI (módulos `CSALUD01` y `RECH0`), se estiman parámetros poblacionales de riesgo cardiovascular, antropometría, consumo de tabaco y enfermedades crónicas comparando la eficiencia y precisión de distintos diseños muestrales.

---

## 🧪 Estudios y Diseños Muestrales Evaluados

| Código | Línea de Estudio | Diseño Muestral | Variables Principales | Script en R |
| :---: | :--- | :--- | :--- | :--- |
| **E1** | Riesgo Cardiovascular | **MAE** (Región × Edad) | Presión Arterial Sistólica (PAS), perímetro abdominal, exceso de peso | `01_MAE_Cardiovascular_Region_Edad_Ricardo.R` |
| **E2** | Antropometría y Altitud | **MAE** (Altitud × Sexo) | Índice de Masa Corporal (IMC), perímetro abdominal, obesidad | `02_MAE_IMC_Perimetro_Altitud_Abel.R` |
| **E3** | Consumo de Tabaco | **Conglomerados** | Consumo de tabaco por conglomerado, región, sexo y grupo etario | `03_Conglomerados_Tabaco_Felipe_Farro.R` |
| **E4** | Enfermedades Crónicas | **MAE** (Sexo × Edad) | Prevalencia de Diabetes, Hipertensión Arterial (HTA) y PAS | `04_MAE_Diabetes_HTA_Sexo_Edad_Fabricio.R` |

---

## 📁 Estructura del Repositorio

```text
Estrategias-de-muestreo/
├── 01_datos_endes/             # Marco muestral rural depurado (ENDES 2025 .xlsx)
├── 02_documentacion_inei/      # Ficha técnica, cuestionario de salud y diccionarios (CSALUD01, RECH0)
├── 03_codigo_r/                # Limpieza de NA, recategorización, análisis descriptivo y scripts E1–E4
├── 04_visualizaciones/         # Gráficos exploratorios (boxplots y barras) de los 4 estudios (.png)
├── 05_entregables/             # Informes finales y presentación interactiva en HTML
└── README.md                   # Documentación principal del proyecto
```

---

## 📈 Vista Previa de Resultados Gráficos

<details>
<summary><b>Haz clic para desplegar una muestra de las visualizaciones generadas (E1 – E4)</b></summary>
<br>

| E1: PAS por Región y Edad | E2: IMC según Altitud |
| :---: | :---: |
| ![PAS Región Edad](04_visualizaciones/E1_Fig1_Boxplot_PAS_Region_Edad.png) | ![IMC Altitud](04_visualizaciones/E2_Fig1_Boxplot_IMC_Altitud.png) |

| E3: Consumo de Tabaco por Región y Sexo | E4: Diabetes por Sexo y Edad |
| :---: | :---: |
| ![Tabaco Región Sexo](04_visualizaciones/E3_Fig2_Barras_Tabaco_Region_Sexo.png) | ![Diabetes Sexo Edad](04_visualizaciones/E4_Fig1_Barras_Diabetes_Sexo_Edad.png) |

</details>

---

## 🚀 Cómo Reproducir el Análisis

1. **Clonar el repositorio:**
   ```bash
   git clone [https://github.com/Rick2425/Estrategias-de-muestreo.git](https://github.com/Rick2425/Estrategias-de-muestreo.git)
   cd Estrategias-de-muestreo
   ```

2. **Requisitos previos:**
   * **R** ($\ge$ 4.3) y **RStudio** (o VS Code con extensión de R).
   * Paquetes principales de manipulación, lectura y visualización (`readxl`, `dplyr`, `ggplot2`, `tidyr`, entre otros declarados al inicio de cada script).

3. **Orden recomendado de ejecución (`03_codigo_r/`):**
   1. Depuración de valores faltantes y recategorización de variables (`Filtracion de NA's...`).
   2. Análisis exploratorio y generación de gráficos (`Análisis descriptivo .R`).
   3. Estimación por diseño muestral (`01_MAE_...R` a `04_MAE_...R`).

---

## 📄 Entregables y Fuente Oficial

* **Presentación Interactiva:** `05_entregables/Presentacion_Final_Muestreo_ENDES_2025.html` *(abrir en cualquier navegador web)*.
* **Informes de Investigación:** Disponibles en la carpeta `05_entregables/`.
* **Fuente de Datos:** Instituto Nacional de Estadística e Informática (INEI) — *Encuesta Demográfica y de Salud Familiar (ENDES 2025)*. La ficha técnica, el cuestionario y los diccionarios de variables se encuentran respaldados en `02_documentacion_inei/`.

---

## 👥 Equipo de Investigación

* **Ricardo Gabriel Cárdenas Panduro** — [@Rick2425](https://github.com/Rick2425)
* **Abel Cruzado Flores**
* **Roberto Felipe Farro Ochoa**
* **Fabricio Rodriguez López**

---

<div align="center">
  <sub><strong>Universidad Nacional Agraria La Molina (UNALM)</strong> · Facultad de Economía y Planificación</sub><br>
  <sub>Departamento Académico de Estadística e Informática · Curso: Estrategias de Muestreo (Docente: Celso Gonzales Chavesta) · 2026-II</sub>
</div>
