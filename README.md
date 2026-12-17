# Aplicación Shiny Interactiva de Modelos Lineales y Reportes PDF Automatizados

![R](https://img.shields.io/badge/R-276DC3?style=flat&logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/R%20Shiny-shinydashboard-1A73E8?style=flat)
![RMarkdown](https://img.shields.io/badge/Reportes-PDF%20Parametrizado-75AADB?style=flat)
![Proyecto Individual](https://img.shields.io/badge/Autor%C3%ADa-Individual-2E7D32?style=flat)

Aplicación web analítica desarrollada en **R Shiny** (`shinydashboard`) que automatiza el flujo completo de **Modelado Lineal Múltiple, diagnóstico formal de supuestos, detección de observaciones influyentes, comparación de especificaciones polinomiales/robustas** y **generación dinámica de un informe técnico en PDF** mediante RMarkdown parametrizado (`reporte.Rmd`).

---

## Funcionalidades principales

- **Exploración interactiva:** Resumen estadístico y visualizaciones exploratorias del crecimiento del largo de peces en función de la edad y la temperatura del tanque (`peces.txt`).
- **Ajuste y comparación de modelos:** Evaluación de modelos lineales clásicos, cuadráticos e interacciones por temperatura, además de alternativas robustas (`MASS`, `robustbase`).
- **Diagnóstico estadístico completo:**
  - Especificación funcional (**Test RESET de Ramsey**).
  - Homocedasticidad (**Test de Breusch–Pagan** y errores estándar robustos `sandwich`).
  - Normalidad residual (**Test de Shapiro–Wilk**).
  - Independencia (**Test de Durbin–Watson**).
  - Multicolinealidad (**VIF**) e influencia (**Distancia de Cook** y *leverage*).
- **Exportación automática a PDF:** Botón integrado que transfiere los objetos de modelos y métricas desde la sesión de Shiny hacia la plantilla parametrizada `reporte.Rmd` y compila el informe vía XeLaTeX.

---

## Métricas del modelo seleccionado (cuadrático por tanque)

| Métrica / Prueba | Valor |
| :--- | :---: |
| **$R^2$ Ajustado** | `0.9563` |
| **RMSE (Error estándar)** | `2.5813` |
| **Shapiro–Wilk ($p$-valor)** | `0.6100` *(compatible con normalidad)* |
| **Breusch–Pagan ($p$-valor)** | `0.0016` *(evidencia de heterocedasticidad)* |
| **Máx. Distancia de Cook** | `0.3263` *(umbral: `0.1081`, observaciones influyentes etiquetadas)* |

---

## Estructura del repositorio

```text
shiny-app-modelos-lineales/
├── app.R                         # Aplicación Shiny completa (UI + Server + descarga PDF)
├── reporte.Rmd                   # Plantilla RMarkdown parametrizada para reporte PDF
├── peces.txt                     # Dataset de largo de peces por edad y temperatura
├── Informe_Peces_O_Gonzalez.pdf  # Informe técnico generado (33 páginas)
└── assets/
    └── Escudo_IESpng.png         # Recurso gráfico para portada del PDF
```

---

## Cómo ejecutar

```r
# Instalar dependencias
install.packages(c(
  "shiny", "shinydashboard", "tidyverse", "GGally", "car", "lmtest",
  "sandwich", "performance", "broom", "gtsummary", "MASS",
  "ggrepel", "ggpubr", "robustbase", "rmarkdown"
))

# Ejecutar la aplicación desde la raíz del repositorio
shiny::runApp("app.R")
```

*(Para usar el botón de descarga del informe PDF desde la app se requiere tener instalado XeLaTeX, por ejemplo vía `tinytex::install_tinytex()`).*

---

## Autoría

- **Osvaldo González** *(trabajo individual)*
- **Asignatura:** Modelos Lineales (IES-323) · Ingeniería en Estadística, Universidad Católica del Maule (UCM).
- **Docente:** Dr. José Zúñiga Núñez.
