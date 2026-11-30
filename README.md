# Simulador de escenarios fiscales (simfi-rd)

Panel Shiny para construcción y comparación de escenarios de reforma fiscal para República Dominicana. Corre localmente; no requiere servidor Shiny.

[Vídeo de instrucciones para correr la aplicación en una computadora personal](https://youtu.be/jXF6b9S3hiI).

**Sitio con descarga e instructivo:** <https://renatovargas.github.io/simfi-rd/>

---

## Instalación de paquetes R

**Paso obligatorio antes de lanzar la app.** Ejecutar **una sola vez** en la consola de R:

```r
install.packages(c(
  # Shiny / UI
  "shiny", "bslib", "DT", "plotly", "RColorBrewer",
  # Tidyverse core
  "dplyr", "tidyr", "tibble", "readr", "stringr", "purrr",
  # Datos
  "readxl", "openxlsx", "data.table", "janitor", "labelled", "haven",
  # Estadística / econometría
  "scales", "KernSmooth", "collapse", "rlang", "statar", "Hmisc",
  # Misceláneos (requeridos por el pipeline)
  "sf", "ggplot2", "gt", "jsonlite"
), dependencies = TRUE)
```

No pulse **Run App** / Play hasta que esa instalación haya terminado sin errores.

---

## Lanzar la app

1. En Positron o RStudio, abra la carpeta del repositorio con **File → Open Folder…** (no solo el archivo `app.R`). Así el directorio de trabajo apunta al proyecto y la app encuentra datos y scripts.
2. Confirme que ya instaló los paquetes de la sección anterior.
3. Lance la app:

Abra el archivo `app.R` y haga clic en **Run App**.


Si la app no arranca o no funciona bien: detenga el servidor Shiny con **Ctrl+C** en la terminal o con el botón rojo de detener en Positron, verifique los pasos 1 y 2, y vuelva a lanzarla.

También es posible, teniendo la carpeta correcta abierta correr el app desde la consola de R con el siguiente comando, pero los pasos de arriba deberían funcionar bien antes de recurrir a esto.

```r
shiny::runApp("app.R")
```

---

## Flujo de trabajo

La app abre en la pestaña **Instructivo**, que explica cómo se combinan componentes en escenarios, con dos diagramas y un enlace al [instructivo completo](https://renatovargas.github.io/simfi-rd/instructivo.html). El botón **Comenzar: 1 · ITBIS** lleva a la primera de las seis pantallas secuenciales, que se recorren con los botones **Anterior / Siguiente**:

| Pantalla | Contenido |
|----------|-----------|
| **Instructivo** | Idea central (un escenario es una combinación de componentes, mutuamente excluyentes en cada pantalla), diagramas de las pantallas y de cómo se arma un escenario, y aviso del subsidio a combustibles. |
| **1 · ITBIS** | Tasas por producto, modificables por grupo, subclase o variedad individual. Filtros de búsqueda por grupo, subclase y tasa. |
| **2 · Renta** | Escala del ISR personal: opcional, personalizable por tramos (límites y tasas). |
| **3 · Subsidios** | Subsidio eléctrico (opcional, por distribuidora: bloques y tarifas) y subsidio a combustibles (por defecto el vigente, de 2025; personalizable: RD$/galón por combustible, período y precios). |
| **4 · Compensación** | Política de compensación post-reforma: opcional, con grupos y métodos de focalización. |
| **5 · Revisar** | Biblioteca de componentes guardados por instrumento; compositor de escenarios; exportar / importar en Excel. |
| **6 · Simular** | Ejecutar los escenarios marcados y explorar resultados (pobreza, desigualdad, incidencia, efecto fiscal). |

Se pueden construir **escenarios ilimitados** y comparar **hasta cuatro** simultáneamente en la pantalla de resultados.

---

## Gestión de sesión

La app guarda el estado automáticamente (`app_state/autosave.rds`) y lo restaura al iniciar. Para empezar desde cero use el botón **Nueva sesión (borrar todo)** en **5 · Revisar**.

---

## Subsidio a combustibles: aviso

Los precios, el calendario del subsidio y los patrones de consumo de combustibles corresponden a 2025, los datos más recientes disponibles al construir la herramienta. Por la volatilidad del mercado, las condiciones de precios han cambiado de forma sustancial desde entonces. Los resultados de este módulo tienen fines ilustrativos: no son una estimación vigente del costo fiscal ni del efecto distributivo, y no deben usarse para tomar decisiones sin actualizar antes precios y montos. En la pantalla **3 · Subsidios** se puede cambiar el período del subsidio y usar un precio único por combustible (por ejemplo, el precio actual) en lugar de los precios mensuales de 2025.

---

## Sitio web (GitHub Pages)

El sitio se genera con Quarto desde `index.qmd` e `instructivo.qmd` (configuración en `_quarto.yml`) y se publica desde la carpeta `docs/` de la rama `main`. Para actualizarlo, desde la raíz del repo:

```bash
quarto render
```

y haga commit de `docs/`, `_freeze/` y `www/img/`. `instructivo.qmd` guarda también los dos diagramas en `www/img/`, que usa la pestaña **Instructivo** de la app, así que un solo render actualiza los diagramas del sitio y de la app. El texto de la pestaña es un resumen que está en `app.R`: si cambia el flujo de una pantalla, actualícelo ahí y en `instructivo.qmd`. El archivo `.gitattributes` excluye del zip de descarga el sitio y los archivos de desarrollo.

