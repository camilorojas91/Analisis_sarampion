# Tablero Shiny de sarampión en las Américas

App Shiny para análisis epidemiológico de casos de sarampión a nivel país en la Región de las Américas.

## Cómo ejecutar

1. Instala los paquetes requeridos en R:

```r
install.packages(c(
  "shiny", "bslib", "tidyverse", "readxl", "janitor", "DT",
  "plotly", "leaflet", "sf", "rnaturalearth", "rnaturalearthdata",
  "scales", "htmltools"
))
```

2. Abre `sarampion-rutinario.Rproj` en RStudio y ejecuta la app desde la raíz del proyecto:

```r
shiny::runApp()
```

## Estructura

- `sarampion-rutinario.Rproj`: proyecto de RStudio.
- `global.R`: carga de paquetes, constantes, paleta PAHO y datos preprocesados.
- `ui.R`: interfaz visual, filtros y estructura del tablero.
- `server.R`: lógica reactiva, KPIs, gráficos, mapa, tablas y descargas.
- `R/preprocess.R`: lectura, homologación de columnas y controles defensivos.
- `www/paho-theme.css`: estilos visuales y paleta PAHO.

## Fuentes

- `data/adm0_cases_measles.csv`: fuente anual oficial para KPIs, mapa y tabla anual.
- `data/adm0_cases_measles_ew.xlsx`: fuente semanal para seguimiento temporal.

La app no interpreta ausencia de reporte semanal como cero. La categoría `Sin datos registrados` se mantiene explícita.
