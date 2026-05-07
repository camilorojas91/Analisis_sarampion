# =========================================================
# Global: paquetes, constantes, traducciones y preprocesamiento
# =========================================================

# ==============================================================================
# 1. DECLARACIÓN EXPLÍCITA PARA SHINYAPPS.IO (No borrar)
# ==============================================================================
# Estas líneas permiten que el servidor identifique e instale las dependencias.
library(shiny)
library(bslib)
library(tidyverse)
library(readxl)
library(janitor)
library(DT)
library(plotly)
library(leaflet)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(scales)
library(htmltools)

# ==============================================================================
# 2. VALIDACIÓN DE SEGURIDAD (Opcional, pero recomendada para local)
# ==============================================================================
required_packages <- c(
  "shiny", "bslib", "tidyverse", "readxl", "janitor", "DT",
  "plotly", "leaflet", "sf", "rnaturalearth", "rnaturalearthdata",
  "scales", "htmltools"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  stop(
    paste0(
      "Faltan paquetes requeridos: ",
      paste(missing_packages, collapse = ", "),
      ". Instalalos antes de ejecutar la app."
    ),
    call. = FALSE
  )
}

source(file.path("R", "preprocess.R"), encoding = "UTF-8")

# Paleta institucional inspirada en PAHO/OPS.
paho_colors <- list(
  navy = "#003B5C",
  blue = "#005EB8",
  cyan = "#00A3E0",
  teal = "#00A19B",
  green = "#78BE20",
  yellow = "#FDD757",
  red = "#DA291C",
  ink = "#243746",
  muted = "#6E7F80",
  background = "#F4F8FB",
  panel = "#FFFFFF"
)

americas_country_total <- 32

app_i18n <- list(
  es = list(
    language_label = "Idioma",
    hero_eyebrow = "Vigilancia epidemiologica",
    hero_title = "Sarampion en las Americas",
    hero_subtitle = "Tablero para seguimiento temporal del comportamiento epidemiologico.",
    filters_title = "Filtros",
    filters_help = "Selecciona un ano y uno o mas paises. Si no eliges pais, se muestran todos los disponibles.",
    filter_year_label = "Ano",
    filter_country_label = "Pais",
    filter_country_placeholder = "Todos los paises",
    filter_source_label = "Fuente semanal",
    filter_source_placeholder = "Todas las fuentes",
    filter_week_label = "Rango de semana epidemiologica",
    method_title = "Nota metodologica",
    method_note = paste(
      "Los totales anuales por pais corresponden a la fuente consolidada anual y se usan",
      "como referencia oficial en los indicadores principales del tablero.",
      "La informacion por semana epidemiologica se utiliza para seguimiento temporal.",
      "Por ello, pueden observarse diferencias entre los acumulados semanales y los totales anuales consolidados."
    ),
    tab_general = "Panorama general",
    tab_weekly = "Tendencia semanal",
    tab_quality = "Resumen anual y calidad del dato",
    card_annual_map = "Mapa principal por pais",
    card_top_countries = "Top paises por casos anuales reportados",
    card_annual_summary = "Tabla resumen anual por pais",
    card_weekly_trend = "Epicurva y tendencia por semana epidemiologica",
    card_weekly_detail = "Tabla semanal detallada",
    card_deaths = "Muertes reportadas por pais",
    card_quality_table = "Tabla anual y control basico de calidad",
    quality_note = "La comparacion entre el total anual oficial y la suma semanal es un control de consistencia entre fuentes; no corrige el dato oficial consolidado.",
    download_csv = "Descargar CSV",
    weekly_view_country = "Por pais",
    weekly_view_grouped = "Agrupada",
    weekly_group_country = "Paises seleccionados",
    weekly_group_label = "Agrupado",
    weekly_layers_bars = "Epicurva de casos",
    weekly_layers_trend = "Tendencia movil 3 semanas",
    selection_coverage_title = "Cobertura",
    selection_years = "Anos:",
    selection_countries = "Paises:",
    selection_max_week = "Semana maxima observada: %s",
    selection_visible_period = "Periodo visible: SE %s a SE %s",
    all_available_countries = "Todos los paises disponibles",
    country_count = "%s pais(es)",
    not_available = "No disponible",
    kpi_total_cases_title = "Casos totales reportados",
    kpi_total_cases_subtitle = "Fuente: base agregada anual",
    kpi_countries_with_cases_title = "Paises con casos",
    kpi_countries_with_cases_subtitle = "Fuente: base agregada anual",
    kpi_reported_deaths_title = "Muertes reportadas",
    kpi_reported_deaths_subtitle = "Fuente: base agregada anual",
    kpi_last_week_title = "Semana maxima",
    kpi_last_week_subtitle = "Ultima semana con datos",
    kpi_weekly_with_cases_title = "Con casos - SE %s a %s",
    kpi_weekly_with_cases_subtitle = "Paises con reporte de casos",
    kpi_weekly_without_cases_title = "Sin casos - SE %s a %s",
    kpi_weekly_without_cases_subtitle = "Total de paises considerados menos paises con casos",
    kpi_weekly_without_data_title = "Sin datos - SE %s a %s",
    kpi_weekly_without_data_subtitle = "Paises con al menos una semana sin dato",
    state_with_cases = "Con casos",
    state_without_cases = "Sin casos",
    state_without_data = "Sin datos registrados",
    status_annual_only = "Sin dato anual oficial; solo fuente semanal",
    status_weekly_unavailable = "Sin informacion semanal disponible",
    status_both_missing = "Sin datos en ambas fuentes",
    status_consistent = "Consistente entre fuentes",
    status_annual_greater = "Total anual mayor que suma semanal",
    status_weekly_greater = "Suma semanal mayor que total anual",
    status_review = "Revisar consistencia",
    global_error = "No se pudieron cargar los datos del tablero. %s",
    app_prepare_error = "No se pudo preparar la app con los archivos disponibles: %s",
    geometry_warning = "No fue posible cargar la geometria de paises para el mapa coropletico. La app seguira funcionando con tablas y graficos.",
    map_unmatched_iso3 = "No fue posible empatar por ISO3 algunos paises en el mapa: %s. La app continua sin romperse.",
    map_years = "Anos",
    map_reported_cases = "Casos reportados",
    map_reported_deaths = "Muertes reportadas",
    legend_annual_cases = "Casos anuales reportados",
    plot_no_annual_data = "No hay datos anuales disponibles",
    plot_no_weekly_data = "No hay informacion semanal disponible",
    plot_no_layers = "Activa al menos una capa para visualizar la serie.",
    plot_no_deaths = "No hay muertes reportadas disponibles",
    hover_year = "Ano",
    hover_epi_week = "Semana epidemiologica",
    hover_cases = "Casos",
    hover_state = "Estado",
    hover_countries_with_data = "Paises con dato",
    hover_countries_without_data = "Paises sin dato",
    hover_moving_average = "Tendencia movil 3 semanas",
    axis_annual_cases = "Casos anuales reportados",
    axis_reported_deaths = "Muertes reportadas",
    axis_epi_week = "Semana epidemiologica",
    axis_weekly_cases = "Casos semanales",
    dt_search = "Buscar:",
    dt_length = "Mostrar _MENU_ registros",
    dt_info = "Mostrando _START_ a _END_ de _TOTAL_ registros",
    dt_info_empty = "Mostrando 0 a 0 de 0 registros",
    dt_zero = "No se encontraron registros",
    dt_first = "Primero",
    dt_previous = "Anterior",
    dt_next = "Siguiente",
    dt_last = "Ultimo",
    table_country = "Pais",
    table_year = "Ano",
    table_source = "Fuente semanal",
    table_last_notified_ew = "Ultima SE con notificacion",
    table_iso3 = "ISO3",
    table_annual_cases = "Casos anuales reportados",
    table_reported_deaths = "Muertes reportadas",
    table_epi_week = "Semana epidemiologica",
    table_cases = "Casos",
    table_max_week = "Semana maxima disponible en semanal",
    table_weekly_sum = "Suma semanal disponible",
    table_difference = "Diferencia entre anual y semanal",
    table_consistency = "Estado de consistencia",
    filename_annual = "resumen_anual_measles_",
    filename_weekly = "detalle_semanal_measles_se_%s_a_%s.csv",
    filename_quality = "calidad_dato_measles_"
  ),
  en = list(
    language_label = "Language",
    hero_eyebrow = "Epidemiological surveillance",
    hero_title = "Measles in the Americas",
    hero_subtitle = "Dashboard for temporal monitoring of epidemiological trends.",
    filters_title = "Filters",
    filters_help = "Select a year and one or more countries. If no country is selected, all available countries are shown.",
    filter_year_label = "Year",
    filter_country_label = "Country",
    filter_country_placeholder = "All countries",
    filter_source_label = "Weekly source",
    filter_source_placeholder = "All sources",
    filter_week_label = "Epidemiological week range",
    method_title = "Methodological note",
    method_note = paste(
      "Annual country totals come from the consolidated annual source and are used as the official reference",
      "for the main dashboard indicators. Epidemiological week data are used for temporal follow-up.",
      "Because of this, differences may appear between weekly accumulations and consolidated annual totals."
    ),
    tab_general = "Overview",
    tab_weekly = "Weekly trend",
    tab_quality = "Annual summary and data quality",
    card_annual_map = "Main country map",
    card_top_countries = "Top countries by reported annual cases",
    card_annual_summary = "Annual summary table by country",
    card_weekly_trend = "Epidemic curve and trend by epidemiological week",
    card_weekly_detail = "Detailed weekly table",
    card_deaths = "Reported deaths by country",
    card_quality_table = "Annual table and basic quality control",
    quality_note = "The comparison between the official annual total and the weekly sum is a consistency check across sources; it does not correct the consolidated official value.",
    download_csv = "Download CSV",
    weekly_view_country = "By country",
    weekly_view_grouped = "Grouped",
    weekly_group_country = "Selected countries",
    weekly_group_label = "Grouped",
    weekly_layers_bars = "Case epidemic curve",
    weekly_layers_trend = "3-week moving trend",
    selection_coverage_title = "Coverage",
    selection_years = "Years:",
    selection_countries = "Countries:",
    selection_max_week = "Maximum observed week: %s",
    selection_visible_period = "Visible period: EW %s to EW %s",
    all_available_countries = "All available countries",
    country_count = "%s country(ies)",
    not_available = "Not available",
    kpi_total_cases_title = "Total reported cases",
    kpi_total_cases_subtitle = "Source: annual aggregated dataset",
    kpi_countries_with_cases_title = "Countries with cases",
    kpi_countries_with_cases_subtitle = "Source: annual aggregated dataset",
    kpi_reported_deaths_title = "Reported deaths",
    kpi_reported_deaths_subtitle = "Source: annual aggregated dataset",
    kpi_last_week_title = "Maximum week",
    kpi_last_week_subtitle = "Latest week with data",
    kpi_weekly_with_cases_title = "With cases - EW %s to %s",
    kpi_weekly_with_cases_subtitle = "Countries reporting cases",
    kpi_weekly_without_cases_title = "Without cases - EW %s to %s",
    kpi_weekly_without_cases_subtitle = "Total countries considered minus countries with cases",
    kpi_weekly_without_data_title = "Without data - EW %s to %s",
    kpi_weekly_without_data_subtitle = "Countries with at least one week without data",
    state_with_cases = "With cases",
    state_without_cases = "Without cases",
    state_without_data = "No recorded data",
    status_annual_only = "No official annual value; weekly source only",
    status_weekly_unavailable = "No weekly information available",
    status_both_missing = "No data in either source",
    status_consistent = "Consistent across sources",
    status_annual_greater = "Annual total is greater than weekly sum",
    status_weekly_greater = "Weekly sum is greater than annual total",
    status_review = "Review consistency",
    global_error = "Dashboard data could not be loaded. %s",
    app_prepare_error = "The app could not be prepared with the available files: %s",
    geometry_warning = "Country geometry could not be loaded for the choropleth map. The app will continue with tables and charts.",
    map_unmatched_iso3 = "Some countries could not be matched on the map using ISO3: %s. The app continues without breaking.",
    map_years = "Years",
    map_reported_cases = "Reported cases",
    map_reported_deaths = "Reported deaths",
    legend_annual_cases = "Reported annual cases",
    plot_no_annual_data = "No annual data available",
    plot_no_weekly_data = "No weekly information available",
    plot_no_layers = "Activate at least one layer to display the series.",
    plot_no_deaths = "No reported deaths available",
    hover_year = "Year",
    hover_epi_week = "Epidemiological week",
    hover_cases = "Cases",
    hover_state = "Status",
    hover_countries_with_data = "Countries with data",
    hover_countries_without_data = "Countries without data",
    hover_moving_average = "3-week moving trend",
    axis_annual_cases = "Reported annual cases",
    axis_reported_deaths = "Reported deaths",
    axis_epi_week = "Epidemiological week",
    axis_weekly_cases = "Weekly cases",
    dt_search = "Search:",
    dt_length = "Show _MENU_ records",
    dt_info = "Showing _START_ to _END_ of _TOTAL_ records",
    dt_info_empty = "Showing 0 to 0 of 0 records",
    dt_zero = "No matching records found",
    dt_first = "First",
    dt_previous = "Previous",
    dt_next = "Next",
    dt_last = "Last",
    table_country = "Country",
    table_year = "Year",
    table_source = "Weekly source",
    table_last_notified_ew = "Last notified epi week",
    table_iso3 = "ISO3",
    table_annual_cases = "Reported annual cases",
    table_reported_deaths = "Reported deaths",
    table_epi_week = "Epidemiological week",
    table_cases = "Cases",
    table_max_week = "Maximum week available in weekly data",
    table_weekly_sum = "Available weekly sum",
    table_difference = "Difference between annual and weekly",
    table_consistency = "Consistency status",
    filename_annual = "annual_summary_measles_",
    filename_weekly = "weekly_detail_measles_ew_%s_to_%s.csv",
    filename_quality = "data_quality_measles_"
  )
)

translate_text <- function(key, lang = "es", ..., .default = key) {
  language_key <- if (lang %in% names(app_i18n)) lang else "es"
  dictionary <- app_i18n[[language_key]]
  fallback_dictionary <- app_i18n$es
  template <- dictionary[[key]] %||% fallback_dictionary[[key]] %||% .default
  args <- list(...)

  if (length(args) == 0) {
    return(template)
  }

  do.call(sprintf, c(list(fmt = template), args))
}

translate_state_report <- function(state_codes, lang = "es") {
  key_map <- c(
    with_cases = "state_with_cases",
    "Con casos" = "state_with_cases",
    without_cases = "state_without_cases",
    "Sin casos" = "state_without_cases",
    without_data = "state_without_data",
    "Sin datos registrados" = "state_without_data"
  )

  unname(vapply(
    state_codes,
    function(code) {
      translate_text(key_map[[code]] %||% code, lang = lang, .default = code)
    },
    character(1)
  ))
}

translate_consistency_status <- function(status_codes, lang = "es") {
  key_map <- c(
    setNames("status_annual_only", c("annual_only", "Sin dato anual oficial; solo fuente semanal")),
    setNames("status_weekly_unavailable", c("weekly_unavailable", "Sin informacion semanal disponible", "Sin informaci\u00f3n semanal disponible", "Sin informaciÃ³n semanal disponible")),
    setNames("status_both_missing", c("both_missing", "Sin datos en ambas fuentes")),
    setNames("status_consistent", c("consistent", "Consistente entre fuentes")),
    setNames("status_annual_greater", c("annual_greater", "Total anual mayor que suma semanal")),
    setNames("status_weekly_greater", c("weekly_greater", "Suma semanal mayor que total anual")),
    setNames("status_review", c("review", "Revisar consistencia"))
  )

  unname(vapply(
    status_codes,
    function(code) {
      translate_text(key_map[[code]] %||% code, lang = lang, .default = code)
    },
    character(1)
  ))
}
translate_consistency_status <- function(status_codes, lang = "es") {
  key_map <- c(
    annual_only = "status_annual_only",
    "Sin dato anual oficial; solo fuente semanal" = "status_annual_only",
    weekly_unavailable = "status_weekly_unavailable",
    "Sin informacion semanal disponible" = "status_weekly_unavailable",
    "Sin información semanal disponible" = "status_weekly_unavailable",
    "Sin informaciÃ³n semanal disponible" = "status_weekly_unavailable",
    both_missing = "status_both_missing",
    "Sin datos en ambas fuentes" = "status_both_missing",
    consistent = "status_consistent",
    "Consistente entre fuentes" = "status_consistent",
    annual_greater = "status_annual_greater",
    "Total anual mayor que suma semanal" = "status_annual_greater",
    weekly_greater = "status_weekly_greater",
    "Suma semanal mayor que total anual" = "status_weekly_greater",
    review = "status_review",
    "Revisar consistencia" = "status_review"
  )

  unname(vapply(
    status_codes,
    function(code) {
      translate_text(key_map[[code]] %||% code, lang = lang, .default = code)
    },
    character(1)
  ))
}

format_metric <- function(x, accuracy = 1, missing_label = "No disponible") {
  if (length(x) == 0 || all(is.na(x))) {
    return(missing_label)
  }

  scales::comma(x, accuracy = accuracy)
}

kpi_card <- function(title, value, subtitle = NULL, accent = paho_colors$blue) {
  htmltools::tags$div(
    class = "kpi-card",
    style = paste0("--accent: ", accent, ";"),
    htmltools::tags$div(class = "kpi-label", title),
    htmltools::tags$div(class = "kpi-value", value),
    if (!is.null(subtitle)) htmltools::tags$div(class = "kpi-subtitle", subtitle)
  )
}

download_header <- function(title, output_id, button_label) {
  htmltools::tags$div(
    class = "card-header-row",
    htmltools::tags$span(title),
    shiny::downloadButton(output_id, button_label, class = "btn-sm btn-paho")
  )
}

rolling_mean_3 <- function(x) {
  vapply(
    seq_along(x),
    function(i) {
      window_values <- x[max(1, i - 2):i]
      if (all(is.na(window_values))) {
        return(NA_real_)
      }
      mean(window_values, na.rm = TRUE)
    },
    numeric(1)
  )
}

app_data <- initialize_app_data(
  annual_file_name = "adm0_cases_measles.csv",
  weekly_file_name = "adm0_cases_measles_ew.xlsx"
)
