# =========================================================
# UI: layout, controles y contenedores visuales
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

initial_years <- if (length(app_data$year_choices) > 0) {
  max(app_data$year_choices)
} else {
  NULL
}

initial_max_week <- if (app_data$ok && length(initial_years) > 0) {
  app_data$weekly_data |>
    dplyr::filter(year %in% initial_years) |>
    dplyr::summarise(max_week = max(ew, na.rm = TRUE)) |>
    dplyr::pull(max_week)
} else {
  1
}

if (length(initial_max_week) == 0 || is.na(initial_max_week) || is.infinite(initial_max_week)) {
  initial_max_week <- 1
}

ui <- bslib::page_fluid(
  theme = bslib::bs_theme(
    version = 5,
    primary = paho_colors$blue,
    secondary = paho_colors$teal,
    success = paho_colors$green,
    warning = paho_colors$yellow,
    danger = paho_colors$red,
    base_font = bslib::font_google("Source Sans 3"),
    heading_font = bslib::font_google("Montserrat")
  ),
  htmltools::tags$head(
    shiny::includeCSS(file.path("www", "paho-theme.css"))
  ),
  htmltools::tags$div(
    class = "hero",
    htmltools::tags$div(
      class = "hero-copy",
      shiny::uiOutput("hero_text")
    ),
    htmltools::tags$div(
      class = "hero-side",
      htmltools::tags$div(
        class = "language-switch",
        shiny::selectInput(
          inputId = "language",
          label = translate_text("language_label", "es"),
          choices = c("Español" = "es", "English" = "en"),
          selected = "es",
          selectize = FALSE,
          width = "180px"
        )
      ),
      htmltools::tags$img(
        src = "logo-ops.png",
        alt = "PAHO logo",
        class = "hero-logo"
      )
    )
  ),
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      class = "filter-sidebar",
      shiny::uiOutput("sidebar_intro"),
      shiny::selectInput(
        inputId = "years",
        label = translate_text("filter_year_label", "es"),
        choices = app_data$year_choices,
        selected = initial_years
      ),
      shiny::selectizeInput(
        inputId = "countries",
        label = translate_text("filter_country_label", "es"),
        choices = NULL,
        selected = NULL,
        multiple = TRUE,
        options = list(
          plugins = list("remove_button"),
          placeholder = translate_text("filter_country_placeholder", "es")
        )
      ),
      shiny::selectizeInput(
        inputId = "sources",
        label = translate_text("filter_source_label", "es"),
        choices = sort(unique(na.omit(app_data$weekly_data$source))),
        selected = sort(unique(na.omit(app_data$weekly_data$source))),
        multiple = TRUE,
        options = list(
          plugins = list("remove_button"),
          placeholder = translate_text("filter_source_placeholder", "es")
        )
      ),
      shiny::sliderInput(
        inputId = "week",
        label = translate_text("filter_week_label", "es"),
        min = 1,
        max = initial_max_week,
        value = c(1, initial_max_week),
        step = 1,
        sep = ""
      ),
      htmltools::tags$hr(),
      shiny::uiOutput("selection_summary")
    ),
    htmltools::tags$div(
      class = "content-stack",
      shiny::uiOutput("global_messages"),
      shiny::uiOutput("method_card_ui"),
      shiny::uiOutput("main_tabs_ui")
    )
  )
)
