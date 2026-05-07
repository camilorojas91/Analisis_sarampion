# =========================================================
# Server: logica reactiva, salidas y descargas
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

server <- function(input, output, session) {

  current_language <- shiny::reactive({
    lang <- input$language %||% "es"
    if (lang %in% names(app_i18n)) lang else "es"
  })

  tr <- function(key, ...) {
    translate_text(key = key, lang = current_language(), ...)
  }

  format_metric_lang <- function(x, accuracy = 1) {
    format_metric(x, accuracy = accuracy, missing_label = tr("not_available"))
  }

  validate_app_data <- function() {
    shiny::validate(
      shiny::need(
        app_data$ok,
        tr("app_prepare_error", app_data$error_message)
      )
    )
  }

  selected_years <- shiny::reactive({
    validate_app_data()

    years <- input$years
    if (is.null(years) || length(years) == 0) {
      return(max(app_data$year_choices))
    }

    as.integer(years)
  })

  current_country_catalog <- shiny::reactive({
    validate_app_data()

    app_data$country_catalog |>
      dplyr::filter(year %in% selected_years()) |>
      dplyr::distinct(country) |>
      dplyr::arrange(country)
  })

  selected_country_catalog <- shiny::reactive({
    validate_app_data()

    catalog_years <- app_data$country_catalog |>
      dplyr::filter(year %in% selected_years())

    if (is.null(input$countries) || length(input$countries) == 0) {
      return(catalog_years)
    }

    catalog_years |>
      dplyr::filter(country %in% input$countries)
  })

  source_choices <- shiny::reactive({
    validate_app_data()

    app_data$weekly_data |>
      dplyr::filter(year %in% selected_years()) |>
      dplyr::pull(source) |>
      unique() |>
      na.omit() |>
      sort()
  })

  selected_sources <- shiny::reactive({
    validate_app_data()

    sources <- source_choices()
    if (length(sources) == 0) {
      return(character(0))
    }

    selected <- input$sources %||% sources
    selected <- intersect(selected, sources)
    if (length(selected) == 0) {
      selected <- sources
    }

    selected
  })

  observed_weekly_data <- shiny::reactive({
    validate_app_data()

    selected_catalog <- selected_country_catalog()

    if (nrow(selected_catalog) == 0) {
      return(app_data$weekly_data[0, ])
    }

    app_data$weekly_data |>
      dplyr::semi_join(selected_catalog, by = c("year", "iso3")) |>
      dplyr::filter(source %in% selected_sources())
  })

  selected_max_week <- shiny::reactive({
    validate_app_data()

    weekly_filtered <- observed_weekly_data()
    if (nrow(weekly_filtered) == 0 || all(is.na(weekly_filtered$ew))) {
      return(1L)
    }

    as.integer(max(weekly_filtered$ew, na.rm = TRUE))
  })

  selected_week_range <- shiny::reactive({
    validate_app_data()

    week_range <- input$week %||% c(1L, selected_max_week())
    week_range <- sort(as.integer(week_range))

    c(
      max(1L, week_range[1]),
      min(selected_max_week(), week_range[length(week_range)])
    )
  })

  expanded_weekly_data <- shiny::reactive({
    validate_app_data()

    selected_catalog <- selected_country_catalog()
    max_week <- selected_max_week()

    if (nrow(selected_catalog) == 0) {
      return(tibble::tibble())
    }

    weekly_observed <- observed_weekly_data() |>
      dplyr::select(country, iso3, year, ew, weekly_cases) |>
      dplyr::mutate(data_recorded = TRUE)

    complete_grid <- tidyr::expand_grid(
      selected_catalog |> dplyr::select(country, iso3, year),
      ew = seq_len(max_week)
    )

    complete_grid |>
      dplyr::left_join(weekly_observed, by = c("country", "iso3", "year", "ew")) |>
      dplyr::mutate(
        data_recorded = dplyr::coalesce(data_recorded, FALSE),
        state_report = dplyr::case_when(
          data_recorded & weekly_cases > 0 ~ "with_cases",
          data_recorded & weekly_cases == 0 ~ "without_cases",
          TRUE ~ "without_data"
        ),
        plot_cases = dplyr::if_else(data_recorded, weekly_cases, NA_real_),
        series_label = paste(country, year)
      ) |>
      dplyr::arrange(year, country, ew)
  })

  annual_filtered_data <- shiny::reactive({
    validate_app_data()

    selected_catalog <- selected_country_catalog()
    if (nrow(selected_catalog) == 0) {
      return(app_data$annual_data[0, ])
    }

    app_data$annual_data |>
      dplyr::semi_join(selected_catalog, by = c("year", "iso3")) |>
      dplyr::arrange(dplyr::desc(year), dplyr::desc(annual_cases), country)
  })

  quality_filtered_data <- shiny::reactive({
    validate_app_data()

    selected_catalog <- selected_country_catalog()
    if (nrow(selected_catalog) == 0) {
      return(source_filtered_consistency_table()[0, ])
    }

    source_filtered_consistency_table() |>
      dplyr::semi_join(selected_catalog, by = c("year", "iso3")) |>
      dplyr::arrange(dplyr::desc(year), dplyr::desc(annual_cases), country)
  })

  weekly_selected_week_data <- shiny::reactive({
    validate_app_data()
    week_range <- selected_week_range()

    expanded_weekly_data() |>
      dplyr::filter(dplyr::between(ew, week_range[1], week_range[2]))
  })

  weekly_table_data <- shiny::reactive({
    validate_app_data()
    week_range <- selected_week_range()

    expanded_weekly_data() |>
      dplyr::filter(dplyr::between(ew, week_range[1], week_range[2])) |>
      dplyr::select(country, iso3, year, ew, weekly_cases, state_report)
  })

  source_filtered_weekly_summary <- shiny::reactive({
    validate_app_data()

    observed_weekly_data() |>
      dplyr::group_by(year, iso3) |>
      dplyr::summarise(
        country_weekly = dplyr::first(country),
        source = if (any(!is.na(source))) {
          paste(sort(unique(source[!is.na(source)])), collapse = "; ")
        } else {
          NA_character_
        },
        week_max_available = max(ew, na.rm = TRUE),
        weekly_sum_available = sum(weekly_cases, na.rm = TRUE),
        last_notified_ew = if (any(weekly_cases > 0, na.rm = TRUE)) {
          max(ew[weekly_cases > 0], na.rm = TRUE)
        } else {
          NA_integer_
        },
        .groups = "drop"
      )
  })

  source_filtered_consistency_table <- shiny::reactive({
    validate_app_data()
    selected_catalog <- selected_country_catalog()

    annual_summary <- app_data$annual_data |>
      dplyr::semi_join(selected_catalog, by = c("year", "iso3")) |>
      dplyr::group_by(year, iso3) |>
      dplyr::summarise(
        country_annual = dplyr::first(country),
        annual_cases = dplyr::first(annual_cases),
        reported_deaths = dplyr::first(reported_deaths),
        latitude = dplyr::first(latitude),
        longitude = dplyr::first(longitude),
        .groups = "drop"
      )

    weekly_summary <- source_filtered_weekly_summary()

    dplyr::full_join(annual_summary, weekly_summary, by = c("year", "iso3")) |>
      dplyr::mutate(
        country = dplyr::coalesce(country_annual, country_weekly),
        difference_annual_vs_weekly = annual_cases - weekly_sum_available,
        consistency_status = create_consistency_status(annual_cases, weekly_sum_available)
      ) |>
      dplyr::select(
        country,
        iso3,
        year,
        annual_cases,
        reported_deaths,
        source,
        week_max_available,
        weekly_sum_available,
        difference_annual_vs_weekly,
        consistency_status,
        last_notified_ew,
        latitude,
        longitude
      ) |>
      dplyr::arrange(year, country)
  })

  language_choices <- c("Español" = "es", "English" = "en")

  localize_table_columns <- function(data, labels) {
    stats::setNames(data, labels)
  }

  annual_summary_table_data <- shiny::reactive({
    validate_app_data()

    quality_filtered_data() |>
      dplyr::transmute(
        country = country,
        year = year,
        source = source,
        last_notified_ew = last_notified_ew,
        annual_cases = annual_cases,
        reported_deaths = reported_deaths
      )
  })

  annual_summary_colnames <- shiny::reactive({
    c(
      tr("table_country"),
      tr("table_year"),
      tr("table_source"),
      tr("table_last_notified_ew"),
      tr("table_annual_cases"),
      tr("table_reported_deaths")
    )
  })

  weekly_detail_table_data <- shiny::reactive({
    validate_app_data()

    weekly_table_data() |>
      dplyr::transmute(
        country = country,
        year = year,
        epi_week = ew,
        cases = weekly_cases
      )
  })

  weekly_detail_colnames <- shiny::reactive({
    c(
      tr("table_country"),
      tr("table_year"),
      tr("table_epi_week"),
      tr("table_cases")
    )
  })

  quality_table_data <- shiny::reactive({
    validate_app_data()

    quality_filtered_data() |>
      dplyr::transmute(
        country = country,
        iso3 = iso3,
        year = year,
        annual_cases = annual_cases,
        reported_deaths = reported_deaths,
        max_week = week_max_available,
        weekly_sum = weekly_sum_available,
        difference = difference_annual_vs_weekly,
        consistency_status = translate_consistency_status(consistency_status, lang = current_language())
      )
  })

  quality_colnames <- shiny::reactive({
    c(
      tr("table_country"),
      tr("table_iso3"),
      tr("table_year"),
      tr("table_annual_cases"),
      tr("table_reported_deaths"),
      tr("table_max_week"),
      tr("table_weekly_sum"),
      tr("table_difference"),
      tr("table_consistency")
    )
  })

  datatable_options <- shiny::reactive({
    list(
      pageLength = 10,
      scrollX = TRUE,
      dom = "frtip",
      language = list(
        search = tr("dt_search"),
        lengthMenu = tr("dt_length"),
        info = tr("dt_info"),
        infoEmpty = tr("dt_info_empty"),
        zeroRecords = tr("dt_zero"),
        paginate = list(
          first = tr("dt_first"),
          previous = tr("dt_previous"),
          `next` = tr("dt_next"),
          last = tr("dt_last")
        )
      )
    )
  })

  shiny::observe({
    lang <- current_language()

    shiny::updateSelectInput(
      session = session,
      inputId = "language",
      label = translate_text("language_label", lang),
      choices = language_choices,
      selected = lang
    )

    if (!app_data$ok) {
      return()
    }

    country_choices <- current_country_catalog()$country
    preserved_selection <- intersect(input$countries %||% character(0), country_choices)
    max_week <- selected_max_week()
    current_week <- input$week %||% c(1L, max_week)
    current_week <- sort(as.integer(current_week))

    if (length(current_week) < 2 || any(is.na(current_week))) {
      current_week <- c(1L, max_week)
    } else {
      current_week <- c(
        max(1L, current_week[1]),
        min(max_week, current_week[length(current_week)])
      )
      if (current_week[1] > current_week[2]) {
        current_week <- c(1L, max_week)
      }
    }

    shiny::updateSelectInput(
      session = session,
      inputId = "years",
      label = translate_text("filter_year_label", lang),
      choices = app_data$year_choices,
      selected = input$years %||% initial_years
    )

    shiny::updateSelectizeInput(
      session = session,
      inputId = "countries",
      label = translate_text("filter_country_label", lang),
      choices = country_choices,
      selected = preserved_selection,
      options = list(
        plugins = list("remove_button"),
        placeholder = translate_text("filter_country_placeholder", lang)
      ),
      server = TRUE
    )

    source_choices_current <- source_choices()
    local_selected_sources <- input$sources %||% source_choices_current
    local_selected_sources <- intersect(local_selected_sources, source_choices_current)
    if (length(local_selected_sources) == 0) {
      local_selected_sources <- source_choices_current
    }

    if (!identical(source_choices_current, input$sources) || !identical(local_selected_sources, input$sources)) {
      shiny::updateSelectizeInput(
        session = session,
        inputId = "sources",
        label = translate_text("filter_source_label", lang),
        choices = source_choices_current,
        selected = local_selected_sources,
        options = list(
          plugins = list("remove_button"),
          placeholder = translate_text("filter_source_placeholder", lang)
        ),
        server = TRUE
      )
    }

    shiny::updateSliderInput(
      session = session,
      inputId = "week",
      label = translate_text("filter_week_label", lang),
      min = 1,
      max = max_week,
      value = current_week,
      step = 1
    )
  })

  output$hero_text <- shiny::renderUI({
    htmltools::tagList(
      htmltools::tags$div(class = "eyebrow", tr("hero_eyebrow")),
      htmltools::tags$h1(tr("hero_title")),
      htmltools::tags$p(tr("hero_subtitle"))
    )
  })

  output$sidebar_intro <- shiny::renderUI({
    htmltools::tagList(
      htmltools::tags$h2(tr("filters_title")),
      htmltools::tags$p(class = "filter-help", tr("filters_help"))
    )
  })

  output$global_messages <- shiny::renderUI({
    if (!app_data$ok) {
      return(
        htmltools::tags$div(
          class = "alert alert-danger",
          tr("global_error", app_data$error_message)
        )
      )
    }

    if (!is.null(app_data$geometry_warning)) {
      return(htmltools::tags$div(class = "alert alert-warning", tr("geometry_warning")))
    }

    NULL
  })

  output$method_card_ui <- shiny::renderUI({
    if (!app_data$ok) {
      return(NULL)
    }

    htmltools::tags$details(
      class = "method-card",
      open = NA,
      htmltools::tags$summary(class = "method-title", tr("method_title")),
      htmltools::tags$p(tr("method_note"))
    )
  })

  output$main_tabs_ui <- shiny::renderUI({
    if (!app_data$ok) {
      return(NULL)
    }

    bslib::navset_card_tab(
      id = "main_tabs",
      selected = input$main_tabs %||% "general",
      bslib::nav_panel(
        title = tr("tab_general"),
        value = "general",
        htmltools::tags$div(
          class = "kpi-grid",
          shiny::uiOutput("kpi_total_cases"),
          shiny::uiOutput("kpi_countries_with_cases"),
          shiny::uiOutput("kpi_reported_deaths"),
          shiny::uiOutput("kpi_last_week")
        ),
        bslib::card(
          class = "dashboard-card",
          bslib::card_header(tr("card_annual_map")),
          bslib::card_body(
            shiny::uiOutput("map_note"),
            leaflet::leafletOutput("annual_map", height = 520)
          )
        ),
        bslib::card(
          class = "dashboard-card",
          bslib::card_header(tr("card_top_countries")),
          bslib::card_body(plotly::plotlyOutput("top_countries_plot", height = 420))
        ),
        bslib::card(
          class = "dashboard-card",
          bslib::card_header(
            download_header(tr("card_annual_summary"), "download_annual_table", tr("download_csv"))
          ),
          bslib::card_body(DT::dataTableOutput("annual_summary_table"))
        )
      ),
      bslib::nav_panel(
        title = tr("tab_weekly"),
        value = "weekly",
        bslib::card(
          class = "dashboard-card",
          bslib::card_header(tr("card_weekly_trend")),
          bslib::card_body(
            shiny::radioButtons(
              inputId = "weekly_view",
              label = NULL,
              choices = stats::setNames(
                c("country", "grouped"),
                c(tr("weekly_view_country"), tr("weekly_view_grouped"))
              ),
              selected = input$weekly_view %||% "country",
              inline = TRUE
            ),
            shiny::checkboxGroupInput(
              inputId = "weekly_layers",
              label = NULL,
              choices = stats::setNames(
                c("bars", "trend"),
                c(tr("weekly_layers_bars"), tr("weekly_layers_trend"))
              ),
              selected = input$weekly_layers %||% c("bars", "trend"),
              inline = TRUE
            ),
            plotly::plotlyOutput("weekly_trend_plot", height = 470)
          )
        ),
        htmltools::tags$div(
          class = "kpi-grid three",
          shiny::uiOutput("kpi_weekly_with_cases"),
          shiny::uiOutput("kpi_weekly_without_cases"),
          shiny::uiOutput("kpi_weekly_without_data")
        ),
        bslib::card(
          class = "dashboard-card",
          bslib::card_header(
            download_header(tr("card_weekly_detail"), "download_weekly_table", tr("download_csv"))
          ),
          bslib::card_body(DT::dataTableOutput("weekly_detail_table"))
        )
      ),
      bslib::nav_panel(
        title = tr("tab_quality"),
        value = "quality",
        htmltools::tags$div(
          class = "quality-note",
          tr("quality_note")
        ),
        bslib::card(
          class = "dashboard-card",
          bslib::card_header(tr("card_deaths")),
          bslib::card_body(plotly::plotlyOutput("deaths_plot", height = 460))
        ),
        bslib::card(
          class = "dashboard-card",
          bslib::card_header(
            download_header(tr("card_quality_table"), "download_quality_table", tr("download_csv"))
          ),
          bslib::card_body(DT::dataTableOutput("quality_table"))
        )
      )
    )
  })

  output$selection_summary <- shiny::renderUI({
    validate_app_data()

    selected_catalog <- selected_country_catalog()
    week_range <- selected_week_range()
    years_text <- paste(sort(unique(selected_catalog$year), decreasing = TRUE), collapse = ", ")
    country_text <- if (is.null(input$countries) || length(input$countries) == 0) {
      tr("all_available_countries")
    } else {
      tr("country_count", dplyr::n_distinct(selected_catalog$country))
    }

    htmltools::tagList(
      htmltools::tags$h3(tr("selection_coverage_title")),
      htmltools::tags$p(class = "mb-1", htmltools::tags$strong(tr("selection_years")), years_text),
      htmltools::tags$p(class = "mb-1", htmltools::tags$strong(tr("selection_countries")), country_text),
      htmltools::tags$p(
        class = "coverage-muted mb-0",
        tr(
          "selection_max_week",
          if (nrow(observed_weekly_data()) == 0) tr("not_available") else selected_max_week()
        )
      ),
      htmltools::tags$p(
        class = "coverage-muted mb-0",
        tr("selection_visible_period", week_range[1], week_range[2])
      )
    )
  })

  output$kpi_total_cases <- shiny::renderUI({
    validate_app_data()

    annual_data_current <- annual_filtered_data()
    total_cases_value <- if (nrow(annual_data_current) == 0 || all(is.na(annual_data_current$annual_cases))) {
      tr("not_available")
    } else {
      format_metric_lang(sum(annual_data_current$annual_cases, na.rm = TRUE))
    }

    kpi_card(tr("kpi_total_cases_title"), total_cases_value, tr("kpi_total_cases_subtitle"), paho_colors$blue)
  })

  output$kpi_countries_with_cases <- shiny::renderUI({
    validate_app_data()

    annual_data_current <- annual_filtered_data()
    countries_with_cases_value <- if (nrow(annual_data_current) == 0 || all(is.na(annual_data_current$annual_cases))) {
      tr("not_available")
    } else {
      annual_data_current |>
        dplyr::filter(!is.na(annual_cases), annual_cases > 0) |>
        dplyr::distinct(year, iso3) |>
        nrow() |>
        format_metric_lang()
    }

    kpi_card(
      tr("kpi_countries_with_cases_title"),
      countries_with_cases_value,
      tr("kpi_countries_with_cases_subtitle"),
      paho_colors$teal
    )
  })

  output$kpi_reported_deaths <- shiny::renderUI({
    validate_app_data()

    annual_data_current <- annual_filtered_data()
    reported_deaths_value <- if (nrow(annual_data_current) == 0 || all(is.na(annual_data_current$reported_deaths))) {
      tr("not_available")
    } else {
      format_metric_lang(sum(annual_data_current$reported_deaths, na.rm = TRUE))
    }

    kpi_card(tr("kpi_reported_deaths_title"), reported_deaths_value, tr("kpi_reported_deaths_subtitle"), paho_colors$red)
  })

  output$kpi_last_week <- shiny::renderUI({
    validate_app_data()

    last_week_value <- if (nrow(observed_weekly_data()) == 0) {
      tr("not_available")
    } else {
      selected_max_week()
    }

    kpi_card(tr("kpi_last_week_title"), last_week_value, tr("kpi_last_week_subtitle"), paho_colors$navy)
  })

  output$kpi_weekly_with_cases <- shiny::renderUI({
    validate_app_data()
    week_range <- selected_week_range()

    count_with_cases <- weekly_selected_week_data() |>
      dplyr::group_by(country) |>
      dplyr::summarise(has_cases = any(state_report == "with_cases"), .groups = "drop") |>
      dplyr::filter(has_cases) |>
      nrow()

    kpi_card(
      tr("kpi_weekly_with_cases_title", week_range[1], week_range[2]),
      format_metric_lang(count_with_cases),
      tr("kpi_weekly_with_cases_subtitle"),
      paho_colors$red
    )
  })

  output$kpi_weekly_without_cases <- shiny::renderUI({
    validate_app_data()
    week_range <- selected_week_range()

    count_with_cases <- weekly_selected_week_data() |>
      dplyr::group_by(country) |>
      dplyr::summarise(has_cases = any(state_report == "with_cases"), .groups = "drop") |>
      dplyr::filter(has_cases) |>
      nrow()

    denominator <- if (is.null(input$countries) || length(input$countries) == 0) {
      americas_country_total
    } else {
      dplyr::n_distinct(selected_country_catalog()$country)
    }

    count_without_cases <- max(0, denominator - count_with_cases)

    kpi_card(
      tr("kpi_weekly_without_cases_title", week_range[1], week_range[2]),
      format_metric_lang(count_without_cases),
      tr("kpi_weekly_without_cases_subtitle"),
      paho_colors$green
    )
  })

  output$kpi_weekly_without_data <- shiny::renderUI({
    validate_app_data()
    week_range <- selected_week_range()

    count_without_data <- weekly_selected_week_data() |>
      dplyr::group_by(year, iso3) |>
      dplyr::summarise(has_missing = any(state_report == "without_data"), .groups = "drop") |>
      dplyr::filter(has_missing) |>
      nrow()

    kpi_card(
      tr("kpi_weekly_without_data_title", week_range[1], week_range[2]),
      format_metric_lang(count_without_data),
      tr("kpi_weekly_without_data_subtitle"),
      paho_colors$muted
    )
  })

  output$map_note <- shiny::renderUI({
    validate_app_data()

    if (is.null(app_data$world_sf)) {
      return(NULL)
    }

    unmatched_iso3 <- setdiff(
      annual_filtered_data()$iso3,
      unique(app_data$world_sf[[app_data$world_iso_column]])
    )

    if (length(unmatched_iso3) == 0) {
      return(NULL)
    }

    htmltools::tags$div(
      class = "alert alert-warning",
      tr("map_unmatched_iso3", paste(unmatched_iso3, collapse = ", "))
    )
  })

  output$annual_map <- leaflet::renderLeaflet({
    validate_app_data()
    lang <- current_language()

    annual_map_data <- annual_filtered_data() |>
      dplyr::group_by(iso3, country) |>
      dplyr::summarise(
        years = paste(sort(unique(year)), collapse = ", "),
        annual_cases = sum(annual_cases, na.rm = TRUE),
        reported_deaths = if (all(is.na(reported_deaths))) NA_real_ else sum(reported_deaths, na.rm = TRUE),
        .groups = "drop"
      )

    base_map <- leaflet::leaflet() |>
      leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
      leaflet::setView(lng = -75, lat = 15, zoom = 2)

    if (nrow(annual_map_data) == 0 || is.null(app_data$world_sf)) {
      return(base_map)
    }

    world_map <- app_data$world_sf |>
      dplyr::mutate(iso3_map = as.character(.data[[app_data$world_iso_column]])) |>
      dplyr::select(iso3_map, geometry)

    map_data <- world_map |>
      dplyr::inner_join(annual_map_data, by = c("iso3_map" = "iso3"))

    if (nrow(map_data) == 0) {
      return(base_map)
    }

    sf::st_agr(map_data) <- "constant"

    positive_cases <- map_data$annual_cases[!is.na(map_data$annual_cases) & map_data$annual_cases > 0]

    if (length(positive_cases) == 0) {
      positive_cases <- 1
    }

    max_positive_cases <- max(positive_cases, na.rm = TRUE)
    legend_bins <- sort(unique(c(1, pretty(c(1, max_positive_cases), n = 5))))
    legend_bins <- legend_bins[legend_bins >= 1]

    if (length(legend_bins) < 2) {
      legend_bins <- c(1, max_positive_cases + 1)
    }

    palette <- leaflet::colorBin(
      palette = c("#EAF6FD", "#9ED9F2", "#49B9E7", "#0072BC", "#003B5C"),
      domain = positive_cases,
      bins = legend_bins,
      pretty = TRUE,
      na.color = "#D9D9D9"
    )

    labels <- paste0(
      "<strong>", map_data$country, "</strong><br/>",
      tr("map_years"), ": ", map_data$years, "<br/>",
      tr("map_reported_cases"), ": ", scales::comma(map_data$annual_cases), "<br/>",
      tr("map_reported_deaths"), ": ",
      ifelse(is.na(map_data$reported_deaths), translate_text("not_available", lang), scales::comma(map_data$reported_deaths))
    )

    base_map |>
      leaflet::addPolygons(
        data = map_data,
        fillColor = ~ifelse(is.na(annual_cases) | annual_cases == 0, "#D9D9D9", palette(annual_cases)),
        color = "#FFFFFF",
        weight = 1,
        opacity = 1,
        fillOpacity = 0.85,
        smoothFactor = 0.2,
        label = lapply(labels, htmltools::HTML),
        highlightOptions = leaflet::highlightOptions(
          weight = 2,
          color = paho_colors$navy,
          bringToFront = TRUE
        )
      ) |>
      leaflet::addLegend(
        position = "bottomright",
        pal = palette,
        values = positive_cases,
        title = tr("legend_annual_cases"),
        opacity = 0.85
      )
  })

  output$top_countries_plot <- plotly::renderPlotly({
    validate_app_data()
    lang <- current_language()

    top_data <- annual_filtered_data() |>
      dplyr::group_by(country) |>
      dplyr::summarise(
        annual_cases = sum(annual_cases, na.rm = TRUE),
        reported_deaths = if (all(is.na(reported_deaths))) NA_real_ else sum(reported_deaths, na.rm = TRUE),
        years = paste(sort(unique(year)), collapse = ", "),
        .groups = "drop"
      ) |>
      dplyr::filter(!is.na(annual_cases)) |>
      dplyr::slice_max(order_by = annual_cases, n = 10, with_ties = FALSE) |>
      dplyr::arrange(annual_cases)

    if (nrow(top_data) == 0) {
      return(plotly::plotly_empty() |> plotly::layout(title = tr("plot_no_annual_data")))
    }

    plotly::plot_ly(
      data = top_data,
      x = ~annual_cases,
      y = ~reorder(country, annual_cases),
      type = "bar",
      orientation = "h",
      marker = list(color = paho_colors$blue),
      text = ~paste0(
        "<b>", country, "</b><br>",
        tr("map_years"), ": ", years, "<br>",
        tr("map_reported_cases"), ": ", scales::comma(annual_cases), "<br>",
        tr("map_reported_deaths"), ": ", ifelse(is.na(reported_deaths), translate_text("not_available", lang), scales::comma(reported_deaths))
      ),
      hoverinfo = "text"
    ) |>
      plotly::layout(
        margin = list(l = 140, r = 20, t = 10, b = 55),
        xaxis = list(title = tr("axis_annual_cases")),
        yaxis = list(title = ""),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)"
      )
  })

  output$weekly_trend_plot <- plotly::renderPlotly({
    validate_app_data()
    lang <- current_language()
    week_range <- selected_week_range()

    if ((input$weekly_view %||% "country") == "grouped") {
      plot_data <- expanded_weekly_data() |>
        dplyr::group_by(year, ew) |>
        dplyr::summarise(
          weekly_cases = if (all(is.na(plot_cases))) NA_real_ else sum(plot_cases, na.rm = TRUE),
          countries_with_data = sum(!is.na(plot_cases)),
          countries_without_data = sum(is.na(plot_cases)),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          country = translate_text("weekly_group_country", lang),
          series_label = paste(translate_text("weekly_group_label", lang), year),
          state_report = dplyr::case_when(
            is.na(weekly_cases) ~ "without_data",
            weekly_cases > 0 ~ "with_cases",
            weekly_cases == 0 ~ "without_cases"
          ),
          plot_cases = weekly_cases
        ) |>
        dplyr::group_by(series_label) |>
        dplyr::arrange(ew, .by_group = TRUE) |>
        dplyr::mutate(trend_3w = rolling_mean_3(plot_cases)) |>
        dplyr::ungroup() |>
        dplyr::filter(dplyr::between(ew, week_range[1], week_range[2]))
    } else {
      plot_data <- expanded_weekly_data() |>
        dplyr::group_by(series_label) |>
        dplyr::arrange(ew, .by_group = TRUE) |>
        dplyr::mutate(
          trend_3w = rolling_mean_3(plot_cases),
          countries_with_data = NA_integer_,
          countries_without_data = NA_integer_
        ) |>
        dplyr::ungroup() |>
        dplyr::filter(dplyr::between(ew, week_range[1], week_range[2]))
    }

    if (nrow(plot_data) == 0) {
      return(plotly::plotly_empty() |> plotly::layout(title = tr("plot_no_weekly_data")))
    }

    plot_data <- plot_data |>
      dplyr::mutate(
        state_report_label = translate_state_report(state_report, lang = lang),
        cases_label = ifelse(is.na(weekly_cases), translate_text("state_without_data", lang), scales::comma(weekly_cases)),
        trend_label = ifelse(is.na(trend_3w), translate_text("not_available", lang), scales::comma(trend_3w, accuracy = 0.1))
      )

    enabled_layers <- input$weekly_layers %||% c("bars", "trend")
    plot_object <- plotly::plot_ly()

    if ("bars" %in% enabled_layers) {
      plot_object <- plot_object |>
        plotly::add_bars(
          data = plot_data,
          x = ~ew,
          y = ~plot_cases,
          color = ~series_label,
          colors = c(paho_colors$blue, paho_colors$teal, paho_colors$cyan, paho_colors$green, paho_colors$navy, paho_colors$red),
          opacity = 0.58,
          hoverinfo = "text",
          text = ~paste0(
            "<b>", country, "</b><br>",
            tr("hover_year"), ": ", year, "<br>",
            tr("hover_epi_week"), ": ", ew, "<br>",
            tr("hover_cases"), ": ", cases_label,
            "<br>", tr("hover_state"), ": ", state_report_label,
            ifelse(
              is.na(countries_with_data),
              "",
              paste0(
                "<br>", tr("hover_countries_with_data"), ": ", countries_with_data,
                "<br>", tr("hover_countries_without_data"), ": ", countries_without_data
              )
            )
          )
        )
    }

    if ("trend" %in% enabled_layers) {
      plot_object <- plot_object |>
        plotly::add_lines(
          data = plot_data,
          x = ~ew,
          y = ~trend_3w,
          color = ~series_label,
          colors = c(paho_colors$navy, paho_colors$teal, paho_colors$cyan, paho_colors$green, paho_colors$blue, paho_colors$red),
          line = list(width = 3),
          hoverinfo = "text",
          text = ~paste0(
            "<b>", country, "</b><br>",
            tr("hover_year"), ": ", year, "<br>",
            tr("hover_epi_week"), ": ", ew, "<br>",
            tr("hover_moving_average"), ": ", trend_label,
            ifelse(
              is.na(countries_with_data),
              "",
              paste0(
                "<br>", tr("hover_countries_with_data"), ": ", countries_with_data,
                "<br>", tr("hover_countries_without_data"), ": ", countries_without_data
              )
            )
          ),
          connectgaps = FALSE
        )
    }

    if (!any(c("bars", "trend") %in% enabled_layers)) {
      return(plotly::plotly_empty() |> plotly::layout(title = tr("plot_no_layers")))
    }

    plot_object |>
      plotly::layout(
        margin = list(l = 65, r = 25, t = 10, b = 70),
        legend = list(orientation = "h", y = -0.24),
        barmode = "group",
        xaxis = list(title = tr("axis_epi_week"), dtick = 1),
        yaxis = list(title = tr("axis_weekly_cases"), rangemode = "tozero"),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)"
      )
  })

  output$deaths_plot <- plotly::renderPlotly({
    validate_app_data()
    lang <- current_language()

    deaths_data <- quality_filtered_data() |>
      dplyr::filter(!is.na(reported_deaths)) |>
      dplyr::group_by(country) |>
      dplyr::summarise(
        reported_deaths = sum(reported_deaths, na.rm = TRUE),
        annual_cases = sum(annual_cases, na.rm = TRUE),
        years = paste(sort(unique(year)), collapse = ", "),
        .groups = "drop"
      ) |>
      dplyr::arrange(reported_deaths)

    if (nrow(deaths_data) == 0) {
      return(plotly::plotly_empty() |> plotly::layout(title = tr("plot_no_deaths")))
    }

    plotly::plot_ly(
      data = deaths_data,
      x = ~reported_deaths,
      y = ~reorder(country, reported_deaths),
      type = "bar",
      orientation = "h",
      marker = list(color = paho_colors$red),
      text = ~paste0(
        "<b>", country, "</b><br>",
        tr("map_years"), ": ", years, "<br>",
        tr("map_reported_deaths"), ": ", scales::comma(reported_deaths), "<br>",
        tr("map_reported_cases"), ": ", scales::comma(annual_cases)
      ),
      hoverinfo = "text"
    ) |>
      plotly::layout(
        margin = list(l = 140, r = 20, t = 10, b = 55),
        xaxis = list(title = tr("axis_reported_deaths")),
        yaxis = list(title = ""),
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)"
      )
  })

  output$annual_summary_table <- DT::renderDataTable({
    validate_app_data()

    DT::datatable(
      annual_summary_table_data(),
      colnames = annual_summary_colnames(),
      rownames = FALSE,
      filter = "top",
      options = datatable_options()
    )
  })

  output$weekly_detail_table <- DT::renderDataTable({
    validate_app_data()

    DT::datatable(
      weekly_detail_table_data(),
      colnames = weekly_detail_colnames(),
      rownames = FALSE,
      filter = "top",
      options = datatable_options()
    )
  })

  output$quality_table <- DT::renderDataTable({
    validate_app_data()

    DT::datatable(
      quality_table_data(),
      colnames = quality_colnames(),
      rownames = FALSE,
      filter = "top",
      options = datatable_options()
    )
  })

  output$download_annual_table <- shiny::downloadHandler(
    filename = function() {
      paste0(translate_text("filename_annual", current_language()), paste(selected_years(), collapse = "-"), ".csv")
    },
    content = function(file) {
      utils::write.csv(
        localize_table_columns(annual_summary_table_data(), annual_summary_colnames()),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )

  output$download_weekly_table <- shiny::downloadHandler(
    filename = function() {
      week_range <- selected_week_range()
      translate_text("filename_weekly", current_language(), week_range[1], week_range[2])
    },
    content = function(file) {
      utils::write.csv(
        localize_table_columns(weekly_detail_table_data(), weekly_detail_colnames()),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )

  output$download_quality_table <- shiny::downloadHandler(
    filename = function() {
      paste0(translate_text("filename_quality", current_language()), paste(selected_years(), collapse = "-"), ".csv")
    },
    content = function(file) {
      utils::write.csv(
        localize_table_columns(quality_table_data(), quality_colnames()),
        file,
        row.names = FALSE,
        na = ""
      )
    }
  )
}
