# =========================================================
# Preprocesamiento y homologación de datos
# =========================================================

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

find_input_file <- function(file_name) {
  candidate_paths <- c(file_name, file.path("data", file_name))
  existing_path <- candidate_paths[file.exists(candidate_paths)][1]

  if (is.na(existing_path)) {
    stop(
      paste0(
        "No se encontró el archivo requerido '", file_name,
        "'. Se buscó en la raíz del proyecto y en data/."
      ),
      call. = FALSE
    )
  }

  existing_path
}

choose_weekly_sheet <- function(workbook_path) {
  sheet_names <- readxl::excel_sheets(workbook_path)
  normalized_sheet_names <- janitor::make_clean_names(sheet_names)

  non_reference <- !stringr::str_detect(
    normalized_sheet_names,
    "reference|references|referees|metadata|meta|dictionary|catalog"
  )

  preferred_sheet <- non_reference &
    stringr::str_detect(normalized_sheet_names, "adm0|admin0|country") &
    stringr::str_detect(normalized_sheet_names, "case")

  if (any(preferred_sheet)) {
    return(sheet_names[which(preferred_sheet)[1]])
  }

  if (any(non_reference)) {
    return(sheet_names[which(non_reference)[1]])
  }

  stop("No se encontró una hoja analítica válida en el archivo semanal.", call. = FALSE)
}

normalize_character <- function(x) {
  x |>
    as.character() |>
    stringr::str_squish() |>
    dplyr::na_if("")
}

parse_numeric_safe <- function(x) {
  readr::parse_number(as.character(x), na = c("", "NA", "N/A", "NULL", "NaN"))
}

pick_column <- function(data, aliases, field_label, required = TRUE) {
  matched_column <- aliases[aliases %in% names(data)][1]

  if (is.na(matched_column) && required) {
    stop(
      paste0(
        "No se encontró la columna requerida para '", field_label, "'. ",
        "Variantes aceptadas: ", paste(aliases, collapse = ", "), "."
      ),
      call. = FALSE
    )
  }

  matched_column
}

annual_aliases <- list(
  country = c("country", "country_name", "place", "admin0", "pais", "ctry_iso_n"),
  iso3 = c("iso3", "iso3_code", "iso3c", "country_code", "ctry_isoa3", "adm0_iso3"),
  year = c("year", "data_year", "report_year", "anio", "ano"),
  cases = c("cases", "case", "total_cases", "reported_cases"),
  deaths = c("deaths", "death", "reported_deaths", "death_reported"),
  latitude = c("latitude", "lat", "y"),
  longitude = c("longitude", "long", "lon", "lng", "x")
)

weekly_aliases <- list(
  country = c("country", "country_name", "place", "admin0", "pais", "ctry_iso_n"),
  iso3 = c("iso3", "iso3_code", "iso3c", "country_code", "ctry_isoa3", "adm0_iso3"),
  year = c("year", "data_year", "report_year", "anio", "ano"),
  ew = c("ew", "epi_week", "epiweek", "epidemiological_week", "week", "semana_epidemiologica"),
  cases = c("cases", "case", "total_cases", "reported_cases"),
  source = c("source", "origen", "data_source", "fuente", "source_name"),
  latitude = c("latitude", "lat", "y"),
  longitude = c("longitude", "long", "lon", "lng", "x")
)

harmonize_annual_data <- function(raw_data) {
  clean_data <- raw_data
  names(clean_data) <- janitor::make_clean_names(names(clean_data))

  column_map <- list(
    country = pick_column(clean_data, annual_aliases$country, "país"),
    iso3 = pick_column(clean_data, annual_aliases$iso3, "ISO3"),
    year = pick_column(clean_data, annual_aliases$year, "año"),
    cases = pick_column(clean_data, annual_aliases$cases, "casos anuales"),
    deaths = pick_column(clean_data, annual_aliases$deaths, "muertes reportadas"),
    latitude = pick_column(clean_data, annual_aliases$latitude, "latitud", required = FALSE),
    longitude = pick_column(clean_data, annual_aliases$longitude, "longitud", required = FALSE)
  )

  harmonized <- tibble::tibble(
    country = normalize_character(clean_data[[column_map$country]]),
    iso3 = normalize_character(clean_data[[column_map$iso3]]) |> stringr::str_to_upper(),
    year = parse_numeric_safe(clean_data[[column_map$year]]) |> as.integer(),
    annual_cases = parse_numeric_safe(clean_data[[column_map$cases]]),
    reported_deaths = parse_numeric_safe(clean_data[[column_map$deaths]]),
    latitude = if (!is.na(column_map$latitude)) parse_numeric_safe(clean_data[[column_map$latitude]]) else NA_real_,
    longitude = if (!is.na(column_map$longitude)) parse_numeric_safe(clean_data[[column_map$longitude]]) else NA_real_
  ) |>
    dplyr::filter(!is.na(country), !is.na(iso3), !is.na(year)) |>
    dplyr::arrange(year, country)

  if (nrow(harmonized) == 0) {
    stop("La base anual no contiene filas válidas tras la homologación.", call. = FALSE)
  }

  if (anyDuplicated(harmonized[c("iso3", "year")]) > 0) {
    stop("La base anual tiene duplicados para combinaciones país-año.", call. = FALSE)
  }

  list(data = harmonized, mapping = column_map)
}

harmonize_weekly_data <- function(raw_data) {
  clean_data <- raw_data
  names(clean_data) <- janitor::make_clean_names(names(clean_data))

  column_map <- list(
    country = pick_column(clean_data, weekly_aliases$country, "país"),
    iso3 = pick_column(clean_data, weekly_aliases$iso3, "ISO3"),
    year = pick_column(clean_data, weekly_aliases$year, "año"),
    ew = pick_column(clean_data, weekly_aliases$ew, "semana epidemiológica"),
    cases = pick_column(clean_data, weekly_aliases$cases, "casos semanales"),
    source = pick_column(clean_data, weekly_aliases$source, "fuente semanal", required = FALSE),
    latitude = pick_column(clean_data, weekly_aliases$latitude, "latitud", required = FALSE),
    longitude = pick_column(clean_data, weekly_aliases$longitude, "longitud", required = FALSE)
  )

  harmonized <- tibble::tibble(
    country = normalize_character(clean_data[[column_map$country]]),
    iso3 = normalize_character(clean_data[[column_map$iso3]]) |> stringr::str_to_upper(),
    year = parse_numeric_safe(clean_data[[column_map$year]]) |> as.integer(),
    ew = parse_numeric_safe(clean_data[[column_map$ew]]) |> as.integer(),
    weekly_cases = parse_numeric_safe(clean_data[[column_map$cases]]),
    source = if (!is.na(column_map$source)) normalize_character(clean_data[[column_map$source]]) else NA_character_,
    latitude = if (!is.na(column_map$latitude)) parse_numeric_safe(clean_data[[column_map$latitude]]) else NA_real_,
    longitude = if (!is.na(column_map$longitude)) parse_numeric_safe(clean_data[[column_map$longitude]]) else NA_real_
  ) |>
    dplyr::filter(!is.na(country), !is.na(iso3), !is.na(year), !is.na(ew)) |>
    dplyr::arrange(year, country, ew)

  if (nrow(harmonized) == 0) {
    stop("La base semanal no contiene filas válidas tras la homologación.", call. = FALSE)
  }

  if (anyDuplicated(harmonized[c("iso3", "year", "ew")]) > 0) {
    stop("La base semanal tiene duplicados para combinaciones país-año-semana.", call. = FALSE)
  }

  list(data = harmonized, mapping = column_map)
}

create_consistency_status <- function(annual_cases, weekly_sum) {
  dplyr::case_when(
    is.na(annual_cases) & !is.na(weekly_sum) ~ "Sin dato anual oficial; solo fuente semanal",
    !is.na(annual_cases) & is.na(weekly_sum) ~ "Sin información semanal disponible",
    is.na(annual_cases) & is.na(weekly_sum) ~ "Sin datos en ambas fuentes",
    annual_cases - weekly_sum == 0 ~ "Consistente entre fuentes",
    annual_cases - weekly_sum > 0 ~ "Total anual mayor que suma semanal",
    annual_cases - weekly_sum < 0 ~ "Suma semanal mayor que total anual",
    TRUE ~ "Revisar consistencia"
  )
}

get_world_iso_column <- function(world_sf) {
  iso_candidates <- c("iso_a3", "adm0_a3", "iso_a3_eh")
  matched_iso <- iso_candidates[iso_candidates %in% names(world_sf)][1]

  if (is.na(matched_iso)) {
    stop("No se encontró una columna ISO3 compatible en la geometría mundial.", call. = FALSE)
  }

  matched_iso
}

initialize_app_data <- function(annual_file_name, weekly_file_name) {
  tryCatch(
    {
      annual_path <- find_input_file(annual_file_name)
      weekly_path <- find_input_file(weekly_file_name)
      weekly_sheet <- choose_weekly_sheet(weekly_path)

      annual_result <- readr::read_csv(annual_path, show_col_types = FALSE) |>
        harmonize_annual_data()

      weekly_result <- readxl::read_excel(weekly_path, sheet = weekly_sheet) |>
        harmonize_weekly_data()

      annual_data <- annual_result$data
      weekly_data <- weekly_result$data

      country_catalog <- dplyr::bind_rows(
        annual_data |> dplyr::select(year, iso3, country),
        weekly_data |> dplyr::select(year, iso3, country)
      ) |>
        dplyr::filter(!is.na(country), !is.na(iso3), !is.na(year)) |>
        dplyr::distinct(year, iso3, .keep_all = TRUE) |>
        dplyr::arrange(year, country)

      weekly_summary <- weekly_data |>
        dplyr::group_by(year, iso3) |>
        dplyr::summarise(
          country_weekly = dplyr::first(country),
          week_max_available = max(ew, na.rm = TRUE),
          weekly_sum_available = sum(weekly_cases, na.rm = TRUE),
          .groups = "drop"
        )

      annual_summary <- annual_data |>
        dplyr::group_by(year, iso3) |>
        dplyr::summarise(
          country_annual = dplyr::first(country),
          annual_cases = dplyr::first(annual_cases),
          reported_deaths = dplyr::first(reported_deaths),
          latitude = dplyr::first(latitude),
          longitude = dplyr::first(longitude),
          .groups = "drop"
        )

      consistency_table <- dplyr::full_join(annual_summary, weekly_summary, by = c("year", "iso3")) |>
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
          week_max_available,
          weekly_sum_available,
          difference_annual_vs_weekly,
          consistency_status,
          latitude,
          longitude
        ) |>
        dplyr::arrange(year, country)

      world_sf <- tryCatch(
        rnaturalearth::ne_countries(scale = "medium", returnclass = "sf"),
        error = function(e) NULL
      )

      world_iso_column <- NULL
      geometry_warning <- NULL

      if (!is.null(world_sf)) {
        world_iso_column <- get_world_iso_column(world_sf)
        sf::st_agr(world_sf) <- "constant"
      } else {
        geometry_warning <- paste(
          "No fue posible cargar la geometría de países para el mapa coroplético.",
          "La app seguirá funcionando con tablas y gráficos."
        )
      }

      list(
        ok = TRUE,
        error_message = NULL,
        annual_path = annual_path,
        weekly_path = weekly_path,
        weekly_sheet = weekly_sheet,
        annual_mapping = annual_result$mapping,
        weekly_mapping = weekly_result$mapping,
        annual_data = annual_data,
        weekly_data = weekly_data,
        country_catalog = country_catalog,
        consistency_table = consistency_table,
        year_choices = sort(unique(country_catalog$year), decreasing = TRUE),
        world_sf = world_sf,
        world_iso_column = world_iso_column,
        geometry_warning = geometry_warning
      )
    },
    error = function(e) {
      list(
        ok = FALSE,
        error_message = conditionMessage(e),
        annual_path = NULL,
        weekly_path = NULL,
        weekly_sheet = NULL,
        annual_mapping = NULL,
        weekly_mapping = NULL,
        annual_data = tibble::tibble(),
        weekly_data = tibble::tibble(),
        country_catalog = tibble::tibble(),
        consistency_table = tibble::tibble(),
        year_choices = numeric(0),
        world_sf = NULL,
        world_iso_column = NULL,
        geometry_warning = NULL
      )
    }
  )
}
