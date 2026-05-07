# AGENTS.md

## Purpose
This repository is an R Shiny dashboard for measles surveillance in the Americas. These instructions help AI coding agents understand the project structure, key runtime conventions, and where to make safe changes.

## Key files
- `global.R` – loads required packages, sets PAHO/OPS colors, defines translations, and sources `R/preprocess.R`.
- `ui.R` – Shiny user interface, filters, layout, and page structure.
- `server.R` – reactive logic, validation, KPI calculations, charts, maps, tables, and download handlers.
- `R/preprocess.R` – data ingestion, normalization, column harmonization, and defensive checks.
- `README.md` – contains install and run instructions for the app.
- `data/` – source data files used by the dashboard.
- `www/paho-theme.css` – theme and visual styling for the UI.

## Important conventions
- This is a single Shiny app, not an R package.
- Run from the project root using `shiny::runApp()` or by opening `sarampion-rutinario.Rproj` in RStudio.
- Dependencies are declared explicitly via `library()` calls in `global.R`, `ui.R`, and `server.R`. Do not remove or simplify these declarations without verifying Shiny runtime requirements.
- The app supports Spanish and English translations via `app_i18n` and `translate_text()`.
- Weekly data missingness is not interpreted as zero. The category `Sin datos registrados` is intentionally preserved and should remain explicit.
- `global.R` and `R/preprocess.R` perform the core data preparation; changes to `ui.R`/`server.R` should preserve data validation and consistency checks.

## How to validate changes
- Use the README instructions to install packages and run the app locally.
- Confirm UI and server behavior in both language modes (`es` and `en`).
- Verify map, weekly trend, annual summary, and quality control outputs after data or logic changes.

## Notes for AI agents
- Prefer small, targeted improvements over broad refactors for this Shiny dashboard.
- If modifying translation keys, update both `es` and `en` sections consistently.
- Keep `shinyapps.io` compatibility in mind when changing package loading or app structure.
