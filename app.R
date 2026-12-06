# Convenience wrapper for local development.
# PARAMCD, the grouping column, and the population flag in the demo are teal.picks selectors (see inst/examples/app.R).
# Usage from the repository root:
#   shiny::runApp("app.R")

demo_app <- file.path("inst", "examples", "app.R")
if (file.exists(demo_app) && requireNamespace("pkgload", quietly = TRUE)) {
  pkgload::load_all(quiet = TRUE)
} else if (!requireNamespace("tm.ttni", quietly = TRUE)) {
  stop("Install tm.ttni (or install pkgload and run from the repository root).", call. = FALSE)
}

app_path <- if (file.exists(demo_app)) demo_app else system.file("examples", "app.R", package = "tm.ttni")
shiny::runApp(app_path, launch.browser = TRUE)
