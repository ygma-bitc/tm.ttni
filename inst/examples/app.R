# Local teal validation app for tm_t_ttni()
#
# Data priority:
#   1. Existing ADSL / ADTTE objects in the global environment
#   2. Local CDISC Pilot XPTs in data-raw/ (adsl.xpt, adtte.xpt)
#   3. random.cdisc.data::cadsl / cadtte when available
#   4. Fully synthetic mock data via make_synthetic_ttni_data()
#
# The three-arm (HR off) example is the public CDISC Pilot study
# (Placebo / Xanomeline High Dose / Xanomeline Low Dose).
#
# CDISC Pilot source (attribute to CDISC; do not commit XPTs):
#   https://github.com/cdisc-org/sdtm-adam-pilot-project

suppressPackageStartupMessages({
  library(shiny)
  library(teal)
  library(teal.data)
  library(teal.picks)
  library(tm.ttni)
})

if (identical(getOption("teal.lockfile.mode", "auto"), "auto") &&
    (!requireNamespace("mirai", quietly = TRUE) || !requireNamespace("renv", quietly = TRUE))) {
  options(teal.lockfile.mode = "disabled")
}

pick_object <- function(...) {
  for (nm in c(...)) {
    if (exists(nm, envir = .GlobalEnv, inherits = FALSE)) {
      return(get(nm, envir = .GlobalEnv))
    }
  }
  NULL
}

find_data_raw_file <- function(filename) {
  candidates <- file.path(c("data-raw", "../data-raw", "../../data-raw"), filename)
  existing <- candidates[file.exists(candidates)]
  if (length(existing)) normalizePath(existing[[1L]], winslash = "/", mustWork = TRUE)
}

wrap_tte_source <- function(raw_adsl, raw_adtte, source, default_avalu = NULL) {
  adsl <- standardize_adsl(raw_adsl)
  adtte <- if (!is.null(raw_adtte)) {
    standardize_adtte(raw_adtte, adsl, default_avalu = default_avalu)
  } else {
    derive_mock_adtte(adsl)
  }
  list(ADSL = adsl, ADTTE = adtte, source = source)
}

load_cdisc_pilot_xpt <- function() {
  adsl_path <- if (requireNamespace("haven", quietly = TRUE)) find_data_raw_file("adsl.xpt")
  if (is.null(adsl_path)) return(NULL)
  adtte_path <- find_data_raw_file("adtte.xpt")
  message(
    "Loading CDISC Pilot ADaM XPTs from data-raw/ ",
    "(source: cdisc-org/sdtm-adam-pilot-project; attribute to CDISC)."
  )
  # CDISC Pilot ADTTE has no AVALU; AVAL is in days (study ~26 weeks).
  wrap_tte_source(
    haven::read_xpt(adsl_path),
    if (!is.null(adtte_path)) haven::read_xpt(adtte_path),
    source = "cdisc-pilot",
    default_avalu = "DAYS"
  )
}

load_random_cdisc_data <- function() {
  if (!requireNamespace("random.cdisc.data", quietly = TRUE)) return(NULL)
  wrap_tte_source(
    random.cdisc.data::cadsl,
    random.cdisc.data::cadtte,
    source = "random.cdisc.data"
  )
}

load_open_tte_data <- function() {
  real_adsl <- pick_object("ADSL", "adsl")
  real_adtte <- pick_object("ADTTE", "adtte", "ADAETTE", "adaette")
  if (!is.null(real_adsl) && !is.null(real_adtte)) {
    return(wrap_tte_source(real_adsl, real_adtte, source = "global-env"))
  }
  fallback <- load_cdisc_pilot_xpt()
  if (is.null(fallback)) fallback <- load_random_cdisc_data()
  fallback
}

group_picks_from_adsl <- function(adsl, dataname = "ADSL") {
  keep <- intersect(c("TRT01A", "COUNTRY", "RACE", "SEX"), names(adsl))
  if (!length(keep)) keep <- "TRT01A"
  teal.picks::picks(
    teal.picks::datasets(choices = dataname, selected = dataname),
    teal.picks::variables(choices = keep, selected = keep[[1L]], multiple = FALSE)
  )
}

make_tte_module <- function(label,
                            adsl,
                            adsl_name,
                            tte_name,
                            paramcd = "TTNI",
                            timepoints,
                            show_total = NULL) {
  tm_t_ttni(
    label = label,
    adsl_name = adsl_name,
    tte_name = tte_name,
    paramcd = paramcd,
    group_vars = group_picks_from_adsl(adsl, dataname = adsl_name),
    timepoints = timepoints,
    show_total = show_total
  )
}

two <- make_synthetic_ttni_data(design = "two_arm", n_per_arm = 40L, seed = 20260823L)
two$ADSL$STUDYID <- "TWOARM"
two$ADTTE$STUDYID <- "TWOARM"

open_ds <- load_open_tte_data()
if (!is.null(open_ds)) {
  open_param <- if ("TTDE" %in% unique(as.character(open_ds$ADTTE$PARAMCD))) {
    "TTDE"
  } else {
    as.character(open_ds$ADTTE$PARAMCD[[1L]])
  }
  hr_off <- list(
    adsl = open_ds$ADSL,
    adtte = open_ds$ADTTE,
    adsl_name = "ADSL_OPEN",
    tte_name = "ADTTE_OPEN",
    paramcd = open_param,
    source = open_ds$source,
    label = if (identical(open_ds$source, "cdisc-pilot")) {
      "CDISC Pilot three-arm (HR off)"
    } else {
      sprintf("Open TTE data (%s, HR off)", open_param)
    }
  )
} else {
  # Offline fallback only: generic Arm A/B/C.
  three <- make_synthetic_ttni_data(design = "multi_arm", n_per_arm = 24L, seed = 20260823L)
  hr_off <- list(
    adsl = three$ADSL,
    adtte = three$ADTTE,
    adsl_name = "ADSL_THREE",
    tte_name = "ADTTE_THREE",
    paramcd = "TTNI",
    source = "synthetic",
    label = "Three-arm synthetic (HR off)"
  )
}

message(sprintf("Demo data source (HR-off lane): %s", hr_off$source))

data_args <- stats::setNames(
  list(two$ADSL, two$ADTTE, hr_off$adsl, hr_off$adtte),
  c("ADSL", "ADTTE", hr_off$adsl_name, hr_off$tte_name)
)
data_args$code <- c(
  "# ADSL / ADTTE prepared for tm_t_ttni()",
  "# Three-arm HR-off example: cdisc-org/sdtm-adam-pilot-project (attribute to CDISC)"
)

app <- teal::init(
  data = do.call(teal.data::teal_data, data_args),
  modules = teal::modules(
    make_tte_module(
      label = hr_off$label,
      adsl = hr_off$adsl,
      adsl_name = hr_off$adsl_name,
      tte_name = hr_off$tte_name,
      paramcd = hr_off$paramcd,
      timepoints = c(3, 6, 12),
      show_total = TRUE
    ),
    make_tte_module(
      label = "Two-arm synthetic (HR on)",
      adsl = two$ADSL,
      adsl_name = "ADSL",
      tte_name = "ADTTE",
      paramcd = "TTNI",
      timepoints = c(3, 6, 12, 18, 24)
    )
  )
)

shinyApp(ui = app$ui, server = app$server)
