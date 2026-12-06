#' Drop the teal.picks warning about an eager `selected` and delayed `choices`.
#'
#' @keywords internal
#' @noRd
muffle_pick_delayed <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) if (inherits(w, "pick_delayed")) invokeRestart("muffleWarning")
  )
}


#' @keywords internal
#' @noRd
clean_chr <- function(x) {
  x <- as.character(x)
  x[!is.na(x) & nzchar(x)]
}


#' @keywords internal
#' @noRd
assert_single_pick <- function(slot, arg_name) {
  if (!identical(attr(slot, "multiple", exact = TRUE), FALSE)) {
    stop(
      sprintf("`multiple` metadata does not match the requirement for `%s`.", arg_name),
      " Please set multiple = FALSE in the picks object.",
      call. = FALSE
    )
  }
}


#' @keywords internal
#' @noRd
build_picks <- function(dataname, variables, values = NULL) {
  ds <- if (is.character(dataname)) {
    teal.picks::datasets(choices = dataname, selected = dataname)
  } else {
    dataname
  }
  do.call(teal.picks::picks, Filter(Negate(is.null), list(ds, variables, values)))
}


#' @keywords internal
#' @noRd
fixed_paramcd_var <- function(var = "PARAMCD") {
  teal.picks::variables(choices = var, selected = var, multiple = FALSE, fixed = TRUE)
}


#' @keywords internal
#' @noRd
deprecate_picks_arg <- function(what, details) {
  lifecycle::deprecate_warn(
    when = "0.1.0",
    what = I(what),
    with = I("`teal.picks::picks()`"),
    details = details
  )
}


#' Keep a caller-supplied picks object on the single-value PARAMCD contract.
#'
#' @keywords internal
#' @noRd
ensure_paramcd_picks <- function(x, tte_name, paramcd) {
  vars <- x$variables %||% fixed_paramcd_var()
  vals <- x$values %||% muffle_pick_delayed(
    teal.picks::values(selected = paramcd, multiple = FALSE)
  )
  assert_single_pick(vals, "cat")
  if (!is.null(x$datasets) && !is.null(x$variables) && !is.null(x$values)) {
    return(x)
  }
  muffle_pick_delayed(build_picks(x$datasets %||% tte_name, vars, vals))
}


#' Convert a legacy `choices_selected` PARAMCD spec into picks.
#'
#' @keywords internal
#' @noRd
choices_selected_to_paramcd_picks <- function(x, tte_name) {
  selected <- clean_chr(unlist(x$selected, use.names = FALSE))
  if (length(selected) != 1L) {
    stop("`cat` must select exactly one PARAMCD.", call. = FALSE)
  }
  var_name <- attr(x$choices, "var_choices", exact = TRUE)
  var_name <- if (length(var_name)) as.character(var_name[[1L]]) else "PARAMCD"
  fixed <- isTRUE(x$fixed)

  vals <- if (is.null(x$choices) || inherits(x$choices, "delayed_data")) {
    muffle_pick_delayed(teal.picks::values(selected = selected, multiple = FALSE, fixed = fixed))
  } else {
    choices <- unique(clean_chr(x$choices))
    teal.picks::values(
      choices = unique(c(if (!selected %in% choices) selected, choices)),
      selected = selected,
      multiple = FALSE,
      fixed = fixed
    )
  }
  muffle_pick_delayed(build_picks(tte_name, fixed_paramcd_var(var_name), vals))
}


#' One column on one dataset, single selection.
#'
#' @keywords internal
#' @noRd
column_picks <- function(dataname, choices, selected) {
  checkmate::assert_string(dataname)
  choices <- unique(clean_chr(choices))
  checkmate::assert_character(choices, min.len = 1L, any.missing = FALSE)
  selected <- as.character(selected[[1L]])
  checkmate::assert_string(selected, min.chars = 1L)
  build_picks(
    dataname,
    teal.picks::variables(
      choices = unique(c(if (!selected %in% choices) selected, choices)),
      selected = selected,
      multiple = FALSE
    )
  )
}


#' Require a single-column [`teal.picks::picks`] object and attach `dataname` when needed.
#'
#' @keywords internal
#' @noRd
ensure_column_picks <- function(x, dataname, arg_name) {
  if (is.null(x$variables)) {
    stop(sprintf("`%s` must include a variables() step.", arg_name), call. = FALSE)
  }
  assert_single_pick(x$variables, arg_name)
  if (!is.null(x$datasets)) return(x)
  build_picks(dataname, x$variables, x$values)
}


#' Coerce a column selector to [`teal.picks::picks`].
#'
#' @keywords internal
#' @noRd
migrate_column_selector_to_picks <- function(x, # nolint: object_length_linter.
                                             dataname,
                                             choices,
                                             selected,
                                             arg_name) {
  if (is.null(x)) return(column_picks(dataname, choices, selected))
  if (inherits(x, "picks")) return(ensure_column_picks(x, dataname, arg_name))
  if (is.character(x)) {
    deprecate_picks_arg(
      sprintf("`%s` = 'character vector'", arg_name),
      paste(
        "Pass `teal.picks::picks()` with `datasets()` and `variables()` (`multiple = FALSE`).",
        "Support for a character vector of column names is deprecated."
      )
    )
    cols <- clean_chr(x)
    if (length(cols) < 1L) {
      stop(sprintf("`%s` must name at least one column.", arg_name), call. = FALSE)
    }
    return(column_picks(dataname, cols, cols[[1L]]))
  }
  stop(
    sprintf("`%s` must be a `teal.picks::picks()` object or a character vector of column names.", arg_name),
    call. = FALSE
  )
}


#' Build the population-flag column pick.
#'
#' @keywords internal
#' @noRd
migrate_population_to_picks <- function(population_var, population_choices, adsl_name) {
  if (inherits(population_var, "picks")) {
    return(ensure_column_picks(population_var, adsl_name, "population_var"))
  }
  default_choices <- c("SAFFL", "ITTFL")
  if (is.null(population_var) && is.null(population_choices)) {
    return(column_picks(adsl_name, default_choices, "SAFFL"))
  }

  deprecate_picks_arg(
    "`population_var` / `population_choices`",
    paste(
      "Pass `population_var` as `teal.picks::picks()` with `datasets()` and `variables()` (`multiple = FALSE`).",
      "Support for a column name plus `population_choices` is deprecated."
    )
  )
  if (!is.null(population_choices) && !is.character(population_choices)) {
    stop("`population_choices` must be a character vector of flag columns.", call. = FALSE)
  }
  choices <- clean_chr(population_choices %||% default_choices)
  if (length(choices) < 1L) {
    stop("`population_choices` must name at least one column.", call. = FALSE)
  }
  selected <- if (is.character(population_var) && length(population_var) == 1L && nzchar(population_var)) {
    population_var
  } else if (is.null(population_var)) {
    if ("SAFFL" %in% choices) "SAFFL" else choices[[1L]]
  } else {
    stop("`population_var` must be a column name or a `teal.picks::picks()` object.", call. = FALSE)
  }
  column_picks(adsl_name, choices, selected)
}


#' Coerce `cat` to one PARAMCD [`teal.picks::picks`] object.
#'
#' @keywords internal
#' @noRd
migrate_cat_to_picks <- function(cat, tte_name, paramcd) {
  if (is.null(cat) || inherits(cat, "picks")) {
    return(ensure_paramcd_picks(cat %||% list(), tte_name, paramcd))
  }
  if (inherits(cat, "choices_selected")) {
    deprecate_picks_arg(
      "`cat` = `choices_selected`",
      paste(
        "Pass `teal.picks::picks()` with `datasets()`, `variables()`, and `values()`.",
        "Support for legacy `teal.transform::choices_selected()` is deprecated."
      )
    )
    return(choices_selected_to_paramcd_picks(cat, tte_name))
  }
  stop("`cat` must be a `teal.picks::picks()` object or a legacy `choices_selected`.", call. = FALSE)
}


#' Non-missing, non-empty `selected` entries on one teal.picks slot.
#'
#' @keywords internal
#' @noRd
slot_selected <- function(slot) {
  if (is.null(slot)) character(0) else clean_chr(slot$selected)
}


#' Character column name stored on an unresolved column pick, or `default`.
#'
#' @keywords internal
#' @noRd
column_fallback <- function(picks, default) {
  sel <- picks$variables$selected
  if (is.character(sel) && length(sel) == 1L && !is.na(sel) && nzchar(sel)) sel else default
}


#' Length-1 column name from a resolved column pick.
#'
#' @keywords internal
#' @noRd
selected_pick_column <- function(resolved, fallback) {
  sel <- slot_selected(resolved$variables)
  if (length(sel) == 1L) sel else fallback
}


#' Badge text for one slot: comma-separated selection, or `"~"` when empty.
#'
#' @keywords internal
#' @noRd
pick_slot_text <- function(slot) {
  sel <- slot_selected(slot)
  if (length(sel)) paste(sel, collapse = ", ") else "~"
}


#' Visible badge text for one teal.picks selector.
#'
#' The upstream badge prints every slot, so the dataset name is prefixed
#' onto the column. The dataset stays on the tooltip (`datasets:` / `variables:`).
#'
#' @keywords internal
#' @noRd
variable_badge_label <- function(pick) {
  variable <- pick_slot_text(pick$variables)
  dataset <- pick_slot_text(pick$datasets)
  shiny::tags$span(
    title = sprintf("datasets: %s\nvariables: %s", dataset, variable),
    variable
  )
}


#' Encoding-panel picks control whose badge shows the column name only.
#'
#' @keywords internal
#' @noRd
pick_ui <- function(ns, input_id, picks, label = NULL) {
  fixed <- all(vapply(picks, teal.picks::is_pick_fixed, logical(1)))
  label_id <- ns(paste0(input_id, "_label"))
  badge_ui <- utils::getFromNamespace(if (fixed) "badge_fixed" else "badge_dropdown", "teal.picks")
  ui <- teal.picks::picks_ui(
    ns(input_id),
    picks,
    container = function(content, id, label) {
      # `label` is the upstream summary, which prefixes the dataset name.
      badge_ui(id = id, label = shiny::uiOutput(label_id, inline = TRUE), content = content)
    }
  )
  if (is.null(label)) ui else shiny::tags$div(shiny::tags$label(label), ui)
}
