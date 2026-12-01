test_that("two-arm TTNI table includes HR and p-value", {
  data <- synthetic_ttni_fixture("two_arm")
  tbl <- expect_no_error(
    build_ttni_table(
      adsl = data$ADSL,
      adtte = data$ADTTE,
      ref_arm = "Placebo",
      timepoints = c(6, 12)
    )
  )

  expect_s4_class(tbl, "VTableTree")
  text <- printed_table(tbl)
  expect_match(text, "Hazard Ratio")
  expect_match(text, "p-value \\(log-rank\\)")
  expect_match(text, "Number of participants with event")
  expect_match(text, "Number of participants censored")
  expect_match(text, "Mean \\(SD\\)")
  expect_match(text, "Q1, Q3")
  expect_match(text, "Min, Max")
  expect_match(text, "25%-ile")
  expect_match(text, "Median \\(95% CI\\)")
  expect_false(grepl("Median\\s+\\n\\s+95% CI", text))
  expect_false(grepl("(?m)^\\s*95% CI \\(median\\)", text, perl = TRUE))
  expect_match(text, "Design: two-arm")
  expect_false(grepl("HR not calculated", text))
})

test_that("multi-arm TTNI table omits HR and can show Total", {
  data <- synthetic_ttni_fixture("multi_arm")
  tbl <- expect_no_error(
    build_ttni_table(
      adsl = data$ADSL,
      adtte = data$ADTTE,
      timepoints = c(6, 12),
      show_total = TRUE
    )
  )

  text <- printed_table(tbl)
  expect_false(grepl("Hazard Ratio", text))
  expect_false(grepl("p-value \\(log-rank\\)", text))
  expect_match(text, "HR not calculated")
  expect_match(text, "Total")
  expect_match(text, "Arm A")
  expect_match(text, "TTNI Follow-up Time")
})

test_that("forcing compute_hr on multi-arm data still skips inferential stats", {
  data <- synthetic_ttni_fixture("multi_arm")
  expect_warning(
    tbl <- build_ttni_table(
      adsl = data$ADSL,
      adtte = data$ADTTE,
      timepoints = 6,
      compute_hr = TRUE,
      include_followup = FALSE
    ),
    regexp = "only for two-arm"
  )
  expect_false(grepl("Hazard Ratio", printed_table(tbl)))
})

test_that("rate_only landmark style drops patients-at-risk rows", {
  data <- synthetic_ttni_fixture("two_arm")
  detailed <- printed_table(build_ttni_table(
    data$ADSL,
    data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    landmark_style = "detailed",
    include_followup = FALSE
  ))
  rate_only <- printed_table(build_ttni_table(
    data$ADSL,
    data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    landmark_style = "rate_only",
    include_followup = FALSE
  ))

  expect_match(detailed, "Patients remaining at risk")
  expect_false(grepl("Patients remaining at risk", rate_only))
  expect_match(rate_only, "Kaplan-Meier survival rate")
})

test_that("method footnotes are omitted by default and optional when requested", {
  data <- synthetic_ttni_fixture("two_arm")
  plain <- printed_table(build_ttni_table(
    data$ADSL,
    data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    include_followup = FALSE
  ))
  expect_false(grepl("Product-limit \\(Kaplan-Meier\\)", plain))
  expect_false(grepl("unstratified Cox", plain))

  with_notes <- printed_table(build_ttni_table(
    data$ADSL,
    data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    include_followup = FALSE,
    footnotes = default_ttni_footnotes(compute_hr = TRUE)
  ))
  expect_match(with_notes, "Product-limit \\(Kaplan-Meier\\)")
  expect_match(with_notes, "unstratified Cox")
})

test_that("build_ttni_table() accepts a prepped object without re-reading ADSL", {
  data <- synthetic_ttni_fixture("two_arm")
  prepped <- prep_ttni_data(
    adsl = data$ADSL,
    adtte = data$ADTTE,
    paramcd = "OS",
    ref_arm = "Placebo"
  )

  tbl <- build_ttni_table(prepped = prepped, timepoints = 6, include_followup = FALSE)
  expect_match(printed_table(tbl), "Parameter: OS")
  expect_match(printed_table(tbl), "Hazard Ratio")
})

test_that("surv_stats filter uses catalog labels and native order", {
  data <- synthetic_ttni_fixture("two_arm")
  tbl <- build_ttni_table(
    adsl = data$ADSL,
    adtte = data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    include_followup = FALSE,
    surv_stats = c("range", "median_ci_3d")
  )
  text <- printed_table(tbl)
  expect_match(text, "Median \\(95% CI\\)")
  expect_match(text, "Min, Max")
  expect_false(grepl("Mean \\(SD\\)", text))
  expect_false(grepl("25%-ile", text))
  expect_false(grepl("Q1, Q3", text))
  expect_lt(regexpr("Median \\(95% CI\\)", text), regexpr("Min, Max", text))
})

test_that("legacy median and median_ci fold into one Median (95% CI) row", {
  data <- synthetic_ttni_fixture("two_arm")
  tbl <- build_ttni_table(
    adsl = data$ADSL,
    adtte = data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    include_followup = FALSE,
    surv_stats = c("median", "median_ci")
  )
  text <- printed_table(tbl)
  expect_match(text, "Median \\(95% CI\\)")
  expect_false(grepl("Mean \\(SD\\)", text))
  expect_false(grepl("Median\\s+\\n\\s+95% CI", text))
})

test_that("unknown surv_stats are ignored with a warning", {
  data <- synthetic_ttni_fixture("two_arm")
  expect_warning(
    build_ttni_table(
      data$ADSL,
      data$ADTTE,
      ref_arm = "Placebo",
      timepoints = 6,
      include_followup = FALSE,
      surv_stats = c("median_ci_3d", "not_a_stat")
    ),
    regexp = "Unknown time-to-event"
  )
})

test_that("landmark after an arm's last censoring time shows 0 at risk and NE rate", {
  data <- synthetic_ttni_fixture("two_arm")
  idx <- which(data$ADTTE$USUBJID %in% data$ADSL$USUBJID[data$ADSL$TRT01A == "Investigational"])
  data$ADTTE$AVAL[idx] <- pmin(data$ADTTE$AVAL[idx], 8)
  trunc_idx <- idx[data$ADTTE$AVAL[idx] == 8]
  data$ADTTE$CNSR[trunc_idx] <- 1L
  data$ADTTE$EVNTDESC[trunc_idx] <- "Last known alive date"
  data$ADTTE$AVAL[idx[1L]] <- 4
  data$ADTTE$CNSR[idx[1L]] <- 0L
  data$ADTTE$EVNTDESC[idx[1L]] <- "The initiation of subsequent anticancer therapy"

  tbl <- build_ttni_table(
    adsl = data$ADSL,
    adtte = data$ADTTE,
    ref_arm = "Placebo",
    timepoints = c(6, 12),
    landmark_style = "detailed",
    include_followup = TRUE,
    compute_hr = FALSE
  )

  mat <- rtables::matrix_form(tbl)$strings
  row_labels <- trimws(mat[, 1L])
  inv_col <- which(mat[1L, ] == "Investigational")
  pbo_col <- which(mat[1L, ] == "Placebo")

  tp12_start <- which(row_labels == "12 Months")
  expect_length(tp12_start, 1L)
  expect_equal(row_labels[tp12_start + 1L], "Patients remaining at risk")
  expect_equal(mat[tp12_start + 1L, inv_col], "0")
  expect_equal(mat[tp12_start + 2L, inv_col], "NE")
  expect_equal(mat[tp12_start + 3L, inv_col], "NE")
  expect_gt(as.integer(mat[tp12_start + 1L, pbo_col]), 0L)
  expect_false(identical(mat[tp12_start + 2L, pbo_col], "NE"))

  fu_start <- which(row_labels == "TTNI Follow-up Time (months)")
  fu_range_row <- fu_start + which(row_labels[(fu_start + 1L):nrow(mat)] == "Min, Max")[1L]
  expect_match(mat[fu_range_row, inv_col], "to 8\\.0")
})

test_that("shared EVNTDESC text across event and censored rows does not overwrite counts", {
  data <- synthetic_ttni_fixture("two_arm")
  ev_idx <- which(data$ADTTE$CNSR == 0L)[1L]
  cn_idx <- which(data$ADTTE$CNSR == 1L)[1L]
  data$ADTTE$EVNTDESC[c(ev_idx, cn_idx)] <- "Other"

  tbl <- build_ttni_table(
    adsl = data$ADSL,
    adtte = data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    include_followup = FALSE
  )

  mat <- rtables::matrix_form(tbl)$strings
  row_labels <- trimws(mat[, 1L])
  other_rows <- which(row_labels == "Other")
  expect_length(other_rows, 2L)

  censor_header <- which(row_labels == "Number of participants censored, n (%)")
  expect_lt(other_rows[1L], censor_header)
  expect_gt(other_rows[2L], censor_header)

  ev_arm <- as.character(data$ADSL$TRT01A[match(data$ADTTE$USUBJID[ev_idx], data$ADSL$USUBJID)])
  cn_arm <- as.character(data$ADSL$TRT01A[match(data$ADTTE$USUBJID[cn_idx], data$ADSL$USUBJID)])
  expect_match(mat[other_rows[1L], which(mat[1L, ] == ev_arm)], "^1 ")
  expect_match(mat[other_rows[2L], which(mat[1L, ] == cn_arm)], "^1 ")
})

test_that("two-arm TTNI snapshot remains stable", {
  data <- synthetic_ttni_fixture("two_arm")
  tbl <- build_ttni_table(
    adsl = data$ADSL,
    adtte = data$ADTTE,
    ref_arm = "Placebo",
    timepoints = 6,
    include_followup = FALSE
  )
  expect_snapshot(print(tbl))
})

test_that("multi-arm TTNI snapshot remains stable", {
  data <- synthetic_ttni_fixture("multi_arm")
  tbl <- build_ttni_table(
    adsl = data$ADSL,
    adtte = data$ADTTE,
    timepoints = 6,
    show_total = TRUE,
    include_followup = FALSE
  )
  expect_snapshot(print(tbl))
})
