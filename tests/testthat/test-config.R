test_that("model outcome CSVs parse into one row per outcome with covariate lists", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(
    c(
      "analysis_profile,outcome,extra_covariates",
      " primary , outcome_a ,",
      "mri,outcome_b,eTIV",
      "sensitivity,outcome_c, eTIV ; AHI "
    ),
    path
  )
  expect_identical(
    read_model_outcome_spec(path),
    data.table(
      analysis_profile = c("primary", "mri", "sensitivity"),
      outcome = c("outcome_a", "outcome_b", "outcome_c"),
      extra_covariates = list(character(), "eTIV", c("eTIV", "AHI"))
    )
  )
  writeLines(
    c("analysis_profile,outcome,extra_covariates", "primary,outcome_a,   "),
    path
  )
  expect_identical(
    read_model_outcome_spec(path)$extra_covariates,
    list(character())
  )
})

test_that("empty covariate entries are rejected with the CSV row", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  for (invalid in c(";AHI", "AHI;", "eTIV;;AHI", "eTIV; ;AHI")) {
    writeLines(
      c(
        "analysis_profile,outcome,extra_covariates",
        paste0("primary,outcome_a,", invalid)
      ),
      path
    )
    expect_error(
      read_model_outcome_spec(path),
      "Empty covariate in extra_covariates at CSV row 2",
      fixed = TRUE
    )
  }
})

test_that("variable exclusion CSVs parse semicolon-separated subject IDs", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  writeLines(
    c(
      "variable,excluded_subject_ids",
      "measure_a,34; 98 ;119;222",
      "measure_b,59",
      "measure_c,"
    ),
    path
  )
  expect_identical(
    read_variable_exclusion_spec(path),
    data.table(
      variable = c("measure_a", "measure_b", "measure_c"),
      excluded_subject_ids = list(c(34, 98, 119, 222), 59, numeric())
    )
  )
  writeLines(c("variable,excluded_subject_ids", "measure_a,   "), path)
  expect_identical(
    read_variable_exclusion_spec(path)$excluded_subject_ids,
    list(numeric())
  )
})

test_that("malformed exclusion IDs are rejected with the variable and CSV row", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  for (invalid in c(
    "34;bad",
    "34;",
    "34;;98",
    "NA",
    "1.5",
    "Inf",
    "c(34;98)"
  )) {
    writeLines(
      c("variable,excluded_subject_ids", paste0("measure_a,", invalid)),
      path
    )
    expect_error(
      read_variable_exclusion_spec(path),
      "Invalid excluded_subject_ids for measure_a at CSV row 2",
      fixed = TRUE
    )
  }
})

test_that("exclusions of columns the pipeline never reads are dropped at load", {
  exclusions <- data.table(
    variable = c("hip_total", "unused_measure", "BP24h_asleep_sys_dip_percent"),
    excluded_subject_ids = list(3, c(5, 9), 34)
  )
  kept <- drop_unread_exclusions(exclusions, dictionary)
  expect_identical(kept$variable, "hip_total")

  # Without the drop, preparing the data would create an all-missing column that
  # the prepared-data schema rejects, which is what real inputs hit.
  tables <- generate_synthetic_tables(dictionary, blocks, synthetic_effects())
  categorical <- c(
    "sex",
    "batch",
    "diabetes_meds",
    "depression_meds",
    "hypertensive_meds",
    "APOE_e4_carrier"
  )
  prepared <- prepare_shared_data(
    tables$main,
    tables$batch,
    kept,
    categorical,
    59
  )
  expect_false("unused_measure" %in% names(prepared))
  expect_true(all(is.na(prepared[subject_id == 3, hip_total])))
})
