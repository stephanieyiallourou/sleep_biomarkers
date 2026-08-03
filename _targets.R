library(targets)
library(crew)
library(dotenv)

dotenv::load_dot_env()

root_dir <- Sys.getenv("SLEEP_BIOMARKER_DIR")
biomarker_file_path <- Sys.getenv("SLEEP_BIOMARKER_BATCH_FILE")
ncpus <- as.numeric(Sys.getenv("NCPUS"))

Sys.setenv(
  R_DATATABLE_NUM_THREADS = 1,
  OMP_NUM_THREADS = 1,
  MKL_NUM_THREADS = 1,
  OPENBLAS_NUM_THREADS = 1
)

tar_option_set(
  packages = c(
    "broom",
    "data.table",
    "dplyr",
    "ggplot2",
    "ggpubr",
    "marginaleffects",
    "readr",
    "rms",
    "tidyr"
  ),
  controller = crew_controller_local(workers = ncpus),
  format = "qs",
  seed = 20260803
)

make_rcs_term <- function(data, var, probs = c(0.1, 0.5, 0.9)) {
  knots <- unique(stats::quantile(data[[var]], probs = probs, na.rm = TRUE))

  if (length(knots) >= 3L) {
    paste0("rcs(", var, ", c(", paste0(knots, collapse = ","), "))")
  } else {
    var
  }
}

prepare_biomarker_batches <- function(path) {
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::filter(.data[["Sample Type"]] == "Plasma") |>
    dplyr::mutate(
      batch = factor(
        sub("_.*", "", .data[["SIMOA ID"]]),
        levels = c("batch1", "batch2"),
        labels = c("Batch 1", "Batch 2")
      ),
      subject_id = as.numeric(.data[["Sample ID"]])
    ) |>
    dplyr::select(subject_id, batch)
}

prepare_analysis_data <- function(sleep_path, biomarker_path, remove_cases) {
  d <- readr::read_csv(sleep_path, show_col_types = FALSE)

  d <- d |>
    dplyr::mutate(
      ab_ratio_plasma = ab42_mean_conc_plasma / ab40_mean_conc_plasma,
      APOE_e4e4_carrier = ifelse(
        (apoe_allele2 == "TC" & apoe_allele1 == "CT") |
          (apoe_allele2 == "TC" & apoe_allele1 == "CC") |
          (apoe_allele2 == "CC" & apoe_allele1 == "CC"),
        "Yes",
        "No"
      ),
      medhx_diabetes_new = ifelse(
        medhx_diabetes %in% c("Unknown", "No"),
        "No",
        medhx_diabetes
      ),
      log_ptau217_mean_conc_plasma = log(ptau217_mean_conc_plasma),
      log_ptau217_mean_conc_csf = log(ptau217_mean_conc_csf),
      subject_id = as.numeric(subject_id)
    )

  biomarker_batches <- prepare_biomarker_batches(biomarker_path)

  # This is the intended subject_id merge from the QMD (base merge uses `by`).
  df <- merge(d, biomarker_batches, by = "subject_id")
  df <- df[!df$subject_id %in% remove_cases, , drop = FALSE]

  factor_vars <- c(
    "BP24h_dipper",
    "sex",
    "batch",
    "depression_meds",
    "medhx_diabetes_new",
    "hypertensive_meds",
    "APOE_e4e4_carrier"
  )
  df[factor_vars] <- lapply(df[factor_vars], as.factor)
  df$BP24h_asleep_sys_dip_percent <- as.numeric(
    df$BP24h_asleep_sys_dip_percent
  )
  df
}

fit_main_effect <- function(data, spec, covars, var_labels, y_limits) {
  sleep_var <- spec$sleep_var[[1L]]
  biomarker <- spec$biomarker[[1L]]
  vars_needed <- unique(c(biomarker, sleep_var, covars))
  model_data <- tidyr::drop_na(data, dplyr::all_of(vars_needed))
  n_excluded_missing <- nrow(data) - nrow(model_data)

  sleep_term <- make_rcs_term(model_data, sleep_var)
  age_term <- make_rcs_term(model_data, "age")
  bmi_term <- make_rcs_term(model_data, "bmi")
  adjustment_terms <- c(
    age_term,
    bmi_term,
    "sex",
    "batch",
    "medhx_diabetes_new",
    "depression_meds",
    "hypertensive_meds",
    "APOE_e4e4_carrier"
  )

  full_formula <- stats::as.formula(paste(
    biomarker,
    "~",
    paste(c(sleep_term, adjustment_terms), collapse = " + ")
  ))
  reduced_formula <- stats::as.formula(paste(
    biomarker,
    "~",
    paste(adjustment_terms, collapse = " + ")
  ))
  model <- stats::lm(full_formula, data = model_data)
  reduced_model <- stats::lm(reduced_formula, data = model_data)
  sleep_p <- stats::anova(reduced_model, model)$`Pr(>F)`[[2L]]
  quartiles <- stats::quantile(
    model_data[[sleep_var]],
    c(0.25, 0.75),
    na.rm = TRUE
  )

  result <- suppressWarnings(
    marginaleffects::avg_comparisons(
      model,
      variables = stats::setNames(list(quartiles), sleep_var),
      newdata = model_data
    )
  ) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      predictor = sleep_var,
      outcome = biomarker,
      spline_p = sleep_p,
      contrast = paste0(sleep_var, " (75th vs 25th percentile)"),
      n_total = nrow(model_data),
      n_excluded_missing = n_excluded_missing
    )

  x_limits <- stats::quantile(
    model_data[[sleep_var]],
    probs = c(0.03, 0.97),
    na.rm = TRUE
  )
  plot <- marginaleffects::plot_predictions(model, condition = sleep_var) +
    ggplot2::coord_cartesian(
      xlim = x_limits,
      ylim = y_limits[[biomarker]],
      expand = FALSE
    ) +
    ggplot2::theme_classic() +
    ggplot2::labs(
      x = unname(var_labels[[sleep_var]]),
      y = unname(var_labels[[biomarker]])
    )

  list(
    predictor = sleep_var,
    outcome = biomarker,
    result = result,
    plot = plot
  )
}

fit_interaction <- function(data, spec, var_labels) {
  sleep_var <- spec$sleep_var[[1L]]
  biomarker <- spec$biomarker[[1L]]
  interaction_covars <- c(
    "BP24h_dipper",
    "age",
    "sex",
    "bmi",
    "batch",
    "medhx_diabetes_new",
    "depression_meds",
    "hypertensive_meds",
    "APOE_e4e4_carrier"
  )
  vars_needed <- unique(c(biomarker, sleep_var, interaction_covars))
  model_data <- tidyr::drop_na(data, dplyr::all_of(vars_needed))
  n_excluded_missing <- nrow(data) - nrow(model_data)
  model_data$BP24h_dipper <- factor(model_data$BP24h_dipper)

  sleep_term <- make_rcs_term(model_data, sleep_var)
  age_term <- make_rcs_term(model_data, "age")
  bmi_term <- make_rcs_term(model_data, "bmi")
  formula <- stats::as.formula(paste(
    biomarker,
    "~",
    paste(
      c(
        paste0(sleep_term, " * BP24h_dipper"),
        age_term,
        bmi_term,
        "sex",
        "batch",
        "medhx_diabetes_new",
        "depression_meds",
        "hypertensive_meds",
        "APOE_e4e4_carrier"
      ),
      collapse = " + "
    )
  ))
  model <- stats::lm(formula, data = model_data)

  interaction_terms <- broom::tidy(stats::anova(model)) |>
    dplyr::filter(
      grepl(":BP24h_dipper", term) | grepl("BP24h_dipper:", term)
    )
  p_int <- if (nrow(interaction_terms) > 0L) {
    min(interaction_terms$p.value, na.rm = TRUE)
  } else {
    NA_real_
  }
  quartiles <- stats::quantile(
    model_data[[sleep_var]],
    c(0.25, 0.75),
    na.rm = TRUE
  )
  comparison_args <- list(
    model,
    variables = stats::setNames(list(quartiles), sleep_var),
    newdata = model_data
  )

  overall_effect <- suppressWarnings(do.call(
    marginaleffects::avg_comparisons,
    comparison_args
  )) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      predictor = sleep_var,
      outcome = biomarker,
      subgroup = "Overall",
      p_int = p_int,
      n_total = nrow(model_data),
      n_excluded_missing = n_excluded_missing
    )
  stratified_effect <- suppressWarnings(do.call(
    marginaleffects::avg_comparisons,
    c(comparison_args, list(by = "BP24h_dipper"))
  )) |>
    tibble::as_tibble() |>
    dplyr::mutate(
      predictor = sleep_var,
      outcome = biomarker,
      p_int = p_int,
      n_total = nrow(model_data),
      n_excluded_missing = n_excluded_missing
    )

  x_limits <- stats::quantile(
    model_data[[sleep_var]],
    probs = c(0.03, 0.97),
    na.rm = TRUE
  )
  plot <- marginaleffects::plot_predictions(
    model,
    condition = c(sleep_var, "BP24h_dipper")
  ) +
    ggplot2::geom_rug(
      data = model_data,
      ggplot2::aes(x = .data[[sleep_var]], color = BP24h_dipper),
      sides = "b",
      alpha = 0.5,
      inherit.aes = FALSE
    ) +
    ggplot2::coord_cartesian(xlim = x_limits, expand = FALSE) +
    ggplot2::theme_classic() +
    ggplot2::labs(
      x = unname(var_labels[[sleep_var]]),
      y = unname(var_labels[[biomarker]]),
      color = "BP dipping"
    )

  list(
    predictor = sleep_var,
    outcome = biomarker,
    result = dplyr::bind_rows(overall_effect, stratified_effect),
    plot = plot
  )
}

save_analysis_plot <- function(analysis, directory, suffix) {
  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(
    directory,
    paste0(analysis$predictor, "_", analysis$outcome, suffix)
  )
  ggplot2::ggsave(
    filename = path,
    plot = analysis$plot,
    width = 6,
    height = 4,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  path
}

write_results <- function(analyses, path) {
  results <- dplyr::bind_rows(lapply(analyses, `[[`, "result"))
  utils::write.csv(results, path, row.names = FALSE)
  path
}

find_analysis_plot <- function(analyses, predictor, outcome) {
  matches <- vapply(
    analyses,
    function(x) identical(x$predictor, predictor) && identical(x$outcome, outcome),
    logical(1)
  )
  analyses[[which(matches)[[1L]]]]$plot
}

make_biomarker_panel <- function(analyses, sleep_predictors, outcomes) {
  rows <- lapply(sleep_predictors, function(predictor) {
    ggpubr::ggarrange(
      plotlist = lapply(
        outcomes,
        function(outcome) find_analysis_plot(analyses, predictor, outcome)
      ),
      ncol = length(outcomes)
    )
  })
  ggpubr::ggarrange(
    plotlist = rows,
    ncol = 1,
    labels = sleep_predictors
  )
}

save_biomarker_panel <- function(panel, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  ggplot2::ggsave(
    filename = path,
    plot = panel,
    device = "tiff",
    width = 8,
    height = 14,
    units = "in",
    dpi = 300,
    compression = "lzw",
    bg = "white"
  )
  path
}

complete_for_variables <- function(data, variables) {
  dplyr::filter(
    data,
    dplyr::if_all(dplyr::all_of(variables), function(x) !is.na(x))
  )
}

save_histogram_page <- function(data, variables, path, cols = 4L) {
  numeric_vars <- variables[vapply(data[, variables, drop = FALSE], is.numeric, logical(1))]
  rows <- ceiling(length(numeric_vars) / cols)
  grDevices::png(
    path,
    width = 12,
    height = 4 * rows,
    units = "in",
    res = 300
  )
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::par(mfrow = c(rows, cols), mar = c(2, 2, 3, 1))
  for (var in numeric_vars) {
    graphics::hist(
      data[[var]],
      main = var,
      xlab = "",
      ylab = "",
      col = "steelblue",
      border = "white",
      breaks = 30,
      cex.main = 0.8
    )
  }
  path
}

list(
  tar_target(
    sleep_biomarker_file,
    file.path(root_dir, "example1.csv"),
    format = "file"
  ),
  tar_target(biomarker_batch_file, biomarker_file_path, format = "file"),
  tar_target(main_plot_dir, file.path("Sleep_Main_Effect_Plots")),
  tar_target(
    interaction_plot_dir,
    file.path("Sleep_BP_Interaction_Plots")
  ),
  tar_target(remove_cases, c(34, 119, 98, 222)),
  tar_target(
    sleep_predictors,
    c("psg_tst", "psg_se", "psg_n1_per", "psg_n2_per", "psg_n3_per", "psg_rem_per", "psg_waso")
  ),
  tar_target(
    outcomes,
    c(
      "log_ptau217_mean_conc_plasma",
      "gfap_mean_conc_plasma",
      "nfl_mean_conc_plasma",
      "log_ptau217_mean_conc_csf",
      "nfl_mean_conc_csf",
      "gfap_mean_conc_csf"
    )
  ),
  tar_target(
    plasma_outcomes,
    c("log_ptau217_mean_conc_plasma", "gfap_mean_conc_plasma", "nfl_mean_conc_plasma")
  ),
  tar_target(
    csf_outcomes,
    c("log_ptau217_mean_conc_csf", "nfl_mean_conc_csf", "gfap_mean_conc_csf")
  ),
  tar_target(
    covars,
    c(
      "age",
      "sex",
      "bmi",
      "batch",
      "medhx_diabetes_new",
      "depression_meds",
      "hypertensive_meds",
      "APOE_e4e4_carrier"
    )
  ),
  tar_target(
    var_labels,
    c(
      log_ptau217_mean_conc_plasma = "pTau-217 (pg/mL)",
      gfap_mean_conc_plasma = "GFAP (pg/mL)",
      nfl_mean_conc_plasma = "NfL (pg/mL)",
      log_ptau217_mean_conc_csf = "CSF pTau-217",
      nfl_mean_conc_csf = "CSF NfL",
      gfap_mean_conc_csf = "CSF GFAP",
      psg_tst = "Total Sleep Time (min)",
      psg_se = "Sleep Efficiency (%)",
      psg_n1_per = "N1%",
      psg_n2_per = "N2%",
      psg_n3_per = "N3%",
      psg_rem_per = "REM%",
      psg_waso = "Wake After Sleep Onset (min)"
    )
  ),
  tar_target(
    y_limits,
    list(
      log_ptau217_mean_conc_plasma = c(-1.8, 0.25),
      gfap_mean_conc_plasma = c(25, 135),
      nfl_mean_conc_plasma = c(10, 30),
      log_ptau217_mean_conc_csf = c(1, 3.5),
      gfap_mean_conc_csf = c(8000, 25000),
      nfl_mean_conc_csf = c(500, 2500)
    )
  ),
  tar_target(
    analysis_data,
    prepare_analysis_data(
      sleep_biomarker_file,
      biomarker_batch_file,
      remove_cases
    )
  ),
  tar_target(
    model_spec,
    split(
      tidyr::expand_grid(sleep_var = sleep_predictors, biomarker = outcomes),
      seq_len(length(sleep_predictors) * length(outcomes))
    ),
    iteration = "list"
  ),
  tar_target(
    main_effect_analysis,
    fit_main_effect(analysis_data, model_spec, covars, var_labels, y_limits),
    pattern = map(model_spec),
    iteration = "list"
  ),
  tar_target(
    main_effect_plot_file,
    save_analysis_plot(main_effect_analysis, main_plot_dir, "_main_effect.tiff"),
    pattern = map(main_effect_analysis),
    format = "file"
  ),
  tar_target(
    main_effect_results_file,
    write_results(
      main_effect_analysis,
      file.path("Sleep_Biomarker_Main_Effects.csv")
    ),
    format = "file"
  ),
  tar_target(
    ptau_panel,
    make_biomarker_panel(
      main_effect_analysis,
      sleep_predictors,
      c("log_ptau217_mean_conc_plasma", "log_ptau217_mean_conc_csf")
    )
  ),
  tar_target(
    ptau_panel_file,
    save_biomarker_panel(ptau_panel, file.path(main_plot_dir, "pTau217_plasma_CSF.tiff")),
    format = "file"
  ),
  tar_target(
    gfap_panel,
    make_biomarker_panel(
      main_effect_analysis,
      sleep_predictors,
      c("gfap_mean_conc_plasma", "gfap_mean_conc_csf")
    )
  ),
  tar_target(
    gfap_panel_file,
    save_biomarker_panel(gfap_panel, file.path(main_plot_dir, "GFAP_plasma_CSF.tiff")),
    format = "file"
  ),
  tar_target(
    nfl_panel,
    make_biomarker_panel(
      main_effect_analysis,
      sleep_predictors,
      c("nfl_mean_conc_plasma", "nfl_mean_conc_csf")
    )
  ),
  tar_target(
    nfl_panel_file,
    save_biomarker_panel(nfl_panel, file.path(main_plot_dir, "NfL_plasma_CSF.tiff")),
    format = "file"
  ),
  tar_target(
    interaction_analysis,
    fit_interaction(analysis_data, model_spec, var_labels),
    pattern = map(model_spec),
    iteration = "list"
  ),
  tar_target(
    interaction_plot_file,
    save_analysis_plot(interaction_analysis, interaction_plot_dir, "_BP_interaction.tiff"),
    pattern = map(interaction_analysis),
    format = "file"
  ),
  tar_target(
    interaction_results_file,
    write_results(
      interaction_analysis,
      file.path("Sleep_BP_dipping_Interactions.csv")
    ),
    format = "file"
  ),
  tar_target(
    plasma_complete_data,
    complete_for_variables(analysis_data, c(sleep_predictors, plasma_outcomes))
  ),
  tar_target(
    csf_complete_data,
    complete_for_variables(analysis_data, c(sleep_predictors, csf_outcomes))
  ),
  tar_target(
    all_histogram_file,
    save_histogram_page(
      analysis_data,
      unique(c(sleep_predictors, outcomes, covars)),
      file.path("histograms_all_variables.png")
    ),
    format = "file"
  ),
  tar_target(
    plasma_histogram_file,
    save_histogram_page(
      plasma_complete_data,
      unique(c(sleep_predictors, plasma_outcomes, covars)),
      file.path("histograms_plasma_one_page.png")
    ),
    format = "file"
  ),
  tar_target(
    csf_histogram_file,
    save_histogram_page(
      csf_complete_data,
      unique(c(sleep_predictors, csf_outcomes, covars)),
      file.path("histograms_csf_one_page.png")
    ),
    format = "file"
  )
)
