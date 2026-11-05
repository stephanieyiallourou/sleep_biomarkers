# Entirely synthetic. Reads only explicitly listed source files, writes only
# inside a fresh temporary directory, and renders a copied data-free Quarto shell.
library(data.table)
library(targets)
library(rms)
library(marginaleffects)
library(sandwich)
library(lmtest)
library(ggplot2)
source("R/cohort_helpers.R")
source("R/analysis_targets.R")
source("R/output_targets.R")
source("R/demographics_targets.R")
source("R/report_targets.R")

local({
  tmp <- tempfile("synthetic-report-")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  set.seed(88)
  n <- 90L
  fixture <- data.table(
    sleep = rnorm(n),
    age = rnorm(n),
    ahi = rnorm(n),
    p = rnorm(n),
    c = rnorm(n),
    mri = rnorm(n),
    sex = factor(rep(c("A", "B"), n / 2))
  )
  fixture[1, c := NA_real_]
  fixture[2, ahi := NA_real_]
  pairs <- data.table(biomarker = "Synthetic pair", plasma = "p", csf = "c")
  outcomes <- data.table(
    analysis_profile = c(
      "biomarker",
      "biomarker",
      "mri",
      rep("ahi_sensitivity", 3)
    ),
    outcome = rep(c("p", "c", "mri"), 2),
    extra_covariates = c(rep(list(character()), 3), rep(list("ahi"), 3))
  )
  plan <- rbind(
    CJ(
      analysis_profile = c("biomarker", "mri", "ahi_sensitivity"),
      cohort = "model_specific"
    ),
    CJ(analysis_profile = c("biomarker", "ahi_sensitivity"), cohort = "paired")
  )
  spec <- make_analysis_specs(outcomes, plan, "sleep", pairs, "age")
  models <- lapply(seq_len(nrow(spec)), function(i) {
    fit_planned_model(fixture, spec[i], n, "age", "age", c(.1, .5, .9))
  })
  result <- rbindlist(lapply(
    models,
    extract_main_effect_results,
    contrast_probs = c(.25, .5, .75)
  ))
  comparisons <- rbindlist(lapply(
    models,
    extract_matched_comparison,
    contrast_probs = c(.25, .5, .75)
  ))
  stopifnot(
    nrow(comparisons) > 0,
    all(comparisons$n_complete <= n - 1),
    all(c("standard", "hc3") %in% comparisons$inference_type),
    "mri" %in% comparisons$outcome,
    isTRUE(all.equal(
      comparisons$estimate_change_sd,
      comparisons$estimate_change / comparisons$reference_outcome_sd
    ))
  )
  settings <- data.table(
    outcome = c("p", "c", "mri"),
    outcome_label = c("Synthetic plasma", "Synthetic CSF", "Synthetic MRI"),
    panel = c("fluid", "fluid", "mri"),
    outcome_family = c("plasma", "csf", "mri")
  )
  labels <- data.table(predictor = "sleep", predictor_label = "Synthetic sleep")
  result <- merge(
    result,
    settings[, .(outcome, outcome_family)],
    by = "outcome"
  )
  fdr <- copy(result[inference_type == "hc3"])
  fdr[,
    q_value_fdr := p.adjust(p_value, "BH"),
    by = .(analysis_profile, cohort, predictor, outcome_family)
  ]
  curves <- rbindlist(lapply(
    models,
    predict_model_curves,
    conf_level = .95,
    x_probs = c(.03, .97)
  ))
  stopifnot(all(c("analysis", "reference") %in% curves$curve_role))
  check <- dcast(
    curves[curve_role == "analysis"],
    analysis_profile + cohort + predictor + outcome + x ~ inference_type,
    value.var = "estimate"
  )
  stopifnot(isTRUE(all.equal(check$standard, check$hc3)))
  xlimits <- make_x_limits(fixture, "sleep", c(.03, .97))
  ylimits <- make_y_limits(curves, xlimits)
  stopifnot(nrow(ylimits) == 3L, all(ylimits$y_min < ylimits$y_max))
  specs <- make_plot_specs(curves, settings, pairs)
  stopifnot(
    !anyDuplicated(specs$plot_id),
    all(lengths(specs[cohort == "paired", outcomes]) == 2L),
    !any(
      specs$plot_view == "overlay" &
        specs$analysis_profile %in% c("biomarker", "mri")
    )
  )
  export_settings <- list(width = 8, dpi = 72, background = "white")
  # Exercise each plot layout/inference without rendering every duplicate view.
  chosen <- specs[c(
    which(
      cohort == "model_specific" &
        analysis_profile == "biomarker" &
        selection == "all_fluid" &
        inference_type == "standard"
    ),
    which(
      cohort == "paired" &
        analysis_profile == "ahi_sensitivity" &
        plot_view == "overlay" &
        inference_type == "hc3"
    ),
    which(
      cohort == "model_specific" &
        analysis_profile == "mri" &
        selection == "all_mri" &
        inference_type == "standard"
    )
  )]
  paths <- unlist(lapply(seq_len(nrow(chosen)), function(i) {
    write_plot_view(
      chosen[i],
      curves,
      xlimits,
      ylimits,
      settings,
      labels,
      export_settings,
      tmp
    )
  }))
  stopifnot(all(file.exists(paths)), all(file.info(paths)$size > 0))
  variables <- data.table(
    variable = c("age", "sex"),
    label = c("Age", "Sex"),
    section = "Demographic",
    type = c("continuous", "categorical")
  )
  demographics <- make_demographic_tables(
    fixture,
    fixture[complete.cases(fixture)],
    pairs,
    variables
  )
  stopifnot(
    demographics[
      cohort == "Paired Synthetic pair" & variable == "age",
      cohort_n
    ] ==
      n - 1,
    all(demographics[variable == "sex", sum(percent), by = cohort]$V1 == 100),
    isTRUE(all.equal(
      demographics[
        cohort == "Overall analysis population" & variable == "age",
        q1
      ],
      unname(quantile(fixture$age, .25))
    ))
  )
  payload <- write_report_payload(
    chosen,
    paths,
    result,
    fdr,
    comparisons,
    demographics,
    settings,
    labels,
    tmp
  )
  decoded <- jsonlite::read_json(payload)
  stopifnot(
    length(decoded$plots) == nrow(chosen),
    !"model_data" %in% names(decoded),
    startsWith(decoded$plots[[1]]$png, "data:image/png;base64,"),
    startsWith(decoded$plots[[1]]$pdf, "data:application/pdf;base64,")
  )
  # Copy only reviewed static report sources. Quarto runs outside the repository.
  for (file in c("results.qmd", "report.css", "controls.html", "report.js")) {
    file.copy(file.path("report", file), file.path(tmp, file))
  }
  old <- setwd(tmp)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  quarto::quarto_render("results.qmd", quiet = FALSE)
  html <- publish_report("results.html", payload, tmp)
  document <- paste(readLines(html, warn = FALSE), collapse = "\n")
  stopifnot(
    grepl('id="report-data"', document, fixed = TRUE),
    grepl("data:application/pdf;base64,", document, fixed = TRUE),
    !grepl('<script[^>]+src="(https?:|report\\.js)', document),
    !grepl('<link[^>]+href="(https?:|report\\.css)', document)
  )
  cat(
    "PASS: synthetic inference, comparisons, axes, cowplot PNG/PDF exports, demographics and self-contained Quarto report\n"
  )
})
