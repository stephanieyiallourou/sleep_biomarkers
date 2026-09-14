# Researcher-facing exploratory outputs.
# This module is disabled by default in _targets.R.

save_histogram_page <- function(
  data,
  analysis_profile,
  predictors,
  model_outcome_spec,
  base_covariates,
  output_root,
  columns = 4
) {
  profile <- analysis_profile
  profile_outcomes <- model_outcome_spec[
    analysis_profile == profile,
    outcome
  ]
  variables <- unique(c(
    predictors,
    profile_outcomes,
    base_covariates
  ))
  numeric_variables <- variables[
    vapply(data[, ..variables], is.numeric, logical(1))
  ]
  rows <- ceiling(length(numeric_variables) / columns)
  path <- file.path(
    output_root,
    "exploration",
    profile,
    "histograms_all_variables.png"
  )

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  png(
    path,
    width = 12,
    height = 4 * rows,
    units = "in",
    res = 300
  )
  on.exit(dev.off(), add = TRUE)
  par(mfrow = c(rows, columns), mar = c(2, 2, 3, 1))
  for (variable in numeric_variables) {
    hist(
      data[[variable]],
      main = variable,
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

exploration_targets <- list(
  tar_target(
    exploration_histogram_file,
    save_histogram_page(
      data = shared_analysis_data,
      analysis_profile = profile_config$analysis_profile,
      predictors = predictors,
      model_outcome_spec = model_outcome_spec,
      base_covariates = base_covariates,
      output_root = output_root
    ),
    pattern = map(profile_config),
    format = "file"
  )
)
