# Invented plot-ready tables: no fitting, configuration CSVs or study inputs.
make_synthetic_plot_inputs <- function(
  predictors = c("sleep_a", "sleep_b"),
  n = 120L
) {
  combinations <- CJ(
    cohort = c("model_specific", "paired"),
    analysis_profile = c("biomarker", "ahi_sensitivity"),
    predictor = predictors
  )
  curves <- list()
  points <- list()
  for (i in seq_len(nrow(combinations))) {
    combo <- combinations[i]
    for (outcome in c("p", "c")) {
      x <- seq(-2, 2, length.out = 40)
      for (inference in c("standard", "hc3")) {
        roles <- if (combo$analysis_profile == "biomarker") {
          "analysis"
        } else {
          c("analysis", "reference")
        }
        for (role in roles) {
          mean <- sin(x) / 4 + if (outcome == "c") 1 else 0
          mean <- mean + if (role == "reference") .1 else 0
          width <- if (inference == "hc3") .3 else .2
          curves[[length(curves) + 1L]] <- cbind(
            combo[rep(1L, length(x))],
            data.table(
              outcome = outcome,
              inference_type = inference,
              curve_role = role,
              x = x,
              estimate = mean,
              conf_low = mean - width,
              conf_high = mean + width
            )
          )
        }
      }
      x <- seq(-2.5, 2.5, length.out = n)
      points[[length(points) + 1L]] <- cbind(
        combo[rep(1L, n)],
        data.table(
          outcome = outcome,
          x = x,
          y = sin(x) / 4 + cos(seq_len(n)) / 2 + if (outcome == "c") 1 else 0
        )
      )
    }
  }
  curves <- rbindlist(curves)
  points <- rbindlist(points)
  settings <- data.table(
    outcome = c("p", "c"),
    outcome_label = c("Synthetic plasma", "Synthetic CSF"),
    panel = "fluid",
    outcome_family = c("plasma", "csf")
  )
  pairs <- data.table(biomarker = "Synthetic pair", plasma = "p", csf = "c")
  labels <- data.table(
    predictor = predictors,
    predictor_label = paste("Synthetic", predictors)
  )
  x_limits <- data.table(predictor = predictors, x_min = -2, x_max = 2)
  y_limits <- make_y_limits(curves, x_limits)
  specs <- make_scatter_variants(make_plot_specs(curves, settings, pairs))
  list(
    specs = specs,
    curves = curves,
    points = points,
    settings = settings,
    labels = labels,
    x_limits = x_limits,
    y_limits = y_limits
  )
}
