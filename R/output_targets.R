prepare_result_export <- function(
  data,
  outcome_settings,
  predictor_display_spec
) {
  displayed <- merge(
    copy(data),
    predictor_display_spec,
    by = "predictor",
    all.x = TRUE,
    sort = FALSE
  )
  merge(
    displayed,
    outcome_settings[, .(outcome, outcome_label)],
    by = "outcome",
    all.x = TRUE,
    sort = FALSE
  )
}

# marginaleffects retains its default grid and representative covariate values.
# Identical model samples align the primary and sensitivity predictor grids.
predict_model_curves <- function(model, conf_level, x_probs) {
  predictions <- list()
  models <- list(analysis = model)
  if (!is.null(model$reference)) {
    models$reference <- model$reference
  }
  limits <- quantile(model$model_data[[model$predictor]], x_probs)
  for (role in names(models)) {
    fit <- models[[role]]$full_model
    for (inference in c("standard", "hc3")) {
      covariance <- if (inference == "hc3") {
        sandwich::vcovHC(fit, type = "HC3")
      } else {
        NULL
      }
      curve <- as.data.table(marginaleffects::plot_predictions(
        fit,
        condition = model$predictor,
        conf_level = conf_level,
        vcov = covariance,
        draw = FALSE
      ))
      curve[, x := get(model$predictor)]
      curve <- curve[
        x >= limits[[1]] & x <= limits[[2]],
        .(x, estimate, conf_low = conf.low, conf_high = conf.high)
      ]
      curve[, `:=`(
        analysis_profile = model$analysis_profile,
        cohort = model$cohort,
        predictor = model$predictor,
        outcome = model$outcome,
        inference_type = inference,
        curve_role = role
      )]
      predictions[[paste(role, inference)]] <- curve
    }
  }
  rbindlist(predictions)
}

extract_plot_observations <- function(model) {
  # Use the exact fitted sample and modelled outcome scale. Matched references
  # have the same rows, so overlay plots need just one set of observations.
  data.table(
    analysis_profile = model$analysis_profile,
    cohort = model$cohort,
    predictor = model$predictor,
    outcome = model$outcome,
    x = model$model_data[[model$predictor]],
    y = model$model_data[[model$outcome]]
  )
}

make_report_render_settings <- function(mode, settings) {
  mode <- match.arg(mode, c("publication", "exploration"))
  settings$mode <- mode
  settings$dpi <- if (mode == "exploration") 100 else settings$dpi
  settings$formats <- if (mode == "exploration") "png" else c("png", "pdf")
  settings
}

make_scatter_variants <- function(specifications) {
  rbindlist(lapply(c(FALSE, TRUE), function(enabled) {
    spec <- copy(specifications)
    spec[, show_points := enabled]
    spec[, plot_id := paste0(plot_id, if (enabled) "__points" else "__curves")]
    spec[]
  }))
}

make_x_limits <- function(data, predictors, probs) {
  rbindlist(lapply(predictors, function(variable) {
    limits <- quantile(data[[variable]], probs, na.rm = TRUE)
    data.table(predictor = variable, x_min = limits[[1]], x_max = limits[[2]])
  }))
}

# Fit each displayed outcome/variant within its existing X window.
make_y_limits <- function(predictions, x_limits, observations = NULL) {
  visible <- predictions[x >= x_limits$x_min & x <= x_limits$x_max]
  bounds <- c(visible$conf_low, visible$conf_high)
  if (!is.null(observations)) {
    points <- observations[x >= x_limits$x_min & x <= x_limits$x_max]
    bounds <- c(bounds, points$y)
  }
  limits <- data.table(y_min = min(bounds), y_max = max(bounds))
  limits[,
    padding := fifelse(
      y_max > y_min,
      .04 * (y_max - y_min),
      .04 * pmax(abs(y_max), 1)
    )
  ]
  limits[, `:=`(y_min = y_min - padding, y_max = y_max + padding)]
  limits[, padding := NULL]
  limits[]
}

# Each row is a downloadable view. Paired single-biomarker views contain both fluids.
make_plot_specs <- function(predictions, settings, pairs) {
  combinations <- unique(predictions[, .(
    analysis_profile,
    cohort,
    predictor,
    inference_type
  )])
  specifications <- list()
  for (i in seq_len(nrow(combinations))) {
    combo <- combinations[i]
    available <- unique(predictions[
      analysis_profile == combo$analysis_profile &
        cohort == combo$cohort &
        predictor == combo$predictor &
        inference_type == combo$inference_type,
      outcome
    ])
    selected <- settings[outcome %in% available]
    groups <- selected[, .(
      selection = outcome,
      selection_label = outcome_label,
      outcomes = lapply(outcome, function(x) x)
    )]
    if (combo$cohort == "paired") {
      eligible <- pairs[plasma %in% available & csf %in% available]
      groups <- eligible[, .(
        selection = paste0("pair_", seq_len(.N)),
        selection_label = biomarker,
        outcomes = Map(c, plasma, csf)
      )]
    }
    for (panel_name in unique(selected$panel)) {
      panel_outcomes <- selected[panel == panel_name, outcome]
      # Keep plasma and CSF neighbours even if the source CSV orders a pair differently.
      if (panel_name == "fluid") {
        pair_order <- as.vector(t(as.matrix(pairs[, .(plasma, csf)])))
        panel_outcomes <- pair_order[pair_order %in% panel_outcomes]
      }
      groups <- rbind(
        groups,
        data.table(
          selection = paste0("all_", panel_name),
          selection_label = if (panel_name == "fluid") {
            "All fluid biomarkers"
          } else {
            "All MRI outcomes"
          },
          outcomes = list(panel_outcomes)
        )
      )
    }
    views <- if (grepl("_sensitivity$", combo$analysis_profile)) {
      c("isolated", "overlay")
    } else {
      "isolated"
    }
    for (view in views) {
      rows <- cbind(combo[rep(1L, nrow(groups))], groups)
      rows[, plot_view := view]
      specifications[[length(specifications) + 1L]] <- rows
    }
  }
  result <- rbindlist(specifications)
  result[,
    plot_id := paste(
      cohort,
      analysis_profile,
      predictor,
      inference_type,
      selection,
      plot_view,
      sep = "__"
    )
  ]
  result[]
}

build_report_plot <- function(
  spec,
  predictions,
  x_limits,
  settings,
  predictor_labels,
  observations = NULL,
  show_points = FALSE
) {
  curves <- predictions[
    analysis_profile == spec$analysis_profile &
      cohort == spec$cohort &
      predictor == spec$predictor &
      inference_type == spec$inference_type &
      outcome %in% spec$outcomes[[1]]
  ]
  if (spec$plot_view == "isolated") {
    curves <- curves[curve_role == "analysis"]
  }
  x_axis <- x_limits[predictor == spec$predictor]
  x_label <- predictor_labels[predictor == spec$predictor, predictor_label]
  plots <- lapply(spec$outcomes[[1]], function(selected_outcome) {
    outcome_curves <- curves[outcome == selected_outcome]
    points <- NULL
    if (show_points) {
      points <- observations[
        analysis_profile == spec$analysis_profile &
          cohort == spec$cohort &
          predictor == spec$predictor &
          outcome == selected_outcome
      ]
    }
    y_axis <- make_y_limits(outcome_curves, x_axis, points)
    label <- settings[outcome == selected_outcome, outcome_label]
    plot <- ggplot(
      outcome_curves,
      aes(x = x, y = estimate, colour = curve_role, fill = curve_role)
    )
    if (show_points) {
      plot <- plot +
        geom_point(
          data = points,
          aes(x = x, y = y),
          inherit.aes = FALSE,
          colour = "#555555",
          alpha = .3,
          size = .8
        )
    }
    plot +
      geom_ribbon(
        aes(ymin = conf_low, ymax = conf_high),
        alpha = .15,
        colour = NA
      ) +
      geom_line(linewidth = .65) +
      scale_colour_manual(
        values = c(analysis = "#0072B2", reference = "#D55E00"),
        labels = c(
          analysis = "Selected analysis",
          reference = "Matched primary"
        )
      ) +
      scale_fill_manual(
        values = c(analysis = "#0072B2", reference = "#D55E00"),
        labels = c(
          analysis = "Selected analysis",
          reference = "Matched primary"
        )
      ) +
      coord_cartesian(
        xlim = c(x_axis$x_min, x_axis$x_max),
        ylim = c(y_axis$y_min, y_axis$y_max),
        expand = FALSE
      ) +
      cowplot::theme_cowplot() +
      theme(
        legend.position = if (spec$plot_view == "overlay") "bottom" else "none"
      ) +
      labs(x = x_label, y = label, colour = NULL, fill = NULL)
  })
  compose_report_plot(plots)
}

compose_report_plot <- function(plots) {
  if (length(plots) == 1L) {
    return(plots[[1]])
  }
  cowplot::plot_grid(plotlist = plots, ncol = 2, labels = "AUTO")
}

# Single-view interface also serves as the unbatched benchmark reference.
write_plot_view <- function(
  spec,
  predictions,
  x_limits,
  settings,
  predictor_labels,
  export_settings,
  output_root,
  observations = NULL,
  show_points = FALSE
) {
  plot <- build_report_plot(
    spec,
    predictions,
    x_limits,
    settings,
    predictor_labels,
    observations,
    show_points
  )
  save_report_plot(plot, spec, export_settings, output_root)
}

# Exported height in inches for a view showing n outcomes.
report_plot_height <- function(n) {
  if (n <= 2L) 4 else 3.5 * ceiling(n / 2)
}

save_report_plot <- function(plot, spec, export_settings, output_root) {
  directory <- file.path(
    output_root,
    "report-assets",
    export_settings$mode,
    "plots"
  )
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  paths <- file.path(
    directory,
    paste0(spec$plot_id, ".", export_settings$formats)
  )
  n <- length(spec$outcomes[[1]])
  width <- if (n == 1L) 6 else export_settings$width
  height <- report_plot_height(n)
  for (path in paths) {
    ggsave(
      path,
      plot,
      width = width,
      height = height,
      units = "in",
      dpi = export_settings$dpi,
      bg = export_settings$background,
      device = if (endsWith(path, ".pdf")) grDevices::cairo_pdf else "png"
    )
  }
  paths
}

write_profile_results <- function(
  analysis_profile,
  results,
  fdr_results,
  outcome_settings,
  predictor_display_spec,
  output_root
) {
  selected_profile <- analysis_profile
  directory <- file.path(output_root, selected_profile, "results")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  paths <- file.path(
    directory,
    c(
      "main_effects_standard.csv",
      "main_effects_hc3.csv",
      "main_effects_hc3_fdr.csv"
    )
  )
  standard <- results[
    analysis_profile == selected_profile & inference_type == "standard"
  ]
  hc3 <- results[analysis_profile == selected_profile & inference_type == "hc3"]
  fdr <- fdr_results[analysis_profile == selected_profile]
  tables <- list(standard, hc3, fdr)
  for (i in seq_along(paths)) {
    fwrite(
      prepare_result_export(
        tables[[i]],
        outcome_settings,
        predictor_display_spec
      ),
      paths[[i]]
    )
  }
  paths
}

write_comparison_export <- function(
  results,
  settings,
  predictor_labels,
  output_root
) {
  path <- file.path(output_root, "sensitivity_comparison.csv")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fwrite(prepare_result_export(results, settings, predictor_labels), path)
  path
}

output_targets <- list(
  # Change only this target to select the lightweight PNG-only report.
  tar_target(report_mode, "exploration"),
  tar_target(
    report_render_settings,
    make_report_render_settings(report_mode, plot_export_settings)
  ),
  tar_target(
    main_effect_observations,
    extract_plot_observations(main_effect_model),
    pattern = map(main_effect_model)
  ),
  tar_target(
    main_effect_prediction,
    predict_model_curves(main_effect_model, plot_conf_level, plot_x_probs),
    pattern = map(main_effect_model)
  ),
  tar_target(
    plot_x_limits,
    make_x_limits(shared_analysis_data, predictors, plot_x_probs)
  ),
  tar_target(
    report_plot_spec,
    make_scatter_variants(
      make_plot_specs(main_effect_prediction, outcome_settings, biomarker_pairs)
    )
  ),
  tar_target(
    report_plot_job,
    make_plot_jobs(
      report_plot_spec,
      main_effect_prediction,
      main_effect_observations,
      plot_x_limits,
      outcome_settings,
      predictor_display_spec
    )
  ),
  tar_target(
    report_plot_files,
    write_plot_job(report_plot_job, report_render_settings, output_root),
    pattern = map(report_plot_job),
    format = "file"
  ),
  tar_target(
    profile_result_files,
    write_profile_results(
      profile_cohort_spec$analysis_profile,
      main_effect_results[cohort == profile_cohort_spec$cohort],
      main_effect_fdr_results[cohort == profile_cohort_spec$cohort],
      outcome_settings,
      predictor_display_spec,
      if (profile_cohort_spec$cohort == "model_specific") {
        output_root
      } else {
        file.path(output_root, profile_cohort_spec$cohort)
      }
    ),
    pattern = map(profile_cohort_spec),
    format = "file"
  ),
  tar_target(
    sensitivity_comparison_file,
    write_comparison_export(
      matched_sensitivity_results,
      outcome_settings,
      predictor_display_spec,
      output_root
    ),
    format = "file"
  )
)
