# Sleep × blood-pressure moderation (docs/moderation-plan.md). A separate
# paper sharing preparation, cohort selection and plotting/report machinery
# with the main-effects pipeline. Nothing here alters main-paper targets.

# "Yes" if either night-time reading meets its threshold, even when the other
# is missing; "No" only when both are present and below; otherwise missing.
derive_nocturnal_htn <- function(systolic, diastolic, thresholds) {
  high <- (systolic >= thresholds$systolic) %in% TRUE |
    (diastolic >= thresholds$diastolic) %in% TRUE
  low <- (systolic < thresholds$systolic) %in% TRUE &
    (diastolic < thresholds$diastolic) %in% TRUE
  factor(
    fifelse(high, "Yes", fifelse(low, "No", NA_character_)),
    levels = c("No", "Yes")
  )
}

# The ABPM population: everyone with all three moderators available.
prepare_moderation_data <- function(data, moderator_spec, thresholds) {
  moderation <- copy(data)
  moderation[,
    nocturnal_htn := derive_nocturnal_htn(
      BP24h_asleep_sys_mean,
      BP24h_asleep_dia_mean,
      thresholds
    )
  ]
  moderation[, BP24h_dipper := factor(BP24h_dipper, levels = c("No", "Yes"))]
  moderators <- moderator_spec$moderator
  moderation[complete.cases(moderation[, ..moderators])]
}

# Every existing profile × cohort × predictor row, once per moderator.
make_moderation_specs <- function(model_spec, moderator_spec) {
  specs <- model_spec[, !c("reference_profile", "reference_covariates")]
  crossed <- specs[
    rep(seq_len(.N), each = nrow(moderator_spec))
  ]
  crossed[, moderator := rep(moderator_spec$moderator, times = nrow(specs))]
  crossed[]
}

fit_moderation <- function(
  data,
  spec,
  moderator_type,
  base_covariates,
  spline_covariates,
  knot_probs
) {
  moderator <- spec$moderator
  sample <- select_model_sample(data, spec)
  inputs <- prepare_model_inputs(
    data = sample,
    predictor = spec$predictor,
    outcome = spec$outcome,
    covariates = unique(c(
      base_covariates,
      spec$extra_covariates[[1]],
      moderator
    )),
    spline_covariates = spline_covariates,
    knot_probs = knot_probs
  )
  adjustment_terms <- inputs$adjustment_terms[names(inputs$adjustment_terms) != moderator]
  full_formula <- make_model_formula(
    spec$outcome,
    c(paste(inputs$predictor_term, "*", moderator), adjustment_terms)
  )
  reduced_formula <- make_model_formula(
    spec$outcome,
    c(inputs$predictor_term, moderator, adjustment_terms)
  )
  # Attach the fitted sample: conditional prediction grids are built from it,
  # and the formula's spline terms need it once the fit leaves this function.
  full_model <- marginaleffects::set_modeldata(
    lm(full_formula, data = inputs$model_data),
    inputs$model_data
  )
  list(
    full_model = full_model,
    reduced_model = lm(reduced_formula, data = inputs$model_data),
    model_data = inputs$model_data,
    analysis_profile = spec$analysis_profile,
    cohort = spec$cohort,
    predictor = spec$predictor,
    outcome = spec$outcome,
    moderator = moderator,
    moderator_type = moderator_type,
    n_excluded_cohort = nrow(data) - nrow(sample),
    n_complete = inputs$n_complete
  )
}

# Binary moderators: their levels. Continuous: values at percentiles of the
# model sample, labelled by percentile.
moderator_levels <- function(model, moderator_probs) {
  values <- model$model_data[[model$moderator]]
  if (model$moderator_type == "binary") {
    levels <- levels(droplevels(values))
    return(data.table(
      subgroup = levels,
      moderator_value = levels,
      n_subgroup = as.integer(table(droplevels(values))[levels])
    ))
  }
  data.table(
    subgroup = paste0("p", moderator_probs * 100),
    moderator_value = unname(quantile(values, moderator_probs)),
    n_subgroup = NA_integer_
  )
}

moderation_comparison <- function(model, contrast, covariance, level = NULL) {
  newdata <- copy(model$model_data)
  if (!is.null(level)) {
    value <- level$moderator_value
    if (model$moderator_type == "binary") {
      value <- factor(value, levels = levels(newdata[[model$moderator]]))
    }
    newdata[, (model$moderator) := value]
  }
  extract_comparison(
    model = model$full_model,
    model_data = newdata,
    predictor = model$predictor,
    from_value = contrast$from_value,
    to_value = contrast$to_value,
    covariance = covariance
  )
}

# Overall rows average over each participant's observed moderator value.
# Subgroup/percentile rows set every participant to that moderator value and
# average over the remaining covariates. For a binary moderator this is the
# counterfactual subgroup effect under the full sample's covariate mix.
extract_moderation_results <- function(model, contrast_probs, moderator_probs) {
  contrasts <- make_predictor_contrasts(
    model$model_data,
    model$predictor,
    contrast_probs
  )
  levels <- moderator_levels(model, moderator_probs)
  hc3 <- sandwich::vcovHC(model$full_model, type = "HC3")
  interaction_p <- c(
    standard = anova(model$reduced_model, model$full_model)[["Pr(>F)"]][[2]],
    hc3 = lmtest::waldtest(
      model$reduced_model,
      model$full_model,
      vcov = hc3
    )[["Pr(>F)"]][[2]]
  )
  rows <- list()
  for (inference in c("standard", "hc3")) {
    covariance <- if (inference == "hc3") hc3 else NULL
    for (i in seq_len(nrow(contrasts))) {
      contrast <- contrasts[i]
      overall <- moderation_comparison(model, contrast, covariance)
      overall[, `:=`(
        subgroup = "overall",
        moderator_value = NA_character_,
        n_subgroup = model$n_complete
      )]
      grouped <- rbindlist(lapply(seq_len(nrow(levels)), function(j) {
        result <- moderation_comparison(model, contrast, covariance, levels[j])
        result[, `:=`(
          subgroup = levels$subgroup[[j]],
          moderator_value = as.character(levels$moderator_value[[j]]),
          n_subgroup = levels$n_subgroup[[j]]
        )]
      }))
      result <- rbind(overall, grouped)
      result[, `:=`(
        analysis_profile = model$analysis_profile,
        cohort = model$cohort,
        predictor = model$predictor,
        outcome = model$outcome,
        moderator = model$moderator,
        contrast = contrast$contrast,
        inference_type = inference,
        from_percentile = contrast$from_percentile,
        to_percentile = contrast$to_percentile,
        from_value = contrast$from_value,
        to_value = contrast$to_value,
        interaction_p = interaction_p[[inference]],
        n_complete = model$n_complete,
        n_excluded_cohort = model$n_excluded_cohort
      )]
      rows[[length(rows) + 1L]] <- result
    }
  }
  results <- rbindlist(rows)
  setcolorder(results, c(
    "analysis_profile", "cohort", "moderator", "predictor", "outcome",
    "subgroup", "moderator_value", "contrast", "inference_type"
  ))
  results[]
}

# One conditional curve per subgroup or moderator percentile, clipped to the
# model's own predictor window, for both inference types.
predict_moderation_curves <- function(model, conf_level, x_probs, moderator_probs) {
  limits <- quantile(model$model_data[[model$predictor]], x_probs)
  levels <- moderator_levels(model, moderator_probs)
  values <- levels$moderator_value
  condition <- list(
    seq(limits[[1]], limits[[2]], length.out = 50),
    values
  )
  names(condition) <- c(model$predictor, model$moderator)
  curves <- rbindlist(lapply(c("standard", "hc3"), function(inference) {
    covariance <- if (inference == "hc3") {
      sandwich::vcovHC(model$full_model, type = "HC3")
    } else {
      NULL
    }
    curve <- as.data.table(marginaleffects::plot_predictions(
      model$full_model,
      condition = condition,
      conf_level = conf_level,
      vcov = covariance,
      draw = FALSE
    ))
    curve[, `:=`(
      x = get(model$predictor),
      curve_group = levels$subgroup[match(
        as.character(get(model$moderator)),
        as.character(values)
      )],
      inference_type = inference
    )]
    curve[, .(x, estimate, conf_low = conf.low, conf_high = conf.high, curve_group, inference_type)]
  }))
  curves[, `:=`(
    analysis_profile = model$analysis_profile,
    cohort = model$cohort,
    predictor = model$predictor,
    outcome = model$outcome,
    moderator = model$moderator,
    curve_role = "analysis"
  )]
  curves[]
}

# Exact fitted sample; the moderator value colours each point.
extract_moderation_observations <- function(model) {
  moderator <- model$model_data[[model$moderator]]
  data.table(
    analysis_profile = model$analysis_profile,
    cohort = model$cohort,
    predictor = model$predictor,
    outcome = model$outcome,
    moderator = model$moderator,
    x = model$model_data[[model$predictor]],
    y = model$model_data[[model$outcome]],
    group = if (is.factor(moderator)) as.character(moderator) else NA_character_,
    moderator_value = if (is.factor(moderator)) NA_real_ else moderator
  )
}

# Plot specifications per moderator: grouped fluid/MRI panels and paired
# biomarker views only, with conventional bands. HC3 inference stays in the
# result tables. plot_id includes the moderator so files are unique.
make_moderation_plot_specs <- function(predictions, settings, pairs) {
  specs <- rbindlist(lapply(unique(predictions$moderator), function(selected) {
    spec <- make_plot_specs(predictions[moderator == selected], settings, pairs)
    spec[, moderator := selected]
  }))
  specs <- specs[
    plot_view == "isolated" &
      inference_type == "standard" &
      grepl("^(all|pair)_", selection)
  ]
  specs[, plot_id := paste(moderator, plot_id, sep = "__")]
  make_scatter_variants(specs)
}

# One outcome's plot. Legends are drawn once per composed panel by
# compose_moderation_plot, so each outcome plot keeps its legend for extraction
# and the composer removes it. Continuous-moderator points share colour limits
# across the job (point_limits) so one colour bar describes every subplot.
build_moderation_plot <- function(
  spec,
  predictions,
  x_limits,
  settings,
  predictor_labels,
  observations = NULL,
  show_points = FALSE,
  moderator_spec,
  point_limits = NULL
) {
  moderator_info <- moderator_spec[moderator == spec$moderator]
  binary <- moderator_info$type == "binary"
  curves <- predictions[
    moderator == spec$moderator &
      analysis_profile == spec$analysis_profile &
      cohort == spec$cohort &
      predictor == spec$predictor &
      inference_type == spec$inference_type &
      outcome %in% spec$outcomes[[1]]
  ]
  x_axis <- x_limits[predictor == spec$predictor]
  x_label <- predictor_labels[predictor == spec$predictor, predictor_label]
  palette <- if (binary) {
    c(No = "#0072B2", Yes = "#D55E00")
  } else {
    c(p25 = "#56B4E9", p50 = "#0072B2", p75 = "#D55E00")
  }
  group_labels <- if (binary) {
    c(No = "No", Yes = "Yes")
  } else {
    c(p25 = "25th percentile", p50 = "50th percentile", p75 = "75th percentile")
  }
  plots <- lapply(spec$outcomes[[1]], function(selected_outcome) {
    outcome_curves <- curves[outcome == selected_outcome]
    points <- NULL
    if (show_points) {
      points <- observations[
        moderator == spec$moderator &
          analysis_profile == spec$analysis_profile &
          cohort == spec$cohort &
          predictor == spec$predictor &
          outcome == selected_outcome
      ]
    }
    y_axis <- make_y_limits(outcome_curves, x_axis, points)
    plot <- ggplot()
    if (show_points && binary) {
      plot <- plot +
        geom_point(
          data = points,
          aes(x = x, y = y, colour = group),
          alpha = .35,
          size = .8,
          show.legend = FALSE
        )
    }
    if (show_points && !binary) {
      # Continuous colour for points, then a new colour scale for the curves.
      plot <- plot +
        geom_point(
          data = points,
          aes(x = x, y = y, colour = moderator_value),
          alpha = .6,
          size = .9
        ) +
        scale_colour_viridis_c(
          name = paste("Observed", moderator_info$label),
          limits = point_limits,
          n.breaks = 4,
          guide = guide_colourbar(
            order = 2,
            barwidth = 12,
            barheight = .5,
            title.position = "top"
          )
        ) +
        ggnewscale::new_scale_colour()
    }
    plot +
      geom_ribbon(
        data = outcome_curves,
        aes(x = x, ymin = conf_low, ymax = conf_high, fill = curve_group),
        alpha = .15
      ) +
      geom_line(
        data = outcome_curves,
        aes(x = x, y = estimate, colour = curve_group),
        linewidth = .65
      ) +
      scale_colour_manual(
        values = palette,
        labels = group_labels,
        name = moderator_info$label,
        guide = guide_legend(order = 1, title.position = "top")
      ) +
      scale_fill_manual(
        values = palette,
        labels = group_labels,
        name = moderator_info$label,
        guide = guide_legend(order = 1, title.position = "top")
      ) +
      coord_cartesian(
        xlim = c(x_axis$x_min, x_axis$x_max),
        ylim = c(y_axis$y_min, y_axis$y_max),
        expand = FALSE
      ) +
      cowplot::theme_cowplot() +
      theme(
        legend.position = "bottom",
        legend.box = "horizontal",
        legend.box.spacing = unit(1, "lines"),
        legend.spacing.x = unit(2, "lines"),
        legend.text = element_text(margin = margin(l = 4, r = 12))
      ) +
      labs(
        x = x_label,
        y = settings[outcome == selected_outcome, outcome_label]
      )
  })
  # write_plot_job builds one outcome per component and composes the view.
  if (length(plots) == 1L) plots[[1]] else compose_moderation_plot(plots)
}

# Outcome plots without legends, then their shared legend once underneath.
compose_moderation_plot <- function(plots) {
  legend <- cowplot::get_plot_component(plots[[1]], "guide-box-bottom")
  bare <- lapply(plots, function(plot) plot + theme(legend.position = "none"))
  panel <- if (length(bare) == 1L) {
    bare[[1]]
  } else {
    cowplot::plot_grid(plotlist = bare, ncol = 2, labels = "AUTO")
  }
  # Size the legend row in inches so it fits whatever the panel's height.
  total <- report_plot_height(length(plots))
  legend_height <- grid::convertHeight(sum(legend$heights), "in", valueOnly = TRUE) + .15
  cowplot::plot_grid(
    panel,
    legend,
    ncol = 1,
    rel_heights = c(total - legend_height, legend_height)
  )
}

# Binds the moderator specification for write_plot_job's builder interface.
# Component specs carry only the shared columns, so each job has a single
# moderator (a job key), recovered from the job's predictions. Continuous
# point colours use the job's observed range so subplots share one scale.
moderation_plot_builder <- function(moderator_spec) {
  function(spec, predictions, x_limits, settings, predictor_labels,
           observations = NULL, show_points = FALSE) {
    spec <- copy(spec)
    spec[, moderator := unique(predictions$moderator)]
    continuous <- moderator_spec[moderator == spec$moderator, type] == "continuous"
    point_limits <- if (show_points && continuous) {
      range(observations$moderator_value, na.rm = TRUE)
    } else {
      NULL
    }
    build_moderation_plot(
      spec, predictions, x_limits, settings, predictor_labels,
      observations, show_points, moderator_spec, point_limits
    )
  }
}

write_moderation_results <- function(results, settings, predictor_labels, output_root) {
  path <- file.path(output_root, "results", "moderation_effects.csv")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  fwrite(prepare_result_export(results, settings, predictor_labels), path)
  path
}

write_moderation_payload <- function(
  plot_fragments,
  results,
  demographics,
  moderator_spec,
  settings,
  predictor_labels,
  output_root,
  render_settings
) {
  tables <- list(
    report_mode = render_settings$mode,
    results = prepare_result_export(results, settings, predictor_labels),
    demographics = demographics,
    moderators = moderator_spec,
    predictors = predictor_labels
  )
  path <- file.path(
    output_root,
    "report-assets",
    render_settings$mode,
    "payload.json"
  )
  stream_report_payload(plot_fragments, tables, path)
}
