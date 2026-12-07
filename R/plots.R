# Y-axis titles break onto two lines so long labels stay clear of the panel
# letters. Result tables keep the full label.
wrap_axis_label <- function(label, width = 22) {
  paste(strwrap(label, width), collapse = "\n")
}

make_report_render_settings <- function(mode, settings) {
  mode <- match.arg(mode, c("publication", "exploration"))
  settings$mode <- mode
  settings$dpi <- if (mode == "exploration") 150 else settings$dpi
  settings$formats <- if (mode == "exploration") "webp" else c("png", "pdf")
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
    label <- wrap_axis_label(
      settings[outcome == selected_outcome, outcome_label]
    )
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
      theme_lab() +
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
  patchwork::wrap_plots(plots, ncol = 2) +
    patchwork::plot_annotation(tag_levels = "A")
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

# PNG and PDF for publication, lossy WebP for screen reports.
report_plot_device <- function(path, dpi) {
  if (endsWith(path, ".pdf")) {
    return(grDevices::cairo_pdf)
  }
  if (endsWith(path, ".webp")) {
    return(function(filename, width, height, ...) {
      ragg::agg_webp(
        filename,
        width = width,
        height = height,
        units = "in",
        res = dpi,
        lossy = TRUE,
        quality = 80
      )
    })
  }
  "png"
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
      device = report_plot_device(path, export_settings$dpi)
    )
  }
  paths
}

# One row per cohort/profile/predictor. Nested tables are genuinely tabular job
# inputs, not static branches: targets slices these rows with vector iteration.
make_plot_jobs <- function(
  specs,
  predictions,
  observations,
  x_limits,
  settings,
  predictor_labels,
  keys = c("cohort", "analysis_profile", "predictor")
) {
  jobs <- unique(specs[, ..keys])
  jobs[, job_id := do.call(paste, c(.SD, sep = "__")), .SDcols = keys]
  # Index private copies once, rather than scanning the full tables per image.
  views <- copy(specs)
  curves <- copy(predictions)
  points <- copy(observations)
  setkeyv(views, keys)
  setkeyv(curves, keys)
  setkeyv(points, keys)
  inputs <- lapply(seq_len(nrow(jobs)), function(i) {
    key <- jobs[i, ..keys]
    job_views <- views[key, nomatch = 0]
    outcomes <- unique(unlist(job_views$outcomes, use.names = FALSE))
    list(
      views = job_views,
      predictions = curves[key, nomatch = 0],
      observations = points[key, nomatch = 0],
      x_limits = x_limits[predictor == key$predictor],
      settings = settings[outcome %in% outcomes],
      predictor_labels = predictor_labels[predictor == key$predictor]
    )
  })
  for (column in c(
    "views",
    "predictions",
    "observations",
    "x_limits",
    "settings",
    "predictor_labels"
  )) {
    jobs[, (column) := lapply(inputs, `[[`, column)]
  }
  jobs[]
}

plot_component_key <- function(
  inference_type,
  plot_view,
  show_points,
  outcome
) {
  paste(inference_type, plot_view, show_points, outcome, sep = "__")
}

build_job_components <- function(job, build_plot = build_report_plot) {
  views <- job$views[[1]]
  components <- unique(views[,
    .(outcome = unlist(outcomes, use.names = FALSE)),
    by = .(
      analysis_profile,
      cohort,
      predictor,
      inference_type,
      plot_view,
      show_points
    )
  ])
  components[, outcomes := lapply(outcome, identity)]
  plots <- lapply(seq_len(nrow(components)), function(i) {
    spec <- components[i]
    build_plot(
      spec,
      job$predictions[[1]],
      job$x_limits[[1]],
      job$settings[[1]],
      job$predictor_labels[[1]],
      job$observations[[1]],
      spec$show_points
    )
  })
  names(plots) <- with(
    components,
    plot_component_key(inference_type, plot_view, show_points, outcome)
  )
  plots
}

write_plot_job <- function(
  job,
  export_settings,
  output_root,
  build_plot = build_report_plot,
  compose_plot = compose_report_plot
) {
  # Construct each outcome/variant once, reusing it in individual and grouped
  # views. Plot objects live only on this worker, never in the targets store.
  components <- build_job_components(job, build_plot)
  views <- job$views[[1]]
  paths <- lapply(seq_len(nrow(views)), function(i) {
    spec <- views[i]
    keys <- plot_component_key(
      spec$inference_type,
      spec$plot_view,
      spec$show_points,
      spec$outcomes[[1]]
    )
    plot <- compose_plot(unname(components[keys]))
    save_report_plot(plot, spec, export_settings, output_root)
  })
  unlist(paths, use.names = FALSE)
}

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
      theme_lab() +
      theme(
        legend.position = "bottom",
        legend.box = "horizontal",
        legend.box.spacing = unit(1, "lines"),
        legend.spacing.x = unit(2, "lines"),
        legend.text = element_text(margin = margin(l = 4, r = 12))
      ) +
      labs(
        x = x_label,
        y = wrap_axis_label(
          settings[outcome == selected_outcome, outcome_label]
        )
      )
  })
  # write_plot_job builds one outcome per component and composes the view.
  if (length(plots) == 1L) plots[[1]] else compose_moderation_plot(plots)
}

# Outcome plots in a grid with their shared legend once underneath. Every
# outcome plot carries the same legend (continuous-moderator points share colour
# limits across the job), so patchwork collects it.
compose_moderation_plot <- function(plots) {
  if (length(plots) == 1L) {
    return(plots[[1]])
  }
  patchwork::wrap_plots(plots, ncol = 2) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(tag_levels = "A") &
    theme(legend.position = "bottom")
}

# Binds the moderator specification for write_plot_job's builder interface.
# Component specs carry only the shared columns, so each job has a single
# moderator (a job key), recovered from the job's predictions. Continuous
# point colours use the job's observed range so subplots share one scale.
moderation_plot_builder <- function(moderator_spec) {
  function(
    spec,
    predictions,
    x_limits,
    settings,
    predictor_labels,
    observations = NULL,
    show_points = FALSE
  ) {
    spec <- copy(spec)
    spec[, moderator := unique(predictions$moderator)]
    continuous <- moderator_spec[moderator == spec$moderator, type] ==
      "continuous"
    point_limits <- if (show_points && continuous) {
      range(observations$moderator_value, na.rm = TRUE)
    } else {
      NULL
    }
    build_moderation_plot(
      spec,
      predictions,
      x_limits,
      settings,
      predictor_labels,
      observations,
      show_points,
      moderator_spec,
      point_limits
    )
  }
}
