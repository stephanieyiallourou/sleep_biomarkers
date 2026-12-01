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
