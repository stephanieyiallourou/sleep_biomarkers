# Payload contains aggregate tables and exported figures, never model objects
# or raw observation records. Scatter figures display approved individual
# measurements without identifiers. All files are explicit targets dependencies.
write_report_payload <- function(
  plot_specs,
  plot_files,
  results,
  fdr_results,
  comparisons,
  demographics,
  settings,
  predictor_labels,
  output_root,
  render_settings
) {
  assets <- copy(plot_specs)
  png_paths <- plot_files[endsWith(plot_files, ".png")]
  pdf_paths <- plot_files[endsWith(plot_files, ".pdf")]
  assets[,
    png := vapply(
      plot_id,
      function(id) {
        base64enc::dataURI(
          file = png_paths[match(paste0(id, ".png"), basename(png_paths))],
          mime = "image/png"
        )
      },
      character(1)
    )
  ]
  if ("pdf" %in% render_settings$formats) {
    assets[,
      pdf := vapply(
        plot_id,
        function(id) {
          base64enc::dataURI(
            file = pdf_paths[match(paste0(id, ".pdf"), basename(pdf_paths))],
            mime = "application/pdf"
          )
        },
        character(1)
      )
    ]
  }
  keys <- c(
    "analysis_profile",
    "cohort",
    "predictor",
    "outcome",
    "contrast",
    "inference_type"
  )
  q_values <- fdr_results[, c(keys, "q_value_fdr"), with = FALSE]
  table <- merge(results, q_values, by = keys, all.x = TRUE, sort = FALSE)
  payload <- list(
    report_mode = render_settings$mode,
    plots = assets,
    results = prepare_result_export(table, settings, predictor_labels),
    comparisons = prepare_result_export(
      comparisons,
      settings,
      predictor_labels
    ),
    demographics = demographics,
    predictors = predictor_labels
  )
  path <- file.path(
    output_root,
    "report-assets",
    render_settings$mode,
    "payload.json"
  )
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(
    payload,
    path,
    dataframe = "rows",
    auto_unbox = TRUE,
    digits = NA,
    na = "null",
    null = "null"
  )
  path
}

publish_report <- function(
  shell,
  payload_file,
  output_root,
  mode = "publication"
) {
  # The small Quarto shell is rendered separately: Pandoc need not process
  # hundreds of embedded plots/PDFs. Inject the already encoded payload once.
  # tar_quarto also returns tracked HTML includes, such as controls.html.
  html_path <- shell[basename(shell) == "results.html"]
  stopifnot(length(html_path) == 1L)
  html <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
  payload <- paste(readLines(payload_file, warn = FALSE), collapse = "\n")
  # JSON permits Unicode escapes; prevent labels from closing the script tag.
  payload <- gsub("<", "\\u003c", payload, fixed = TRUE)
  marker <- "<!-- REPORT_PAYLOAD -->"
  stopifnot(grepl(marker, html, fixed = TRUE))
  pieces <- strsplit(html, marker, fixed = TRUE)[[1]]
  rendered <- paste0(
    pieces[[1]],
    '<script id="report-data" type="application/json">',
    payload,
    '</script>',
    pieces[[2]]
  )
  filename <- if (mode == "exploration") {
    "sleep-biomarkers-exploration.html"
  } else {
    "sleep-biomarkers.html"
  }
  path <- file.path(output_root, filename)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(rendered, path, useBytes = TRUE)
  path
}

report_targets <- list(
  tar_target(
    report_payload_file,
    write_report_payload(
      report_plot_spec,
      report_plot_files,
      main_effect_results,
      main_effect_fdr_results,
      matched_sensitivity_results,
      demographic_tables,
      outcome_settings,
      predictor_display_spec,
      output_root,
      report_render_settings
    ),
    format = "file"
  ),
  tarchetypes::tar_quarto(
    report_shell,
    path = "report/results.qmd",
    extra_files = c(
      "report/report.css",
      "report/controls.html",
      "report/report.js"
    ),
    quiet = TRUE
  ),
  tar_target(
    results_report,
    publish_report(report_shell, report_payload_file, output_root, report_mode),
    format = "file"
  )
)
