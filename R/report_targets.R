# Payload contains aggregate tables and exported figures, never model objects
# or raw observation records. Scatter figures display approved individual
# measurements without identifiers. All files are explicit targets dependencies.
write_report_plot_fragment <- function(
  plot_specs,
  plot_files,
  render_settings,
  output_root,
  keys = c("cohort", "analysis_profile", "predictor")
) {
  png_paths <- plot_files[endsWith(plot_files, ".png")]
  ids <- tools::file_path_sans_ext(basename(png_paths))
  specs <- plot_specs[match(ids, plot_id)]
  key <- unique(specs[, ..keys])
  job_id <- do.call(paste, c(key, sep = "__"))
  path <- file.path(
    output_root,
    "report-assets",
    render_settings$mode,
    "fragments",
    paste0(job_id, ".jsonl")
  )
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  connection <- file(path, "w", encoding = "UTF-8")
  on.exit(close(connection))
  pdf_paths <- plot_files[endsWith(plot_files, ".pdf")]
  for (i in seq_len(nrow(specs))) {
    asset <- copy(specs[i])
    asset[,
      png := base64enc::dataURI(file = png_paths[[i]], mime = "image/png")
    ]
    if ("pdf" %in% render_settings$formats) {
      pdf <- pdf_paths[match(
        paste0(asset$plot_id, ".pdf"),
        basename(pdf_paths)
      )]
      asset[, pdf := base64enc::dataURI(file = pdf, mime = "application/pdf")]
    }
    # One JSON object per line keeps downstream assembly bounded to one asset.
    json <- jsonlite::toJSON(
      asset,
      dataframe = "rows",
      auto_unbox = TRUE,
      digits = 17,
      na = "null",
      null = "null"
    )
    writeLines(
      substring(json, 2L, nchar(json) - 1L),
      connection,
      useBytes = TRUE
    )
  }
  path
}

write_report_payload <- function(
  plot_fragments,
  results,
  fdr_results,
  comparisons,
  demographics,
  settings,
  predictor_labels,
  output_root,
  render_settings
) {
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
  tables <- list(
    report_mode = render_settings$mode,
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
  stream_report_payload(plot_fragments, tables, path)
}

# Streams image fragments one line at a time, then appends aggregate tables.
stream_report_payload <- function(plot_fragments, tables, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  output <- file(path, "w", encoding = "UTF-8")
  on.exit(close(output))
  writeLines('{"plots":[', output)
  first <- TRUE
  for (fragment in plot_fragments) {
    input <- file(fragment, "r", encoding = "UTF-8")
    tryCatch(
      {
        repeat {
          line <- readLines(input, n = 1L, warn = FALSE)
          if (!length(line)) {
            break
          }
          if (!first) {
            writeLines(",", output)
          }
          writeLines(line, output, useBytes = TRUE)
          first <- FALSE
        }
      },
      finally = close(input)
    )
  }
  json <- jsonlite::toJSON(
    tables,
    dataframe = "rows",
    auto_unbox = TRUE,
    digits = 17,
    na = "null",
    null = "null"
  )
  # Drop the opening brace only; the table object supplies the closing brace.
  writeLines(paste0("],", substring(json, 2L)), output, useBytes = TRUE)
  path
}

publish_report <- function(
  shell,
  payload_file,
  output_root,
  mode = "publication",
  filename = if (mode == "exploration") {
    "sleep-biomarkers-exploration.html"
  } else {
    "sleep-biomarkers.html"
  },
  shell_html = "results.html"
) {
  # tar_quarto also returns tracked HTML includes, such as controls.html.
  html_path <- shell[basename(shell) == shell_html]
  stopifnot(length(html_path) == 1L)
  html <- paste(readLines(html_path, warn = FALSE), collapse = "\n")
  marker <- "<!-- REPORT_PAYLOAD -->"
  stopifnot(grepl(marker, html, fixed = TRUE))
  pieces <- strsplit(html, marker, fixed = TRUE)[[1]]
  path <- file.path(output_root, filename)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  output <- file(path, "w", encoding = "UTF-8")
  on.exit(close(output))
  input <- file(payload_file, "r", encoding = "UTF-8")
  on.exit(close(input), add = TRUE)
  writeLines(
    paste0(pieces[[1]], '<script id="report-data" type="application/json">'),
    output,
    useBytes = TRUE
  )
  # The payload is line-oriented. Escape labels without copying the entire
  # base64-heavy document into several full-size R strings.
  repeat {
    line <- readLines(input, n = 1L, warn = FALSE)
    if (!length(line)) {
      break
    }
    writeLines(
      gsub("<", "\\u003c", line, fixed = TRUE),
      output,
      useBytes = TRUE
    )
  }
  writeLines(paste0('</script>', pieces[[2]]), output, useBytes = TRUE)
  path
}

report_targets <- list(
  tar_target(
    report_plot_fragment,
    write_report_plot_fragment(
      report_plot_spec,
      report_plot_files,
      report_render_settings,
      output_root
    ),
    pattern = map(report_plot_files),
    format = "file",
    retrieval = "worker"
  ),
  tar_target(
    report_payload_file,
    write_report_payload(
      report_plot_fragment,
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
      "report/report-common.js",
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
