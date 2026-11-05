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
source("R/plot_jobs.R")
source("R/demographics_targets.R")
# Load only helpers, not tar_quarto definitions that discover project files.
for (expr in as.list(parse("R/report_targets.R"))) {
  if (
    is.call(expr) &&
      identical(expr[[1]], as.name("<-")) &&
      is.call(expr[[3]]) &&
      identical(expr[[3]][[1]], as.name("function"))
  ) {
    eval(expr)
  }
}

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
  observations <- rbindlist(lapply(models, extract_plot_observations))
  stopifnot(
    !any(
      c("subject_id", "inference_type", "curve_role") %in% names(observations)
    )
  )
  specs <- make_scatter_variants(make_plot_specs(curves, settings, pairs))
  stopifnot(
    nrow(specs[show_points == TRUE]) == nrow(specs[show_points == FALSE])
  )
  stopifnot(
    !anyDuplicated(specs$plot_id),
    all(lengths(specs[cohort == "paired", outcomes]) == 2L),
    !any(
      specs$plot_view == "overlay" &
        specs$analysis_profile %in% c("biomarker", "mri")
    )
  )
  export_settings <- make_report_render_settings(
    "publication",
    list(width = 8, dpi = 72, background = "white")
  )
  exploration_settings <- make_report_render_settings(
    "exploration",
    export_settings
  )
  stopifnot(
    exploration_settings$dpi == 100,
    identical(exploration_settings$formats, "png"),
    export_settings$dpi == 72
  )
  single <- specs[selection == "p" & plot_view == "isolated"][1]
  plain <- build_report_plot(
    single,
    curves,
    xlimits,
    ylimits,
    settings,
    labels,
    observations,
    show_points = FALSE
  )
  scatter <- build_report_plot(
    single,
    curves,
    xlimits,
    ylimits,
    settings,
    labels,
    observations,
    show_points = TRUE
  )
  expected_points <- observations[
    analysis_profile == single$analysis_profile &
      cohort == single$cohort &
      predictor == single$predictor &
      outcome == "p"
  ]
  stopifnot(
    !any(vapply(
      plain$layers,
      function(x) inherits(x$geom, "GeomPoint"),
      logical(1)
    )),
    inherits(scatter$layers[[1]]$geom, "GeomPoint"),
    identical(scatter$layers[[1]]$data, expected_points),
    identical(plain$coordinates$limits, scatter$coordinates$limits)
  )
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
  # Extra synthetic metadata exercises lossless JSON and HTML-safe streaming.
  chosen[, `:=`(
    metadata_note = '</script> & "Quoted" café',
    metadata_precision = 0.12345678901234567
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
      tmp,
      observations,
      show_points = chosen$show_points[[i]]
    )
  }))
  stopifnot(all(file.exists(paths)), all(file.info(paths)$size > 0))
  inputs_before <- serialize(
    list(chosen, curves, observations, xlimits, ylimits),
    NULL
  )
  jobs <- make_plot_jobs(
    chosen,
    curves,
    observations,
    xlimits,
    ylimits,
    settings,
    labels
  )
  stopifnot(
    identical(
      inputs_before,
      serialize(list(chosen, curves, observations, xlimits, ylimits), NULL)
    ),
    nrow(jobs) < nrow(chosen),
    all(vapply(
      seq_len(nrow(jobs)),
      function(i) {
        all(jobs$predictions[[i]]$cohort == jobs$cohort[[i]]) &&
          all(
            jobs$observations[[i]]$analysis_profile ==
              jobs$analysis_profile[[i]]
          )
      },
      logical(1)
    ))
  )
  batched_paths <- unlist(lapply(seq_len(nrow(jobs)), function(i) {
    write_plot_job(jobs[i], export_settings, file.path(tmp, "batched"))
  }))
  stopifnot(setequal(basename(paths), basename(batched_paths)))
  pngs <- paths[endsWith(paths, ".png")]
  paired_pngs <- batched_paths[match(basename(pngs), basename(batched_paths))]
  stopifnot(identical(
    unname(tools::md5sum(pngs)),
    unname(tools::md5sum(paired_pngs))
  ))
  fragments <- vapply(
    seq_len(nrow(jobs)),
    function(i) {
      ids <- jobs$views[[i]]$plot_id
      files <- batched_paths[
        tools::file_path_sans_ext(basename(batched_paths)) %in% ids
      ]
      write_report_plot_fragment(
        chosen,
        files,
        export_settings,
        file.path(tmp, "batched")
      )
    },
    character(1)
  )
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
    fragments,
    result,
    fdr,
    comparisons,
    demographics,
    settings,
    labels,
    tmp,
    export_settings
  )
  decoded <- jsonlite::read_json(payload)
  stopifnot(identical(
    sort(vapply(decoded$results, `[[`, numeric(1), "estimate")),
    sort(result$estimate)
  ))
  stopifnot(setequal(
    vapply(decoded$plots, `[[`, character(1), "plot_id"),
    chosen$plot_id
  ))
  expected_metadata <- jsonlite::fromJSON(
    jsonlite::toJSON(
      chosen,
      dataframe = "rows",
      auto_unbox = TRUE,
      digits = 17
    ),
    simplifyVector = FALSE
  )
  for (asset in decoded$plots) {
    expected <- expected_metadata[[match(asset$plot_id, chosen$plot_id)]]
    stopifnot(
      identical(asset[names(expected)], expected),
      identical(asset$metadata_note, '</script> & "Quoted" café'),
      identical(asset$metadata_precision, 0.12345678901234567)
    )
    original_png <- paths[basename(paths) == paste0(asset$plot_id, ".png")]
    stopifnot(identical(
      asset$png,
      base64enc::dataURI(file = original_png, mime = "image/png")
    ))
  }
  stopifnot(
    length(decoded$plots) == nrow(chosen),
    !"model_data" %in% names(decoded),
    startsWith(decoded$plots[[1]]$png, "data:image/png;base64,"),
    startsWith(decoded$plots[[1]]$pdf, "data:application/pdf;base64,")
  )
  exploration_paths <- unlist(lapply(seq_len(nrow(chosen)), function(i) {
    write_plot_view(
      chosen[i],
      curves,
      xlimits,
      ylimits,
      settings,
      labels,
      exploration_settings,
      tmp,
      observations,
      chosen$show_points[[i]]
    )
  }))
  stopifnot(
    all(endsWith(exploration_paths, ".png")),
    !length(list.files(
      file.path(tmp, "report-assets", "exploration"),
      pattern = "\\.pdf$",
      recursive = TRUE
    ))
  )
  batched_exploration <- unlist(lapply(seq_len(nrow(jobs)), function(i) {
    write_plot_job(jobs[i], exploration_settings, file.path(tmp, "batched"))
  }))
  stopifnot(
    setequal(basename(exploration_paths), basename(batched_exploration)),
    all(endsWith(batched_exploration, ".png")),
    identical(
      unname(tools::md5sum(exploration_paths)),
      unname(tools::md5sum(batched_exploration[
        match(basename(exploration_paths), basename(batched_exploration))
      ]))
    )
  )
  exploration_fragments <- vapply(
    seq_len(nrow(jobs)),
    function(i) {
      ids <- jobs$views[[i]]$plot_id
      files <- batched_exploration[
        tools::file_path_sans_ext(basename(batched_exploration)) %in% ids
      ]
      write_report_plot_fragment(chosen, files, exploration_settings, tmp)
    },
    character(1)
  )
  exploration_payload <- write_report_payload(
    exploration_fragments,
    result,
    fdr,
    comparisons,
    demographics,
    settings,
    labels,
    tmp,
    exploration_settings
  )
  lightweight <- jsonlite::read_json(exploration_payload)
  stopifnot(
    lightweight$report_mode == "exploration",
    all(vapply(lightweight$plots, function(x) is.null(x$pdf), logical(1))),
    !any(c("observations", "model_data") %in% names(lightweight))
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
  embedded_json <- function(text) {
    marker <- '<script id="report-data" type="application/json">'
    start <- regexpr(marker, text, fixed = TRUE)
    rest <- substring(text, start + attr(start, "match.length"))
    end <- regexpr("</script>", rest, fixed = TRUE)
    jsonlite::fromJSON(substring(rest, 1L, end - 1L), simplifyVector = FALSE)
  }
  stopifnot(identical(embedded_json(document), decoded))
  exploration_html <- publish_report(
    "results.html",
    exploration_payload,
    tmp,
    "exploration"
  )
  lightweight_document <- paste(
    readLines(exploration_html, warn = FALSE),
    collapse = "\n"
  )
  stopifnot(
    basename(exploration_html) == "sleep-biomarkers-exploration.html",
    !grepl("data:application/pdf", lightweight_document, fixed = TRUE),
    grepl('id="show-observed-points"', lightweight_document, fixed = TRUE),
    identical(embedded_json(lightweight_document), lightweight)
  )
  cat(
    "PASS: scatter variants, PNG-only exploration, synthetic inference, comparisons, axes, cowplot PNG/PDF exports, demographics and self-contained Quarto report\n"
  )
})
