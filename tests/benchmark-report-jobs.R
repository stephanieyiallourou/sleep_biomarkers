# Data-free comparison of the old per-view schedule and the batched schedule.
# Only listed source files and invented fixtures are read. All stores, exports
# and timing files live in a fresh temporary directory and are removed afterward.
library(targets)
library(data.table)
source("R/output_targets.R")
source("R/plot_jobs.R")
source("tests/helpers/report-job-fixture.R")

local({
  tmp <- tempfile("synthetic-plot-benchmark-")
  dir.create(tmp)
  old <- getwd()
  on.exit({
    setwd(old)
    unlink(tmp, recursive = TRUE)
  })
  fixture <- make_synthetic_plot_inputs()
  saveRDS(fixture, file.path(tmp, "fixture.rds"))
  for (file in c("R/output_targets.R", "R/plot_jobs.R")) {
    file.copy(file, file.path(tmp, basename(file)))
  }
  functions <- Filter(
    function(expr) {
      is.call(expr) &&
        identical(expr[[1]], as.name("<-")) &&
        is.call(expr[[3]]) &&
        identical(expr[[3]][[1]], as.name("function"))
    },
    as.list(parse("R/report_targets.R"))
  )
  writeLines(
    unlist(lapply(functions, deparse)),
    file.path(tmp, "report-functions.R")
  )
  jobs <- with(
    fixture,
    make_plot_jobs(specs, curves, points, x_limits, y_limits, settings, labels)
  )
  bytes_old <- sum(vapply(
    seq_len(nrow(fixture$specs)),
    function(i) {
      length(serialize(
        list(
          fixture$specs[i],
          fixture$curves,
          fixture$points,
          fixture$x_limits,
          fixture$y_limits,
          fixture$settings,
          fixture$labels
        ),
        NULL
      ))
    },
    numeric(1)
  ))
  bytes_new <- sum(vapply(
    seq_len(nrow(jobs)),
    function(i) length(serialize(jobs[i], NULL)),
    numeric(1)
  ))
  stopifnot(nrow(jobs) < nrow(fixture$specs), bytes_new < bytes_old)
  setwd(tmp)
  summaries <- list()
  for (schedule in c("per_view", "batched")) {
    root <- file.path(tmp, schedule)
    dir.create(root)
    input_targets <- c(
      'tar_target(fixture, readRDS("fixture.rds"))',
      'tar_target(specs, fixture$specs)',
      'tar_target(curves, fixture$curves)',
      'tar_target(points, fixture$points)',
      'tar_target(x_limits, fixture$x_limits)',
      'tar_target(y_limits, fixture$y_limits)',
      'tar_target(settings, fixture$settings)',
      'tar_target(labels, fixture$labels)',
      'tar_target(render_settings, make_report_render_settings("exploration", list(width = 6, dpi = 300, background = "white")))',
      paste0('tar_target(output_root, ', deparse(root), ')')
    )
    if (schedule == "per_view") {
      exports <- c(
        'tar_target(rendered, timed_export(write_plot_view(specs, curves, x_limits, y_limits, settings, labels, render_settings, output_root, points, specs$show_points), output_root), pattern = map(specs), format = "file")',
        'tar_target(encoded, unlist(lapply(split(specs, by = c("cohort", "analysis_profile", "predictor")), function(s) write_report_plot_fragment(s, rendered[tools::file_path_sans_ext(basename(rendered)) %in% s$plot_id], render_settings, output_root)), use.names = FALSE), format = "file", retrieval = "worker")'
      )
    } else {
      exports <- c(
        'tar_target(jobs, make_plot_jobs(specs, curves, points, x_limits, y_limits, settings, labels))',
        'tar_target(rendered, timed_export(write_plot_job(jobs, render_settings, output_root), output_root), pattern = map(jobs), format = "file")',
        'tar_target(encoded, write_report_plot_fragment(specs, rendered, render_settings, output_root), pattern = map(rendered), format = "file", retrieval = "worker")'
      )
    }
    script <- paste0(schedule, ".R")
    writeLines(
      c(
        'library(targets); library(data.table); library(crew); library(ggplot2)',
        'tar_source(files = c("output_targets.R", "plot_jobs.R", "report-functions.R"))',
        'timed_export <- function(expr, root) { before <- proc.time(); files <- force(expr); delta <- proc.time() - before; timing <- file.path(root, paste0(targets::tar_name(), ".timing.csv")); fwrite(data.table(worker_cpu = sum(delta[1:2]), elapsed = unname(delta[3])), timing); c(files, timing) }',
        'tar_option_set(packages = c("data.table", "ggplot2"), controller = crew_controller_local(workers = 2), format = "rds", retrieval = "auto", memory = "auto")',
        paste0('list(', paste(c(input_targets, exports), collapse = ',\n'), ')')
      ),
      script
    )
    store <- paste0(schedule, "-store")
    # Measure inside the actual coordinator, not the caller waiting for callr.
    runner <- paste0(schedule, "-runner.R")
    timing_path <- paste0(schedule, "-coordinator.csv")
    writeLines(
      c(
        'library(targets)',
        'before <- proc.time()',
        paste0(
          'tar_make(script = ',
          deparse(script),
          ', store = ',
          deparse(store),
          ', callr_function = NULL, reporter = "silent")'
        ),
        'delta <- proc.time() - before',
        paste0(
          'write.csv(data.frame(elapsed = unname(delta[3]), cpu = sum(delta[1:2])), ',
          deparse(timing_path),
          ', row.names = FALSE)'
        )
      ),
      runner
    )
    status <- system2(
      file.path(R.home("bin"), "Rscript"),
      c("--vanilla", shQuote(runner))
    )
    stopifnot(status == 0L)
    coordinator <- fread(timing_path)
    files <- tar_read(rendered, store = store)
    fragments <- tar_read(encoded, store = store)
    timers <- rbindlist(lapply(files[endsWith(files, ".timing.csv")], fread))
    stopifnot(
      length(fragments) == nrow(jobs),
      sum(endsWith(files, ".png")) == nrow(fixture$specs),
      !any(endsWith(files, ".pdf"))
    )
    summaries[[schedule]] <- data.table(
      schedule = schedule,
      jobs = nrow(timers),
      elapsed_s = coordinator$elapsed,
      coordinator_cpu_s = coordinator$cpu,
      rendering_worker_cpu_s = sum(timers$worker_cpu),
      longest_job_s = max(timers$elapsed),
      estimated_input_mib = (if (schedule == "per_view") {
        bytes_old
      } else {
        bytes_new
      }) /
        1024^2
    )
    # Validate actual dynamic file-vector handoff: one fragment per job and one
    # object per plot, without accessing any production store or artifact.
    records <- unlist(
      lapply(fragments, readLines, warn = FALSE),
      use.names = FALSE
    )
    ids <- vapply(
      records,
      function(line) jsonlite::fromJSON(line)$plot_id,
      character(1)
    )
    stopifnot(setequal(ids, fixture$specs$plot_id), !anyDuplicated(ids))
  }
  original <- list.files(
    file.path(tmp, "per_view", "report-assets", "exploration", "plots"),
    full.names = TRUE
  )
  batched <- list.files(
    file.path(tmp, "batched", "report-assets", "exploration", "plots"),
    full.names = TRUE
  )
  stopifnot(
    identical(basename(original), basename(batched)),
    identical(unname(tools::md5sum(original)), unname(tools::md5sum(batched)))
  )
  print(rbindlist(summaries))
  cat(
    "PASS: synthetic schedules produce byte-identical PNGs and complete parallel fragments; timings are synthetic, not study performance\n"
  )
})
