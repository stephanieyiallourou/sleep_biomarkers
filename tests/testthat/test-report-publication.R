# Reproduce the actual tar_quarto -> publish_report handoff using ONLY a
# copied static shell and an invented empty payload in a fresh temporary store.
# Never source _targets.R or inspect the project's generated report/cache.
test_that("the real tar_quarto file vector publishes one embedded report", {
  tmp <- tempfile("synthetic-publication-")
  dir.create(tmp)
  old <- getwd()
  on.exit({
    setwd(old)
    unlink(tmp, recursive = TRUE)
  })
  for (file in c(
    "results.qmd",
    "report.css",
    "controls.html",
    "report-common.js",
    "report.js"
  )) {
    file.copy(file.path(root, "report", file), file.path(tmp, file))
  }
  setwd(tmp)
  writeLines(
    c(
      "library(targets)",
      "list(tarchetypes::tar_quarto(shell, path = 'results.qmd',",
      "extra_files = c('report.css', 'controls.html', 'report-common.js', 'report.js'), quiet = TRUE))"
    ),
    "synthetic-targets.R"
  )
  tar_make(
    script = "synthetic-targets.R",
    store = "synthetic-store",
    callr_function = NULL,
    reporter = "silent"
  )
  shell_files <- tar_read(shell, store = "synthetic-store")
  expect_all(all(c("results.html", "controls.html") %in% basename(shell_files)))
  writeLines('{"plots":[],"results":[],"label":"</script>"}', "payload.json")
  path <- publish_report(shell_files, "payload.json", "published")
  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_all(
    grepl('id="report-data"', html, fixed = TRUE),
    grepl('"label":"\\u003c/script>"', html, fixed = TRUE),
    !grepl("<!-- REPORT_PAYLOAD -->", html, fixed = TRUE)
  )
  cat("PASS: actual tar_quarto file vector publishes one embedded report\n")
})
