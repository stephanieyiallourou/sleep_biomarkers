# Data-free shell regression: only four explicit static source files are copied.
# Quarto runs in a fresh temporary directory, never in the study repository.
test_that("the data-free Quarto shell renders self-contained", {
  tmp <- tempfile("quarto-shell-")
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
  quarto::quarto_render("results.qmd", quiet = FALSE)
  html <- paste(readLines("results.html", warn = FALSE), collapse = "\n")
  expect_all(
    grepl("<!-- REPORT_PAYLOAD -->", html, fixed = TRUE),
    !grepl('<script[^>]+src="(https?:|report\\.js)', html),
    !grepl('<link[^>]+href="(https?:|report\\.css)', html)
  )
  cat("PASS: self-contained, data-free Quarto shell\n")
})
