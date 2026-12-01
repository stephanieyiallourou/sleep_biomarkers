# Data-free shell regression: only four explicit static source files are copied.
# Quarto runs in a fresh temporary directory, never in the study repository.
local({
  tmp <- tempfile("quarto-shell-")
  dir.create(tmp)
  old <- getwd()
  on.exit({
    setwd(old)
    unlink(tmp, recursive = TRUE)
  })
  for (file in c("results.qmd", "report.css", "controls.html", "report-common.js", "report.js")) {
    file.copy(file.path("report", file), file.path(tmp, file))
  }
  setwd(tmp)
  quarto::quarto_render("results.qmd", quiet = FALSE)
  html <- paste(readLines("results.html", warn = FALSE), collapse = "\n")
  stopifnot(
    grepl("<!-- REPORT_PAYLOAD -->", html, fixed = TRUE),
    !grepl('<script[^>]+src="(https?:|report\\.js)', html),
    !grepl('<link[^>]+href="(https?:|report\\.css)', html)
  )
  cat("PASS: self-contained, data-free Quarto shell\n")
})
