# Tests run from tests/testthat. Load the project's functions the way the
# pipeline does: R/ holds functions only, so sourcing it defines no targets.
# Data-free: nothing here reads .env, study inputs, the real store or outputs.
library(data.table)
library(targets)
library(rms)
library(marginaleffects)
library(sandwich)
library(lmtest)
library(ggplot2)
library(workbench)

root <- normalizePath("../..")
for (file in list.files(
  file.path(root, "R"),
  pattern = "[.]R$",
  full.names = TRUE
)) {
  source(file)
}
source(file.path(root, "synthetic", "project.R"))
dictionary <- read_dictionary(file.path(root, "synthetic", "dictionary.csv"))
blocks <- fread(file.path(root, "synthetic", "blocks.csv"))

# Entry-script options other than the target lists, for definition checks.
entry_option <- function(name) {
  entry <- parse(file = file.path(root, "run-synthetic.R"))
  option_call <- Filter(
    function(expr) {
      is.call(expr) && identical(expr[[1]], as.name("tar_option_set"))
    },
    as.list(entry)
  )[[1]]
  option_call[[name]]
}

# Every condition must be TRUE (the stopifnot style these tests were written
# in), reported one expectation per condition with the failing expression.
expect_all <- function(...) {
  conditions <- as.list(substitute(list(...)))[-1]
  environment <- parent.frame()
  for (condition in conditions) {
    value <- eval(condition, environment)
    testthat::expect(
      isTRUE(all(value)) && length(value) > 0L,
      paste("Not all TRUE:", paste(deparse(condition), collapse = " "))
    )
  }
  invisible(TRUE)
}
