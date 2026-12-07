# Entry script for the real run (_targets.yaml): options, then the stages in
# running order. run-synthetic.R and run-real.R differ only in their input
# targets and in reading .env.
library(targets)
library(tarchetypes)
# Stage files build spec tables while they are sourced, before any worker runs.
library(data.table)

# Machine-specific input paths (see .env.sample). Agents never have this file.
readRenviron(".env")

# The pipeline runs targets in parallel; keep each target single-threaded.
Sys.setenv(
  R_DATATABLE_NUM_THREADS = 1,
  OMP_NUM_THREADS = 1,
  MKL_NUM_THREADS = 1,
  OPENBLAS_NUM_THREADS = 1
)

tar_option_set(
  packages = c(
    "data.table",
    "rms",
    "marginaleffects",
    "ggplot2",
    "sandwich",
    "lmtest",
    "workbench"
  ),
  # All but one core.
  controller = crew::crew_controller_local(
    workers = max(1L, parallelly::availableCores() - 1L)
  ),
  format = "qs"
)

# Functions only: R/ by stage, pipeline/ target lists, synthetic/ generation.
tar_source(c("R", "pipeline", "synthetic/project.R"))

list(
  real_input_targets,
  load_targets,
  prepare_targets,
  model_targets,
  result_targets,
  plot_targets,
  report_targets
)
