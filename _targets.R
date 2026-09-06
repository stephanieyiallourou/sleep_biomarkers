library(targets)
library(crew)
library(dotenv)
library(parallelly)

load_dot_env()

root_dir <- Sys.getenv("SLEEP_BIOMARKER_DIR")
biomarker_file_path <- Sys.getenv("SLEEP_BIOMARKER_BATCH_FILE")
ncpus <- availableCores() - 1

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
    "ggpubr",
    "sandwich",
    "lmtest"
  ),
  controller = crew_controller_local(workers = ncpus),
  format = "qs"
)

tar_source()

list(
  constant_targets,
  data_targets,
  analysis_targets,
  output_targets
  # , interaction_targets
  # , exploration_targets
)
