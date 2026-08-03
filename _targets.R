library(targets)
library(crew)
library(dotenv)

dotenv::load_dot_env()

root_dir <- Sys.getenv("SLEEP_BIOMARKER_DIR")
biomarker_file_path <- Sys.getenv("SLEEP_BIOMARKER_BATCH_FILE")
ncpus <- as.numeric(Sys.getenv("NCPUS"))

Sys.setenv(
  R_DATATABLE_NUM_THREADS = 1,
  OMP_NUM_THREADS = 1,
  MKL_NUM_THREADS = 1,
  OPENBLAS_NUM_THREADS = 1
)

tar_option_set(
  packages = c(
    "broom",
    "data.table",
    "dplyr",
    "ggplot2",
    "ggpubr",
    "marginaleffects",
    "readr",
    "rms",
    "tidyr"
  ),
  controller = crew_controller_local(workers = ncpus),
  format = "qs",
  seed = 20260803
)

source("constant_targets.R")
source("data_targets.R")
source("analysis_targets.R")
source("output_targets.R")

list(
  constant_targets,
  data_targets,
  analysis_targets,
  output_targets
)
