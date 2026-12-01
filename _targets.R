library(targets)
library(crew)
library(dotenv)

# TAR_PROJECT=synthetic (see _targets.yaml) runs on invented inputs from
# synthetic/generate.R, with its own store and outputs, and never loads .env.
if (Sys.getenv("TAR_PROJECT") == "synthetic") {
  root_dir <- "synthetic/data"
  biomarker_file_path <- "synthetic/data/biomarker_batches.csv"
  config_dir <- "synthetic/data/config"
  output_root <- "synthetic/outputs"
} else {
  # These variables are ones that could be different on different machines
  # So we store them in the .env file which is NOT tracked by git and load them
  load_dot_env()
  root_dir <- Sys.getenv("SLEEP_BIOMARKER_DIR")
  biomarker_file_path <- Sys.getenv("SLEEP_BIOMARKER_BATCH_FILE")
  config_dir <- "config"
  output_root <- Sys.getenv("OUTPUT_DIR", unset = "outputs")
}
# Use all but one CPU core to run the analysis
ncpus <- parallelly::availableCores() - 1

# The targets pipeline runs in parallel, so we need to ensure that nothing
# inside the pipeline runs in parallel
Sys.setenv(
  R_DATATABLE_NUM_THREADS = 1,
  OMP_NUM_THREADS = 1,
  MKL_NUM_THREADS = 1,
  OPENBLAS_NUM_THREADS = 1
)

#These packages will be available in every target
tar_option_set(
  packages = c(
    "data.table",
    "rms",
    "marginaleffects",
    "ggplot2",
    "ggpubr",
    "cowplot",
    "sandwich",
    "lmtest"
  ),
  controller = crew_controller_local(workers = ncpus),
  format = "qs"
)

# This loads all the scripts under the R/ folder
tar_source()

# This is the whole pipeline, each of these sub lists come from R/
list(
  constant_targets,
  data_targets,
  analysis_targets,
  output_targets,
  demographics_targets,
  report_targets,
  exploration_targets

  # , interaction_targets
)
