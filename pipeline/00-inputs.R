# Stage 0: input files. Each entry script includes one of these two lists; they
# define the same target names, so the load stage never knows which run it is in.

# Invented inputs, generated from the dictionary (synthetic/project.R).
synthetic_input_targets <- list(
  tar_target(output_root, file.path("outputs", "synthetic")),
  tar_target(dictionary_file, "synthetic/dictionary.csv", format = "file"),
  tar_target(blocks_file, "synthetic/blocks.csv", format = "file"),
  tar_target(dictionary, read_dictionary(dictionary_file)),
  tar_target(
    synthetic_tables,
    generate_synthetic_tables(
      dictionary,
      fread(blocks_file),
      synthetic_effects()
    )
  ),
  tar_target(
    main_file,
    write_table(synthetic_tables$main, "synthetic/data/example1.csv"),
    format = "file"
  ),
  tar_target(
    batch_file,
    write_table(
      synthetic_tables$batch,
      "synthetic/data/biomarker_batches.csv"
    ),
    format = "file"
  ),
  tar_target(
    variable_exclusion_file,
    write_table(
      make_variable_exclusions(),
      "synthetic/data/config/variable_exclusions.csv"
    ),
    format = "file"
  )
)

# Real inputs: machine-specific paths come from .env (see .env.sample), read by
# run-real.R. The always cue re-reads them, so pointing .env at a new file
# reruns what depends on it. OUTPUT_DIR optionally moves the output root.
real_input_targets <- list(
  tar_target(
    output_root,
    Sys.getenv("OUTPUT_DIR", unset = file.path("outputs", "real")),
    cue = tar_cue("always")
  ),
  tar_target(dictionary_file, "synthetic/dictionary.csv", format = "file"),
  tar_target(dictionary, read_dictionary(dictionary_file)),
  tar_target(
    main_file,
    file.path(Sys.getenv("SLEEP_BIOMARKER_DIR"), "example1.csv"),
    format = "file",
    cue = tar_cue("always")
  ),
  tar_target(
    batch_file,
    Sys.getenv("SLEEP_BIOMARKER_BATCH_FILE"),
    format = "file",
    cue = tar_cue("always")
  ),
  tar_target(
    variable_exclusion_file,
    "config/variable_exclusions.csv",
    format = "file"
  )
)
