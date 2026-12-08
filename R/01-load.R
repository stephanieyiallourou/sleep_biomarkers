read_model_outcome_spec <- function(path) {
  specifications <- fread(path, colClasses = "character", na.strings = NULL)
  specifications[, `:=`(
    analysis_profile = trimws(analysis_profile),
    outcome = trimws(outcome)
  )]
  specifications[,
    extra_covariates := lapply(seq_len(.N), function(index) {
      cell <- trimws(extra_covariates[[index]])
      if (cell == "") {
        return(character())
      }
      if (grepl("(^|;)\\s*(;|$)", cell)) {
        stop(
          "Empty covariate in extra_covariates at CSV row ",
          index + 1L,
          ": separate column names with semicolons or leave the whole cell blank.",
          call. = FALSE
        )
      }
      trimws(strsplit(cell, ";", fixed = TRUE)[[1]])
    })
  ]
  specifications[]
}

read_variable_exclusion_spec <- function(path) {
  exclusions <- fread(path, colClasses = "character", na.strings = NULL)
  exclusions[, variable := trimws(variable)]
  exclusions[,
    excluded_subject_ids := lapply(seq_len(.N), function(index) {
      cell <- trimws(excluded_subject_ids[[index]])
      if (cell == "") {
        return(numeric())
      }

      if (!grepl("^[0-9]+(\\s*;\\s*[0-9]+)*$", cell)) {
        stop(
          "Invalid excluded_subject_ids for ",
          variable[[index]],
          " at CSV row ",
          index + 1L,
          ": use semicolon-separated whole-number IDs or leave the cell blank.",
          call. = FALSE
        )
      }
      ids <- as.numeric(trimws(strsplit(cell, ";", fixed = TRUE)[[1]]))
      if (any(!is.finite(ids))) {
        stop(
          "Subject ID out of numeric range for ",
          variable[[index]],
          call. = FALSE
        )
      }
      ids
    })
  ]
  exclusions[]
}

# The exclusions file may list measurements the pipeline never reads, such as
# other columns of the full input. Excluding a column the pipeline does not
# load has no effect on any result, so those rows are dropped here, against the
# dictionary, rather than creating empty columns downstream.
drop_unread_exclusions <- function(exclusions, dictionary) {
  exclusions[variable %in% dictionary[file == "main", column]]
}
