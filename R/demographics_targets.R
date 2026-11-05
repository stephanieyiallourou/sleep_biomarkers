summarise_demographics <- function(data, cohort, variables) {
  rbindlist(lapply(seq_len(nrow(variables)), function(i) {
    spec <- variables[i]
    values <- data[[spec$variable]]
    available <- sum(!is.na(values))
    missing <- sum(is.na(values))
    common <- data.table(
      cohort = cohort,
      cohort_n = nrow(data),
      section = spec$section,
      variable = spec$variable,
      label = spec$label,
      available = available,
      missing = missing
    )
    if (spec$type == "continuous") {
      x <- values[!is.na(values)]
      quartiles <- if (length(x)) {
        quantile(x, c(.25, .5, .75))
      } else {
        rep(NA_real_, 3)
      }
      return(cbind(
        common,
        data.table(
          level = NA_character_,
          n = NA_integer_,
          percent = NA_real_,
          mean = if (length(x)) mean(x) else NA_real_,
          sd = sd(x),
          q1 = quartiles[[1]],
          median = quartiles[[2]],
          q3 = quartiles[[3]]
        )
      ))
    }
    levels <- if (is.factor(values)) {
      levels(values)
    } else {
      sort(unique(as.character(values[!is.na(values)])))
    }
    if (!length(levels)) {
      levels <- "No observed values"
    }
    counts <- vapply(
      levels,
      function(level) sum(as.character(values) == level, na.rm = TRUE),
      integer(1)
    )
    cbind(
      common[rep(1L, length(levels))],
      data.table(
        level = levels,
        n = counts,
        percent = if (available) 100 * counts / available else NA_real_,
        mean = NA_real_,
        sd = NA_real_,
        q1 = NA_real_,
        median = NA_real_,
        q3 = NA_real_
      )
    )
  }))
}

make_demographic_tables <- function(data, common_data, pairs, variables) {
  cohorts <- list(
    "Overall analysis population" = data,
    "Common complete-case cohort" = common_data
  )
  for (i in seq_len(nrow(pairs))) {
    columns <- c(pairs$plasma[[i]], pairs$csf[[i]])
    cohorts[[paste(
      "Paired",
      pairs$biomarker[[i]]
    )]] <- data[complete.cases(data[, ..columns])]
  }
  rbindlist(lapply(names(cohorts), function(name) {
    summarise_demographics(cohorts[[name]], name, variables)
  }))
}

demographics_targets <- list(
  tar_target(
    demographic_spec,
    data.table(
      variable = c(
        "age",
        "sex",
        "bmi",
        "APOE_e4_carrier",
        "diabetes_meds",
        "depression_meds",
        "hypertensive_meds",
        "psg_tst",
        "psg_se",
        "psg_n1_per",
        "psg_n2_per",
        "psg_n3_per",
        "psg_rem_per",
        "psg_waso",
        "psg_ahi_total_all"
      ),
      label = c(
        "Age",
        "Sex",
        "BMI",
        "APOE ε4 carrier",
        "Diabetes medication",
        "Depression medication",
        "Hypertension medication",
        "Total sleep time",
        "Sleep efficiency",
        "N1 (%)",
        "N2 (%)",
        "N3 (%)",
        "REM (%)",
        "Wake after sleep onset",
        "AHI"
      ),
      section = c(rep("Demographic", 3), rep("Clinical", 4), rep("Sleep", 8)),
      type = c(
        "continuous",
        "categorical",
        "continuous",
        rep("categorical", 4),
        rep("continuous", 8)
      )
    )
  ),
  tar_target(
    demographic_tables,
    make_demographic_tables(
      shared_analysis_data,
      standard_complete_case_data,
      biomarker_pairs,
      demographic_spec
    )
  )
)
