constant_targets <- list(
  tar_target(remove_cases, c(34, 119, 98, 222)),
  tar_target(
    sleep_predictors,
    c(
      "psg_tst",
      "psg_se",
      "psg_n1_per",
      "psg_n2_per",
      "psg_n3_per",
      "psg_rem_per",
      "psg_waso"
    )
  ),
  tar_target(
    outcomes,
    c(
      "log_ptau217_mean_conc_plasma",
      "gfap_mean_conc_plasma",
      "nfl_mean_conc_plasma",
      "log_ptau217_mean_conc_csf",
      "nfl_mean_conc_csf",
      "gfap_mean_conc_csf"
    )
  ),
  tar_target(
    plasma_outcomes,
    c(
      "log_ptau217_mean_conc_plasma",
      "gfap_mean_conc_plasma",
      "nfl_mean_conc_plasma"
    )
  ),
  tar_target(
    csf_outcomes,
    c(
      "log_ptau217_mean_conc_csf",
      "nfl_mean_conc_csf",
      "gfap_mean_conc_csf"
    )
  ),
  tar_target(
    covars,
    c(
      "age",
      "sex",
      "bmi",
      "batch",
      "medhx_diabetes_new",
      "depression_meds",
      "hypertensive_meds",
      "APOE_e4e4_carrier"
    )
  ),
  tar_target(
    var_labels,
    c(
      log_ptau217_mean_conc_plasma = "pTau-217 (pg/mL)",
      gfap_mean_conc_plasma = "GFAP (pg/mL)",
      nfl_mean_conc_plasma = "NfL (pg/mL)",
      log_ptau217_mean_conc_csf = "CSF pTau-217",
      nfl_mean_conc_csf = "CSF NfL",
      gfap_mean_conc_csf = "CSF GFAP",
      psg_tst = "Total Sleep Time (min)",
      psg_se = "Sleep Efficiency (%)",
      psg_n1_per = "N1%",
      psg_n2_per = "N2%",
      psg_n3_per = "N3%",
      psg_rem_per = "REM%",
      psg_waso = "Wake After Sleep Onset (min)"
    )
  ),
  tar_target(
    y_limits,
    list(
      log_ptau217_mean_conc_plasma = c(-1.8, 0.25),
      gfap_mean_conc_plasma = c(25, 135),
      nfl_mean_conc_plasma = c(10, 30),
      log_ptau217_mean_conc_csf = c(1, 3.5),
      gfap_mean_conc_csf = c(8000, 25000),
      nfl_mean_conc_csf = c(500, 2500)
    )
  )
)
