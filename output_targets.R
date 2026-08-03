save_analysis_plot <- function(analysis, directory, suffix) {
  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(
    directory,
    paste0(analysis$predictor, "_", analysis$outcome, suffix)
  )
  ggplot2::ggsave(
    filename = path,
    plot = analysis$plot,
    width = 6,
    height = 4,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  path
}

write_results <- function(analyses, path) {
  results <- dplyr::bind_rows(lapply(analyses, `[[`, "result"))
  utils::write.csv(results, path, row.names = FALSE)
  path
}

find_analysis_plot <- function(analyses, predictor, outcome) {
  matches <- vapply(
    analyses,
    function(x) identical(x$predictor, predictor) && identical(x$outcome, outcome),
    logical(1)
  )
  analyses[[which(matches)[[1L]]]]$plot
}

make_biomarker_panel <- function(analyses, sleep_predictors, outcomes) {
  rows <- lapply(sleep_predictors, function(predictor) {
    ggpubr::ggarrange(
      plotlist = lapply(
        outcomes,
        function(outcome) find_analysis_plot(analyses, predictor, outcome)
      ),
      ncol = length(outcomes)
    )
  })
  ggpubr::ggarrange(
    plotlist = rows,
    ncol = 1,
    labels = sleep_predictors
  )
}

save_biomarker_panel <- function(panel, path) {
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  ggplot2::ggsave(
    filename = path,
    plot = panel,
    device = "tiff",
    width = 8,
    height = 14,
    units = "in",
    dpi = 300,
    compression = "lzw",
    bg = "white"
  )
  path
}

save_histogram_page <- function(data, variables, path, cols = 4L) {
  numeric_vars <- variables[
    vapply(data[, variables, drop = FALSE], is.numeric, logical(1))
  ]
  rows <- ceiling(length(numeric_vars) / cols)
  grDevices::png(
    path,
    width = 12,
    height = 4 * rows,
    units = "in",
    res = 300
  )
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::par(mfrow = c(rows, cols), mar = c(2, 2, 3, 1))
  for (var in numeric_vars) {
    graphics::hist(
      data[[var]],
      main = var,
      xlab = "",
      ylab = "",
      col = "steelblue",
      border = "white",
      breaks = 30,
      cex.main = 0.8
    )
  }
  path
}

output_targets <- list(
  tar_target(main_plot_dir, file.path("Sleep_Main_Effect_Plots")),
  tar_target(
    interaction_plot_dir,
    file.path("Sleep_BP_Interaction_Plots")
  ),
  tar_target(
    main_effect_plot_file,
    save_analysis_plot(main_effect_analysis, main_plot_dir, "_main_effect.tiff"),
    pattern = map(main_effect_analysis),
    format = "file"
  ),
  tar_target(
    main_effect_results_file,
    write_results(
      main_effect_analysis,
      file.path("Sleep_Biomarker_Main_Effects.csv")
    ),
    format = "file"
  ),
  tar_target(
    ptau_panel,
    make_biomarker_panel(
      main_effect_analysis,
      sleep_predictors,
      c("log_ptau217_mean_conc_plasma", "log_ptau217_mean_conc_csf")
    )
  ),
  tar_target(
    ptau_panel_file,
    save_biomarker_panel(
      ptau_panel,
      file.path(main_plot_dir, "pTau217_plasma_CSF.tiff")
    ),
    format = "file"
  ),
  tar_target(
    gfap_panel,
    make_biomarker_panel(
      main_effect_analysis,
      sleep_predictors,
      c("gfap_mean_conc_plasma", "gfap_mean_conc_csf")
    )
  ),
  tar_target(
    gfap_panel_file,
    save_biomarker_panel(
      gfap_panel,
      file.path(main_plot_dir, "GFAP_plasma_CSF.tiff")
    ),
    format = "file"
  ),
  tar_target(
    nfl_panel,
    make_biomarker_panel(
      main_effect_analysis,
      sleep_predictors,
      c("nfl_mean_conc_plasma", "nfl_mean_conc_csf")
    )
  ),
  tar_target(
    nfl_panel_file,
    save_biomarker_panel(
      nfl_panel,
      file.path(main_plot_dir, "NfL_plasma_CSF.tiff")
    ),
    format = "file"
  ),
  tar_target(
    interaction_plot_file,
    save_analysis_plot(
      interaction_analysis,
      interaction_plot_dir,
      "_BP_interaction.tiff"
    ),
    pattern = map(interaction_analysis),
    format = "file"
  ),
  tar_target(
    interaction_results_file,
    write_results(
      interaction_analysis,
      file.path("Sleep_BP_dipping_Interactions.csv")
    ),
    format = "file"
  ),
  tar_target(
    all_histogram_file,
    save_histogram_page(
      analysis_data,
      unique(c(sleep_predictors, outcomes, covars)),
      file.path("histograms_all_variables.png")
    ),
    format = "file"
  ),
  tar_target(
    plasma_histogram_file,
    save_histogram_page(
      plasma_complete_data,
      unique(c(sleep_predictors, plasma_outcomes, covars)),
      file.path("histograms_plasma_one_page.png")
    ),
    format = "file"
  ),
  tar_target(
    csf_histogram_file,
    save_histogram_page(
      csf_complete_data,
      unique(c(sleep_predictors, csf_outcomes, covars)),
      file.path("histograms_csf_one_page.png")
    ),
    format = "file"
  )
)
