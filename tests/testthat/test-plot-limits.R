# Data-free: invented plot tables and explicitly selected source helpers only.
# wrap_axis_label() is the workbench's; this checks the labels this project uses.
test_that("long y-axis labels wrap and short ones are untouched", {
  expect_identical(wrap_axis_label("N3%"), "N3%")
  expect_identical(
    wrap_axis_label("Mean WM Free Water (volume fraction)"),
    "Mean WM Free Water\n(volume fraction)"
  )
  expect_true(all(
    nchar(strsplit(
      wrap_axis_label("Mean BBB Water Exchange rate (min^-1)"),
      "\n"
    )[[1]]) <=
      22
  ))
})

test_that("view-specific Y axes fit their own curves, bands and points, and batched components match", {
  fixture <- make_synthetic_plot_inputs(predictors = "sleep_a")
  spec <- fixture$specs[
    analysis_profile == "ahi_sensitivity" &
      cohort == "model_specific" &
      inference_type == "standard" &
      selection == "p" &
      plot_view == "isolated" &
      show_points == FALSE
  ]
  curves <- copy(fixture$curves)
  curves[, `:=`(estimate = 0, conf_low = -1, conf_high = 1)]
  curves[curve_role == "reference", `:=`(conf_low = -3, conf_high = 3)]
  curves[inference_type == "hc3", `:=`(conf_low = -7, conf_high = 7)]
  curves[cohort == "paired", `:=`(conf_low = -100, conf_high = 100)]
  curves[outcome == "c", `:=`(conf_low = -200, conf_high = 200)]
  points <- copy(fixture$points)
  points[, y := 0]
  extra <- points[
    analysis_profile == spec$analysis_profile &
      cohort == spec$cohort &
      outcome == "p"
  ][rep(1L, 4L)]
  extra[, `:=`(x = c(-1, 1, -3, 3), y = c(-5, 5, -1000, 1000))]
  points <- rbind(points, extra)
  before <- lapply(list(curves, points, spec), copy)
  build <- function(selected = spec, scatter = FALSE) {
    build_report_plot(
      selected,
      curves,
      fixture$x_limits,
      fixture$settings,
      fixture$labels,
      points,
      show_points = scatter
    )
  }
  check <- function(plot, expected) {
    expect_all(isTRUE(all.equal(plot$coordinates$limits$y, expected)))
    expect_all(identical(plot$coordinates$limits$x, c(-2, 2)))
  }
  check(build(), c(-1.08, 1.08))
  check(build(scatter = TRUE), c(-5.4, 5.4))
  overlay <- copy(spec)
  overlay[, plot_view := "overlay"]
  check(build(overlay), c(-3.24, 3.24))
  hc3 <- copy(spec)
  hc3[, inference_type := "hc3"]
  check(build(hc3), c(-7.56, 7.56))
  expect_all(isTRUE(all.equal(
    before,
    list(curves, points, spec),
    check.attributes = FALSE
  )))
  # Constant bands retain a small nonzero buffer.
  constant <- data.table(x = c(-1, 1), conf_low = 0, conf_high = 0)
  limits <- make_y_limits(constant, fixture$x_limits)
  expect_all(identical(limits$y_min, -.04), identical(limits$y_max, .04))
  # Batched components use exactly the same limits as the single-view path.
  selected <- fixture$specs[
    analysis_profile == spec$analysis_profile & cohort == spec$cohort
  ]
  jobs <- make_plot_jobs(
    selected,
    curves,
    points,
    fixture$x_limits,
    fixture$settings,
    fixture$labels
  )
  components <- build_job_components(jobs[1])
  check(components[["standard__isolated__FALSE__p"]], c(-1.08, 1.08))
  check(components[["standard__isolated__TRUE__p"]], c(-5.4, 5.4))
})
