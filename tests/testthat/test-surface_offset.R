# A record that reaches the surface every hour or so, with depths read 'drift'
# metres too deep
surfacing_file <- function(drift = function(n) seq(0.5, 2.5, length.out = n), days = 10) {
  set.seed(1)
  t <- seq(as.POSIXct("2000-01-01", tz = "UTC"), by = 60, length.out = 60 * 24 * days)
  true <- pmax(0, 50 * sin(seq_along(t) / 40)) + abs(stats::rnorm(length(t), 0, 0.2))
  file <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(
    Time = format(t, "%Y-%m-%d %H:%M:%S"),
    Depth = round(true + drift(length(t)), 2)
  ), file, row.names = FALSE)
  list(file = file, true = true)
}

import_surfacing <- function(file, ...) {
  import_tag_data(
    "s", "2000-01-01 00:00:00", "2000-01-10 23:59:00", file,
    time_zone = "UTC", ...
  )
}

test_that("surface_drift() checks its settings", {
  expect_s3_class(surface_drift(), "FishDiveR_surface_drift")
  expect_equal(unclass(surface_drift()), list(hours = 24, bounds = c(-5, 2), quantile = 0.02))
  expect_error(surface_drift(hours = 0), "hours must be")
  expect_error(surface_drift(bounds = c(2, -5)), "bounds must be")
  expect_error(surface_drift(quantile = 0.8), "quantile must be")
  expect_output(print(surface_drift()), "24 h windows: the 2nd percentile of each window's depths, where between -5 and 2 m")
})

test_that("surface_offset settings are checked and described", {
  expect_equal(surface_offset_setting(NULL), 0)
  expect_equal(surface_offset_setting(1.5), 1.5)
  expect_equal(surface_offset_setting(surface_drift(12)), list(type = "drift", hours = 12, bounds = c(-5, 2), quantile = 0.02))
  expect_equal(surface_offset_setting(list(type = "drift", hours = 12, bounds = c(-5, 2), quantile = 0.02)), surface_offset_setting(surface_drift(12)))
  expect_error(surface_offset_setting("drift"), "surface_offset must be")
  expect_error(surface_offset_setting(c(1, 2)), "surface_offset must be")
  expect_equal(describe_surface_offset(0), "none")
  expect_equal(describe_surface_offset(-0.8), "-0.8 m")
  expect_equal(ordinal_percent(0.01), "1st percentile")
  expect_equal(ordinal_percent(0.5), "median")
  expect_equal(ordinal_percent(0.11), "11th percentile")
})

test_that("a fixed surface offset is subtracted from every depth", {
  data <- surfacing_file(drift = function(n) rep(1.5, n))
  plain <- import_surfacing(data$file)
  fixed <- import_surfacing(data$file, surface_offset = 1.5)
  deep <- plain$depth > 2
  expect_equal(fixed$depth[deep], plain$depth[deep] - 1.5)
  expect_true(all(fixed$depth >= 0))
  check <- attr(fixed, "depth_check")
  expect_equal(check$surface_offset$setting, 1.5)
  # Depths then above the surface are set to 0 without a warning to correct them
  expect_no_warning(more <- import_surfacing(data$file, surface_offset = 2))
  expect_gt(attr(more, "depth_check")$percent_above, 1)
  expect_true(all(more$depth >= 0))
  unlink(data$file)
})

test_that("surface_drift() follows a drifting offset", {
  data <- surfacing_file()
  expect_message(
    corrected <- import_surfacing(data$file, surface_offset = surface_drift(), verbose = TRUE),
    "Surface offset: found in 8 of 9 24 h windows"
  )
  report <- attr(corrected, "depth_check")$surface_offset
  expect_equal(report$found, 8)
  expect_equal(report$total, 9)
  # The drift is 0.5 m at the start and 2.5 m at the end; the last window's
  # reading is above the default bounds, so it keeps the one before
  expect_equal(report$windows$found, c(rep(TRUE, 8), FALSE))
  expect_equal(report$windows$reading[1], 0.59, tolerance = 0.05)
  expect_equal(report$windows$offset[9], report$windows$offset[8])
  true <- data$true[seq_len(nrow(corrected))]
  expect_lt(stats::median(abs(corrected$depth - true)), 0.05)
  # Wider bounds take in the last window
  wider <- import_surfacing(data$file, surface_offset = surface_drift(bounds = c(-5, 3)))
  expect_equal(attr(wider, "depth_check")$surface_offset$found, 9)
  unlink(data$file)
})

test_that("surface_drift() leaves depths as they are where the animal doesn't reach the surface", {
  data <- surfacing_file(drift = function(n) rep(20, n))
  plain <- import_surfacing(data$file)
  expect_warning(
    deep <- import_surfacing(data$file, surface_offset = surface_drift()),
    "The surface offset couldn't be estimated"
  )
  expect_equal(deep$depth, plain$depth)
  expect_equal(attr(deep, "depth_check")$surface_offset$found, 0)
  unlink(data$file)

  # Found in few windows
  data <- surfacing_file(drift = function(n) c(rep(0.5, n / 5), rep(20, n - n / 5)))
  expect_warning(import_surfacing(data$file, surface_offset = surface_drift()), "found in only 2 of 9")
  unlink(data$file)
})

test_that("the surface offset is saved, and given in the methods text and R script", {
  data <- surfacing_file()
  project <- file.path(tempdir(), "surface_offset_project")
  unlink(project, recursive = TRUE)
  import_surfacing(data$file, surface_offset = surface_drift(), output = TRUE, output_folder = project)
  settings <- readRDS(file.path(project, "s", "import_settings.rds"))
  expect_equal(settings$surface_offset, list(type = "drift", hours = 24, bounds = c(-5, 2), quantile = 0.02))
  expect_equal(settings$depth_check$surface_offset$found, 8)

  text <- surface_offset_methods(list(s = settings))
  expect_match(text, "zero-offset correction; Luque and Fried 2011", fixed = TRUE)
  expect_match(text, "the surface reading of the depths was taken in 24 h windows as the 2nd percentile", fixed = TRUE)
  expect_match(text, "found in 8 of 9 windows", fixed = TRUE)
  expect_equal(
    as.character(surface_offset_methods(list(a = list(surface_offset = 1.5), b = list(surface_offset = 0)))),
    "A fixed surface offset of 1.5 m (zero-offset correction) was subtracted from the depths of tag a."
  )
  expect_equal(as.character(surface_offset_methods(list(a = list(), b = list(surface_offset = 0)))), "")

  expect_equal(
    unclass(surface_offset_code(settings$surface_offset)),
    "surface_drift(hours = 24, bounds = c(-5, 2), quantile = 0.02)"
  )
  expect_equal(surface_offset_code(1.5), 1.5)
  expect_null(surface_offset_code(0))
  expect_null(surface_offset_code(NULL))
  unlink(c(project, data$file), recursive = TRUE)
})

test_that("the app's surface offset settings are read and checked", {
  expect_equal(app_surface_offset("none"), 0)
  expect_equal(app_surface_offset(NULL), 0)
  expect_equal(app_surface_offset("fixed", 1.2), 1.2)
  expect_identical(app_surface_offset("fixed", NA), NA)
  expect_equal(app_surface_offset("drift", 0, 12, -3, 1), list(type = "drift", hours = 12, bounds = c(-3, 1), quantile = 0.02))
  expect_identical(app_surface_offset("drift", 0, 24, 2, -5), NA)

  data <- surfacing_file()
  project <- file.path(tempdir(), "surface_offset_app")
  unlink(project, recursive = TRUE)
  import_surfacing(data$file, surface_offset = surface_drift(), output = TRUE, output_folder = project)
  drift <- app_surface_offset("drift", 0, 24, -5, 2)
  expect_length(changed_gap_settings("s", project, 5, 70, surface_offset = drift), 0)
  expect_equal(changed_gap_settings("s", project, 5, 70), "surface offset")
  expect_equal(changed_gap_settings("s", project, 5, 70, surface_offset = app_surface_offset("drift", 0, 12, -5, 2)), "surface offset")

  lines <- gap_summary_lines(archive_summary(file.path(project, "s", "archive_days.rds")))
  expect_match(lines, "Surface offset: found in 8 of 9 24 h windows", all = FALSE, fixed = TRUE)
  expect_match(lines, "2000-01-09 00:00 to 2000-01-10 00:00: 2.19 m", all = FALSE, fixed = TRUE)
  unlink(c(project, data$file), recursive = TRUE)
})
