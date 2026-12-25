# A water column of 25 degrees C to 30 m, cooling by 0.2 degrees C per m to
# 19 degrees C at 60 m, and 19 degrees C below. Worked by hand for 2 m bins
# and records spaced evenly in each, so each bin's median is its middle's:
# the mixed layer (a change of 0.5 from 25 at 10 m) ends at 32.5 m, and the
# steepest change, 0.2 per m, is first between the bins at 31 and 33 m.
water <- function(z) ifelse(z <= 30, 25, ifelse(z <= 60, 25 - 0.2 * (z - 30), 19))

# One day's records at the given depths, repeated three times
day_records <- function(date, depths, temp = water) {
  depths <- rep(depths, 3)
  data.frame(
    date = as.POSIXct(paste(date, "00:00:00"), tz = "UTC") + seq_along(depths) * 60,
    depth = depths,
    date_only = as.Date(date),
    temp = temp(depths)
  )
}
evenly <- function(from, to) seq(from + 0.25, to - 0.25, by = 0.5)

test_that("thermal_structure() measures a profile worked by hand", {
  archive <- day_records("2024-01-01", evenly(0, 100))
  th <- thermal_structure(archive, "t")
  d <- th$daily
  expect_equal(nrow(d), 1)
  expect_equal(d$thermal_ref_temp, 25)
  expect_equal(d$thermal_mld, 32.5)
  expect_equal(d$thermal_thermocline_depth, 32)
  expect_equal(d$thermal_gradient_max, 0.2)
  expect_equal(d$thermal_deep_temp, 19)
  expect_equal(c(d$thermal_shallowest, d$thermal_deepest, d$thermal_largest_gap), c(1, 99, 0))
  expect_equal(d$thermal_mean_temp, mean(archive$temp))

  # The profile: the median of each 2 m bin, at its middle
  p <- th$profiles
  expect_equal(p$depth, seq(1, 99, by = 2))
  expect_equal(p$temp, water(p$depth))
  expect_equal(unique(p$records), 12)
  expect_equal(th$settings$max_gap, 10)
})

test_that("the mixed layer and thermocline need the depths they lie in", {
  archive <- rbind(
    day_records("2024-01-01", evenly(0, 20)), # stays in the mixed layer
    day_records("2024-01-02", c(evenly(0, 14), evenly(80, 100))), # passes through it too fast
    day_records("2024-01-03", evenly(10, 100)), # starts at the reference depth
    day_records("2024-01-04", evenly(20, 100)) # starts deeper
  )
  d <- thermal_structure(archive, "t")$daily
  expect_equal(d$thermal_ref_temp, c(25, 25, 25, NA))
  expect_equal(d$thermal_mld, c(NA, NA, 32.5, NA))
  expect_equal(d$thermal_thermocline_depth, c(NA, NA, 32, 32))
  expect_equal(d$thermal_gradient_max, c(0, 0, 0.2, 0.2))
  expect_equal(d$thermal_largest_gap, c(0, 81 - 13 - 2, 0, 0))

  # A larger max_gap interpolates across the gap
  wide <- thermal_structure(archive, "t", max_gap = 100)$daily
  expect_equal(wide$thermal_mld[2], 13 + (0.5 / 6) * 68)
  expect_equal(wide$thermal_thermocline_depth[2], 47)
})

test_that("colder water over warmer is a mixed layer too", {
  archive <- day_records("2024-01-01", evenly(0, 100), temp = function(z) 44 - water(z))
  d <- thermal_structure(archive, "t")$daily
  expect_equal(d$thermal_ref_temp, 19)
  expect_equal(d$thermal_mld, 32.5)
  expect_equal(d$thermal_deep_temp, 25)
})

test_that("filled records and sparse bins are left out", {
  archive <- day_records("2024-01-01", evenly(0, 100))
  archive$filled <- FALSE
  archive$long_gap <- FALSE
  extra <- archive[1:20, ]
  extra$temp <- 40
  extra$filled <- TRUE
  th <- thermal_structure(rbind(archive, extra), "t")
  expect_equal(th$daily$thermal_mld, 32.5)
  expect_equal(max(th$profiles$temp), 25)

  # Bins with fewer records than min_records aren't in the profile
  th <- thermal_structure(archive, "t", min_records = 13)
  expect_equal(nrow(th$profiles), 0)
  expect_true(is.na(th$daily$thermal_mld))
  expect_equal(th$daily$thermal_mean_temp, mean(archive$temp))
})

test_that("thermal_structure() checks its arguments", {
  archive <- day_records("2024-01-01", evenly(0, 100))
  expect_error(thermal_structure(archive[, c("date", "depth", "date_only")], "t"), "no temperature data")
  expect_error(thermal_structure(archive, 1), "tag_ID must be")
  expect_error(thermal_structure(archive, "t", bin_width = 0), "bin_width must be")
  expect_error(thermal_structure(archive, "t", min_records = 1.5), "min_records must be")
  expect_error(thermal_structure(archive, "t", reference_depth = -1), "reference_depth must be")
  expect_error(thermal_structure(archive, "t", delta_t = 0), "delta_t must be")
  expect_error(thermal_structure(archive, "t", min_gradient = -1), "min_gradient must be")
  expect_error(thermal_structure(archive, "t", max_gap = 1), "max_gap must be")
  expect_error(thermal_structure(archive, "t", output = TRUE), "output_folder must be provided")
})

test_that("windows each get a profile, in the order of the archive", {
  day <- day_records("2024-01-01", evenly(0, 100))
  night <- day_records("2024-01-01", evenly(0, 20))
  archive <- rbind(transform(day, window = "day"), transform(night, window = "night"))
  attr(archive, "day_coverage") <- data.frame(
    date = as.Date(c("2024-01-01", "2024-01-01", "2024-01-02")), window = c("night", "day", "night"),
    coverage = c(100, 100, 0), kept = c(TRUE, TRUE, FALSE)
  )
  th <- thermal_structure(archive, "t")
  expect_equal(th$daily$window, c("night", "day"))
  expect_equal(th$daily$thermal_mld, c(NA, 32.5))
  expect_true(all(c("window", "depth", "temp") %in% names(th$profiles)))
  expect_s3_class(plot_thermal_structure(th), "ggplot")
})

test_that("thermal_structure() saves its files, and plots", {
  folder <- file.path(tempdir(), "thermal_output")
  unlink(folder, recursive = TRUE)
  archive <- rbind(day_records("2024-01-01", evenly(0, 100)), day_records("2024-01-02", evenly(0, 20)))
  messages <- capture_messages(th <- thermal_structure(archive, "t", output = TRUE, output_folder = folder, verbose = TRUE))
  expect_match(messages[1], "Temperature profiles for 2 of 2 days; mixed layer depth found for 1 and a thermocline for 1.", fixed = TRUE)
  expect_match(messages[2], "Median mixed layer depth 32.5 m", fixed = TRUE)
  saved <- read_thermal(folder, "t")
  expect_equal(saved$daily$thermal_mld, th$daily$thermal_mld)
  expect_equal(nrow(saved$profiles), nrow(th$profiles))
  expect_equal(saved$settings[c("days", "profiles", "mld", "thermocline")], list(days = 2L, profiles = 2L, mld = 1L, thermocline = 1L))
  expect_null(read_thermal(folder, "other"))

  expect_s3_class(plot_thermal_structure(th), "ggplot")
  results <- data.frame(tag_ID = "t", date_only = as.Date(c("2024-01-01", "2024-01-02")), cluster = c(2, 1))
  p <- plot_thermal_structure(th, results = results)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_error(plot_thermal_structure(list(a = 1)), "thermal must be")
  two <- th
  two$daily$tag_ID[2] <- "u"
  expect_error(plot_thermal_structure(two), "for one tag")
  unlink(folder, recursive = TRUE)
})

test_that("the water column is in the results table, methods text, report and R script", {
  skip_on_cran()
  project <- file.path(tempdir(), "thermal_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  archive <- readRDS(file.path(project, "data", "archive_days.rds"))
  archive$temp <- 18 + 3.5 * (1 - tanh((archive$depth - 40) / 8))
  thermal_structure(archive, "data", min_gradient = 0.1, output = TRUE, output_folder = project)
  stats <- file.path(project, "data", "3_Stats")
  expect_true(all(file.exists(file.path(stats, c("thermal_profiles.csv", "thermal_stats.csv", "thermal_settings.rds")))))

  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))
  kmeans_data <- readRDS(file.path(project, "data", "5_k-means", "combined_stats.rds"))
  table <- results_table(kmeans_result, kmeans_data, data_folder = project)
  expect_true(all(c("thermal_mean_temp", "thermal_mld", "thermal_thermocline_depth", "thermal_largest_gap") %in% names(table)))
  daily <- utils::read.csv(file.path(stats, "thermal_stats.csv"))
  expect_equal(table$thermal_mld, daily$thermal_mld[match(format(table$date_only), daily$date_only)])
  expect_false("thermal_mld" %in% names(results_table(kmeans_result, kmeans_data)))

  text <- methods_text(project, "data")
  expect_match(text, "a temperature profile of the water column was made for each day", fixed = TRUE)
  expect_match(text, "if at least 0.1 ", fixed = TRUE)
  expect_match(text, "The water column was described, not clustered.", fixed = TRUE)
  expect_match(text, "Mixed layer depth over the global ocean", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "Water temperature in each cluster", fixed = TRUE)
  expect_match(report, "Mixed layer depth (m)", fixed = TRUE)
  expect_match(report, "The water column of tag data", fixed = TRUE)
  profiles <- regmatches(report, regexpr("<h2>Cluster profiles</h2>.*?</table>", report))
  expect_no_match(profiles, "thermal_", fixed = TRUE)

  script <- r_script(project, "data")
  expect_match(script, "thermal <- thermal_structure(", fixed = TRUE)
  expect_match(script, "min_gradient = 0.1,", fixed = TRUE)
  expect_no_match(script, "bin_width = ", fixed = TRUE)
  expect_match(script, "plot_thermal_structure(thermal)", fixed = TRUE)

  # Without it, nothing about the water column
  unlink(file.path(stats, c("thermal_profiles.csv", "thermal_stats.csv", "thermal_settings.rds")))
  expect_no_match(methods_text(project, "data"), "water column", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability"), "Water temperature in each cluster", fixed = TRUE)
  expect_no_match(r_script(project, "data"), "thermal_structure", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
