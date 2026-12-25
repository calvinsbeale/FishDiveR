test_that("moon_phase() matches known new, quarter and full moons", {
  # New moon of the total solar eclipse of 8 April 2024 at 18:21 UTC, first
  # quarter on 15 April at 19:13, full moon (a penumbral lunar eclipse) on
  # 25 March at 07:00 and last quarter on 1 May at 11:27
  times <- as.POSIXct(c("2024-04-08 18:21", "2024-04-15 19:13", "2024-03-25 07:00", "2024-05-01 11:27"), tz = "UTC")
  moon <- moon_phase(times)
  expect_named(moon, c("time", "illumination", "phase", "phase_name"))
  expect_lt(moon$illumination[1], 0.01)
  expect_equal(moon$illumination[2], 0.5, tolerance = 0.03)
  expect_gt(moon$illumination[3], 0.99)
  expect_equal(moon$illumination[4], 0.5, tolerance = 0.03)
  expect_true(min(moon$phase[1], 1 - moon$phase[1]) < 0.01)
  expect_equal(moon$phase[2:4], c(0.25, 0.5, 0.75), tolerance = 0.01)
  expect_equal(moon$phase_name, c("new moon", "first quarter", "full moon", "last quarter"))

  # Dates are taken at noon UTC
  by_date <- moon_phase(as.Date("2024-03-25"))
  expect_equal(by_date$illumination, moon_phase(as.POSIXct("2024-03-25 12:00", tz = "UTC"))$illumination)
  expect_true(all(by_date$phase >= 0 & by_date$phase < 1))
  expect_error(moon_phase("2024-03-25"), "POSIXct")
})

test_that("the sun's height at sunrise and sunset is that of sunlight_times()", {
  # sunlight_times() takes the sun's declination at noon, so sunrise and
  # sunset are each a minute or so out, in opposite directions
  st <- sunlight_times(as.Date(c("2024-06-01", "2024-12-01")), c(50, -30), c(-4, 150))
  set <- sun_altitude(as.numeric(st$sunset), c(50, -30), c(-4, 150))
  rise <- sun_altitude(as.numeric(st$sunrise), c(50, -30), c(-4, 150))
  expect_true(all(abs(c(set, rise) + 0.833) < 0.3))
  expect_equal((set + rise) / 2, c(-0.833, -0.833), tolerance = 0.03)
})

# An archive of 10-minute records over a month, from 20 March 2024
moon_archive <- function(days = 30, window = FALSE) {
  date <- as.POSIXct("2024-03-20", tz = "UTC") + seq(0, days * 86400 - 600, by = 600)
  archive <- data.frame(date = date, depth = 10, date_only = as.Date(date))
  if (window) archive$window <- ifelse(as.numeric(format(date, "%H")) < 12, "00:00", "12:00")
  attr(archive, "interval_s") <- 600
  archive
}

test_that("moon_by_day() gives the moon on each day, and the moon up at night from positions", {
  archive <- moon_archive()
  moon <- moon_by_day(archive)
  expect_equal(nrow(moon), 30)
  expect_named(moon, c("date_only", "moon_illumination", "moon_phase", "moon_phase_name"))
  # The middle of each day, noon UTC
  expect_equal(moon$moon_illumination, moon_phase(moon$date_only)$illumination)

  gps <- data.frame(date = as.Date("2024-03-20") + 0:29, lat = 0, lon = 0)
  moon <- moon_by_day(archive, GPS = gps)
  expect_true("moon_up_night_pct" %in% names(moon))
  expect_true(all(moon$moon_up_night_pct >= 0 & moon$moon_up_night_pct <= 100))
  # The full moon is up all night, the new moon hardly at all
  expect_gt(moon$moon_up_night_pct[moon$date_only == as.Date("2024-03-25")], 85)
  expect_lt(moon$moon_up_night_pct[moon$date_only == as.Date("2024-04-08")], 15)
  # Over a month at the equator, the moon is up about half the night
  expect_equal(mean(moon$moon_up_night_pct), 50, tolerance = 0.15)

  # A day without a position has no value
  moon <- moon_by_day(archive[archive$date_only <= as.Date("2024-03-22"), ], GPS = gps[1:2, ])
  expect_true(is.na(moon$moon_up_night_pct[3]))
  expect_false(anyNA(moon$moon_up_night_pct[1:2]))

  # Days of midnight sun have no night
  summer <- data.frame(date = as.POSIXct("2024-06-20", tz = "UTC") + seq(0, 86400 - 600, by = 600), depth = 10)
  summer$date_only <- as.Date(summer$date)
  attr(summer, "interval_s") <- 600
  expect_true(is.na(moon_by_day(summer, GPS = data.frame(date = as.Date("2024-06-20"), lat = 80, lon = 0))$moon_up_night_pct))
})

test_that("moon_by_day() gives a row for each window, at its middle", {
  moon <- moon_by_day(moon_archive(days = 2, window = TRUE))
  expect_equal(nrow(moon), 4)
  expect_equal(moon$window, c("00:00", "12:00", "00:00", "12:00"))
  middle <- as.POSIXct("2024-03-20 06:00", tz = "UTC")
  expect_equal(moon$moon_illumination[1], moon_phase(middle)$illumination)
  expect_error(moon_by_day(data.frame(x = 1)), "archive")
})

test_that("the moon is in the results table, methods text, report and script", {
  skip_on_cran()
  project <- file.path(tempdir(), "moon_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  gps <- c(data = system.file("extdata", "data", "GPS.csv", package = "FishDiveR"))
  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))
  kmeans_data <- readRDS(file.path(project, "data", "5_k-means", "combined_stats.rds"))

  table <- results_table(kmeans_result, kmeans_data, data_folder = project)
  expect_true(all(c("moon_illumination", "moon_phase", "moon_phase_name") %in% names(table)))
  expect_false("moon_up_night_pct" %in% names(table))
  expect_false(anyNA(table$moon_illumination))
  expect_true(all(table$moon_phase_name %in% moon_phase_names))
  with_gps <- results_table(kmeans_result, kmeans_data, data_folder = project, GPS = gps)
  expect_true("moon_up_night_pct" %in% names(with_gps))
  expect_false(anyNA(with_gps$moon_up_night_pct))
  expect_false("moon_phase" %in% names(results_table(kmeans_result, kmeans_data, data_folder = project, moon = FALSE)))
  expect_false("moon_phase" %in% names(results_table(kmeans_result, kmeans_data)))
  expect_error(results_table(kmeans_result, kmeans_data, data_folder = project, moon = NA), "moon must be")

  expect_s3_class(plot_cluster_moon(with_gps), "ggplot")
  expect_error(plot_cluster_moon(table[1:3]), "with the moon")

  text <- methods_text(project, "data")
  expect_match(text, "The moon's illumination (the fraction of its disc lit) and phase at the middle of each day", fixed = TRUE)
  expect_match(text, "Agafonkin, V. SunCalc.", fixed = TRUE)
  expect_no_match(text, "moon was above the horizon", fixed = TRUE)
  expect_match(methods_text(project, "data", GPS = gps), "when the moon was above the horizon", fixed = TRUE)
  expect_no_match(methods_text(project, "data", moon = FALSE), "moon", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability", GPS = gps)
  expect_match(report, "The moon in each cluster", fixed = TRUE)
  expect_match(report, "Mean night with the moon up (%)", fixed = TRUE)
  expect_no_match(report, "<td>moon_illumination</td>", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability", moon = FALSE), "The moon in each cluster", fixed = TRUE)

  script <- r_script(project, "data", GPS = gps)
  expect_match(script, "gps_files <- c(data = ", fixed = TRUE)
  expect_match(script, "GPS = gps_files", fixed = TRUE)
  expect_match(script, "plot_cluster_moon(results)", fixed = TRUE)
  no_moon <- r_script(project, "data", moon = FALSE)
  expect_match(no_moon, "moon = FALSE", fixed = TRUE)
  expect_no_match(no_moon, "plot_cluster_moon", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
