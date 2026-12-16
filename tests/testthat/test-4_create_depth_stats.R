test_that("create_depth_stats() creates a csv file", {
  # Set test to use example dataset
  tag <- "data"

  # Read in example archive_days
  archive_days_file <- system.file("extdata", "data/archive_days.rds", package = "FishDiveR")
  archive_days <- readRDS(archive_days_file)

  # Run the function
  depthStats <- create_depth_stats(
    archive = archive_days,
    tag_ID = tag,
    diel = FALSE,
    sunrise_time = "06:00:00",
    sunset_time = "18:00:00",
    GPS = FALSE,
    sunset_type = NULL,
    output = TRUE,
    output_folder = tempdir(),
    verbose = TRUE
  )

  # Check that waveStats.csv file is created in the save directory
  expected_filepath <- file.path(tempdir(), tag, "3_Stats", paste0(tag, "_depthStats.csv"))
  expect_true(file.exists(expected_filepath))

  # Run the function
  depthStats <- create_depth_stats(
    archive = archive_days,
    tag_ID = tag,
    diel = TRUE,
    sunrise_time = "06:00:00",
    sunset_time = "18:00:00",
    GPS = FALSE,
    sunset_type = NULL,
    output = TRUE,
    output_folder = tempdir(),
    verbose = TRUE
  )

  # Check that waveStats.csv file is created in the save directory
  expected_filepath <- file.path(tempdir(), tag, "3_Stats", paste0(tag, "_depthStats.csv"))
  expect_true(file.exists(expected_filepath))

  GPS_file <- system.file("extdata", "data/GPS.csv", package = "FishDiveR")

  # Run the function
  depthStats <- create_depth_stats(
    archive = archive_days,
    tag_ID = tag,
    diel = TRUE,
    sunrise_time = "06:00:00",
    sunset_time = "18:00:00",
    GPS = GPS_file,
    sunset_type = "civil",
    output = TRUE,
    output_folder = tempdir(),
    verbose = TRUE
  )

  # Check that waveStats.csv file is created in the save directory
  expected_filepath <- file.path(tempdir(), tag, "3_Stats", paste0(tag, "_depthStats.csv"))
  expect_true(file.exists(expected_filepath))
})

test_that("GPS night times use the chosen sunrise and sunset types", {
  archive_days <- readRDS(system.file("extdata", "data", "archive_days.rds", package = "FishDiveR"))
  tz <- attr(archive_days, "time_zone")
  gps_file <- system.file("extdata", "data", "GPS.csv", package = "FishDiveR")
  folder <- file.path(tempdir(), "sun_types")
  unlink(folder, recursive = TRUE)

  # The night times saved with the archive for each day
  night_times <- function(...) {
    create_depth_stats(
      archive_days, tag_ID = "data", diel = TRUE, GPS = gps_file, ..., output = TRUE, output_folder = folder
    )
    saved <- readRDS(file.path(folder, "data", "archive_days.rds"))
    saved <- saved[!duplicated(saved$date_only), ]
    data.frame(date = saved$date_only, sunrise = saved$sunrise, sunset = saved$sunset)
  }
  suncalc_times <- function(dates, keep, lat = -2) {
    sunlight_times(dates, lat = lat, lon = 0, tz = tz, events = keep)[[keep]]
  }

  default <- night_times()
  expect_equal(default$sunrise, suncalc_times(default$date, "sunrise"), ignore_attr = TRUE)
  expect_equal(default$sunset, suncalc_times(default$date, "sunset"), ignore_attr = TRUE)

  morning <- c(civil = "dawn", nautical = "nauticalDawn", astronomical = "nightEnd")
  evening <- c(civil = "dusk", nautical = "nauticalDusk", astronomical = "night")
  for (type in names(morning)) {
    times <- night_times(sunset_type = type)
    expect_equal(times$sunrise, suncalc_times(times$date, morning[[type]]), ignore_attr = TRUE)
    expect_equal(times$sunset, suncalc_times(times$date, evening[[type]]), ignore_attr = TRUE)
  }

  # Night can start and end at different types
  times <- night_times(sunset_type = "civil", sunrise_type = "sunrise")
  expect_equal(times$sunrise, suncalc_times(times$date, "sunrise"), ignore_attr = TRUE)
  expect_equal(times$sunset, suncalc_times(times$date, "dusk"), ignore_attr = TRUE)

  expect_error(night_times(sunset_type = "dusk"), "sunset_type must be one of")
  expect_error(night_times(sunrise_type = "dawn"), "sunrise_type must be one of")

  # At 60 degrees south in January, the sun sets but astronomical night never comes
  south <- file.path(tempdir(), "GPS_south.csv")
  writeLines(c("date,lat,lon", paste0(format(as.Date("2000-01-01") + 0:9), ",-60,0")), south)
  expect_no_error(create_depth_stats(archive_days, tag_ID = "data", diel = TRUE, GPS = south))
  # Those days are all day, with no difference between day and night
  expect_warning(
    polar <- create_depth_stats(archive_days, tag_ID = "data", diel = TRUE, GPS = south, sunset_type = "astronomical"),
    "on 10 day(s), so they are all day (10) or all night (0)",
    fixed = TRUE
  )
  diel_cols <- c("st_mean_diff", "st_sd_diff", "st_range_diff", "st_absVV_diff", "st_dscVV_diff", "st_ascVV_diff", "surf_prop_diff")
  expect_true(all(unlist(polar[, diel_cols, with = FALSE]) == 0))
  # Night starting at astronomical dusk but ending at sunrise: night is from
  # midnight to sunrise
  expect_warning(
    mixed <- create_depth_stats(archive_days, tag_ID = "data", diel = TRUE, GPS = south, sunset_type = "astronomical", sunrise_type = "sunrise"),
    "so night starts or ends at midnight"
  )
  expect_true(all(unlist(mixed[, "st_mean_diff", with = FALSE]) != 0))
  unlink(c(folder, south), recursive = TRUE)
})

test_that("diel statistics keep days spent at the surface, matched by date", {
  archive_days <- readRDS(system.file("extdata", "data", "archive_days.rds", package = "FishDiveR"))
  diel_stats <- function(archive) {
    create_depth_stats(archive, tag_ID = "data", diel = TRUE, sunrise_time = "06:00:00", sunset_time = "18:00:00")
  }
  # Without an output folder, nothing is saved
  expected <- diel_stats(archive_days)
  expect_equal(nrow(expected), 10)

  surface <- archive_days
  surface$depth[surface$date_only == as.Date("2000-01-03")] <- 0
  stats <- diel_stats(surface)
  expect_equal(nrow(stats), 10)
  diel_cols <- c("st_mean_diff", "st_sd_diff", "st_range_diff", "st_absVV_diff", "st_dscVV_diff", "st_ascVV_diff", "surf_prop_diff")
  expect_true(all(unlist(stats[3, diel_cols, with = FALSE]) == 0))
  # The other days keep their own diel statistics. (The first vertical speed
  # of the next day is from the surface day's last record, so changes.)
  depth_cols <- c("st_mean_diff", "st_sd_diff", "st_range_diff", "surf_prop_diff")
  expect_equal(stats[-3, depth_cols, with = FALSE], expected[-3, depth_cols, with = FALSE])
  expect_equal(stats[-(3:4), diel_cols, with = FALSE], expected[-(3:4), diel_cols, with = FALSE])
})

test_that("the archive saved with diel statistics keeps its temperature", {
  folder <- file.path(tempdir(), "depth_stats_temp")
  unlink(folder, recursive = TRUE)
  archive <- readRDS(system.file("extdata", "data/archive_days.rds", package = "FishDiveR"))
  archive$temp <- 20 - archive$depth / 20
  saved <- file.path(folder, "data", "archive_days.rds")
  for (gps in list(FALSE, system.file("extdata", "data/GPS.csv", package = "FishDiveR"))) {
    create_depth_stats(
      archive, tag_ID = "data", diel = TRUE, sunrise_time = "06:00:00", sunset_time = "18:00:00", GPS = gps,
      output = TRUE, output_folder = folder
    )
    expect_equal(readRDS(saved)$temp, archive$temp)
  }
  unlink(folder, recursive = TRUE)
})
