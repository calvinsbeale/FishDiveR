archive_file <- function() system.file("extdata", "data/data-Archive.csv", package = "FishDiveR")

import <- function(archive = archive_file(), ...) {
  import_tag_data(
    tag_ID = "data", tag_deploy_UTC = "2000-01-01 00:00:00", tag_release_UTC = "2000-01-11 23:59:00",
    archive = archive, date_time_col = 1, depth_col = 2, time_zone = "UTC", ...
  )
}

test_that("lines of text before the column names are skipped", {
  expected <- import()
  lines <- readLines(archive_file())
  for (preamble in list(
    c("Tag: 12345", "Software: TagTalk v2", ""),
    c("Serial,123", "Firmware,4.5")
  )) {
    file <- tempfile(fileext = ".csv")
    writeLines(c(preamble, lines), file)
    expect_equal(find_header_skip(file, depth_col = 2), length(preamble))
    expect_equal(import(file)$depth, expected$depth)
    expect_equal(import(file, skip = length(preamble))$depth, expected$depth)
    unlink(file)
  }
  expect_equal(find_header_skip(archive_file(), depth_col = 2), 0)
  expect_error(import(skip = -1), "skip must be")
})

test_that("event lines without a depth after the column names are not taken as text", {
  # As written by Wildlife Computers tags
  data <- c(
    "Time,Depth,Temp,Events",
    "08:29:00 07-May-2023,,,System configuration record",
    "08:29:00 07-May-2023,,,Zero depth offset value: 0",
    sprintf("08:30:%02d 07-May-2023,%d,27,", 0:59, 1:60)
  )
  file <- tempfile(fileext = ".csv")
  writeLines(data, file)
  expect_equal(find_header_skip(file, depth_col = 2), 0)
  writeLines(c("Serial,123", "Firmware,4.5", data), file)
  expect_equal(find_header_skip(file, depth_col = 2), 2)
  unlink(file)
})

test_that("depths recorded as negative numbers are reversed, and depths above the surface reported", {
  expected <- import()
  lines <- readLines(archive_file())
  values <- strsplit(lines[-1], ",")
  depth <- as.numeric(vapply(values, `[`, "", 2))
  times <- vapply(values, `[`, "", 1)

  # Negative numbers below the surface
  file <- tempfile(fileext = ".csv")
  writeLines(c(lines[1], paste0(times, ",", -depth)), file)
  expect_warning(negative <- import(file), "Most depths are below 0")
  expect_equal(negative$depth, expected$depth)
  expect_equal(attr(negative, "depth_check")$sign, "negative")
  expect_no_warning(forced <- import(file, depth_sign = "negative"))
  expect_equal(forced$depth, expected$depth)

  # A few small negative depths are set to 0 without a warning
  drift <- depth
  drift[c(10, 20, 30)] <- -0.5
  writeLines(c(lines[1], paste0(times, ",", drift)), file)
  expect_no_warning(small <- import(file))
  check <- attr(small, "depth_check")
  expect_equal(check$above_surface, 3)
  expect_equal(check$shallowest, -0.5)
  expect_equal(nrow(check$days), 1)
  expect_equal(min(small$depth), 0)

  # Larger ones give a warning of sensor drift
  drift[100] <- -12
  writeLines(c(lines[1], paste0(times, ",", drift)), file)
  expect_warning(import(file), "sensor drifting")
  unlink(file)
  expect_error(import(depth_sign = "down"), "depth_sign must be")
})

test_that("days can run from noon to noon, and in local solar time", {
  skip_on_cran()
  noon <- import(day_start = 12)
  # The first noon after deployment to the last noon before release
  expect_equal(format(min(noon$date), "%Y-%m-%d %H:%M", tz = "UTC"), "2000-01-01 12:00")
  expect_equal(format(max(noon$date), "%Y-%m-%d %H:%M", tz = "UTC"), "2000-01-11 11:59")
  expect_equal(length(unique(noon$date_only)), 10)
  expect_true(all(table(noon$date_only) == 1440))
  expect_equal(get_day_definition(noon)$day_start, 12)
  # Each noon-to-noon day is labelled with the date it starts on
  first <- noon[noon$date_only == as.Date("2000-01-01"), ]
  expect_equal(format(range(first$date), "%d %H:%M", tz = "UTC"), c("01 12:00", "02 11:59"))

  # Later steps use the same days
  wave <- create_wavelet(noon, "data", plot_wavelet = FALSE)
  stats <- create_wavelet_stats(wave, "data")
  expect_equal(stats$date_only, sort(unique(noon$date_only)))
  depth_stats <- create_depth_stats(noon, "data")
  expect_equal(depth_stats$date_only, sort(unique(noon$date_only)))

  # Local solar time at 90 degrees east: days start about 6 hours before UTC
  # midnight
  solar <- import(solar_longitude = 90)
  first_start <- min(solar$date)
  expect_equal(format(first_start, "%Y-%m-%d", tz = "UTC"), "2000-01-01")
  expect_lt(abs(as.numeric(difftime(first_start, as.POSIXct("2000-01-01 18:00", tz = "UTC"), units = "mins"))), 15)
  expect_match(describe_days(get_day_definition(solar)), "local solar time at longitude 90")

  expect_error(import(day_start = 25), "day_start must be")
  expect_error(import(solar_longitude = "no such file.csv"), "solar_longitude must be")
})

test_that("day boundaries follow clock changes, and solar days cross the date line", {
  bounds <- day_bounds(
    as.POSIXct("2020-03-27 10:00", tz = "UTC"), as.POSIXct("2020-03-31 10:00", tz = "UTC"),
    "Europe/London", day_definition(12)
  )
  expect_equal(format(bounds$start, "%H:%M"), rep("12:00", 6))
  expect_equal(as.numeric(diff(bounds$start), units = "hours"), c(24, 24, 23, 24, 24))

  # Crossing the date line eastwards, solar days stay about 24 hours long
  solar <- day_definition(0, data.frame(date = as.Date(c("2020-03-26", "2020-03-30")), lon = c(170, -170)))
  bounds <- day_bounds(as.POSIXct("2020-03-27 00:00", tz = "UTC"), as.POSIXct("2020-03-29 23:00", tz = "UTC"), "UTC", solar)
  hours <- as.numeric(diff(bounds$start), units = "hours")
  expect_true(all(hours > 23.5 & hours < 24))
  expect_equal(anyDuplicated(bounds$date), 0)
})

test_that("solar noon matches the suncalc package", {
  skip_if_not_installed("suncalc")
  skip_on_cran()
  dates <- as.Date(c("2000-06-21", "2000-12-21", "2024-03-01"))
  for (lon in c(-120, 0, 139.7)) {
    ref <- suncalc::getSunlightTimes(date = dates, lat = 10, lon = lon, keep = "solarNoon", tz = "UTC")$solarNoon
    expect_lt(max(abs(solar_noon(dates, lon) - as.numeric(ref))), 2)
  }
})
