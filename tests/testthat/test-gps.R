gps_file <- function(rows) {
  file <- tempfile(fileext = ".csv")
  writeLines(c("Date,Latitude,Longitude", rows), file)
  file
}

test_that("read_gps() reads one position per day", {
  gps <- read_gps(system.file("extdata", "data", "GPS.csv", package = "FishDiveR"))
  expect_equal(names(gps), c("date", "lat", "lon", "filled"))
  expect_equal(nrow(gps), 11)
  expect_false(any(gps$filled))
  expect_equal(nrow(attr(gps, "gaps")), 0)
})

test_that("read_gps() stops with more than one position a day", {
  file <- gps_file(c("2000-01-01,10,20", "2000-01-01,10.1,20.1", "2000-01-02,10,20"))
  expect_error(read_gps(file), "more than one position for 1 date\\(s\\), e.g. 2000-01-01")
  unlink(file)
})

test_that("read_gps() converts longitudes from 0 to 360", {
  file <- gps_file(c("2000-01-01,10,200", "2000-01-02,10,359.5", "2000-01-03,10,10"))
  expect_equal(read_gps(file)$lon, c(-160, -0.5, 10))
  unlink(file)
  file <- gps_file(c("2000-01-01,10,400"))
  expect_error(read_gps(file), "Longitudes must be")
  unlink(file)
  file <- gps_file(c("2000-01-01,95,10"))
  expect_error(read_gps(file), "Latitudes must be")
  unlink(file)
})

test_that("read_gps() fills gaps of up to 7 days along a great circle at the same speed", {
  # Along the equator, 1 degree a day is 111 km, or 1.29 m/s
  rows <- c("2000-01-01,0,0", "2000-01-02,0,1", "2000-01-05,0,4", "2000-01-06,,", "2000-01-07,0,6")
  file <- gps_file(rows)
  expect_error(read_gps(file), "no position for 3 day\\(s\\).*set fill_gps = TRUE")
  expect_warning(gps <- read_gps(file, fill = TRUE), "Average speed needed: 2000-01-03 to 2000-01-04 \\(2 days\\): 333.6 km at 1.29 m/s")
  expect_equal(gps$date, as.Date("2000-01-01") + 0:6)
  expect_equal(gps$lon, 0:6, tolerance = 1e-9)
  expect_equal(gps$lat, rep(0, 7), tolerance = 1e-9)
  expect_equal(gps$filled, c(FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_equal(nrow(attr(gps, "gaps")), 2)
  unlink(file)

  # Faster than 2 m/s
  file <- gps_file(c("2000-01-01,0,0", "2000-01-03,0,4"))
  expect_warning(expect_warning(read_gps(file, fill = TRUE), "Average speed"), "above 2 m/s")
  unlink(file)

  # Across the date line, the shorter way
  file <- gps_file(c("2000-01-01,0,179", "2000-01-03,0,-179"))
  gps <- suppressWarnings(read_gps(file, fill = TRUE))
  expect_equal(abs(gps$lon[2]), 180, tolerance = 1e-9)
  unlink(file)

  # Longer gaps can't be filled
  file <- gps_file(c("2000-01-01,0,0", "2000-01-10,0,1"))
  expect_error(read_gps(file, fill = TRUE), "longer than 7 days")
  unlink(file)
})

test_that("create_depth_stats() fills GPS gaps when asked, and uses the surface threshold", {
  archive_days <- readRDS(system.file("extdata", "data", "archive_days.rds", package = "FishDiveR"))
  gps <- read.csv(system.file("extdata", "data", "GPS.csv", package = "FishDiveR"))
  file <- tempfile(fileext = ".csv")
  write.csv(gps[-c(4, 5), ], file, row.names = FALSE)
  expect_error(create_depth_stats(archive_days, "data", diel = TRUE, GPS = file), "fill_gps = TRUE")
  expect_warning(
    filled <- create_depth_stats(archive_days, "data", diel = TRUE, GPS = file, fill_gps = TRUE),
    "Filled 2 missing GPS day"
  )
  # The example positions don't move, so filling gives the same times
  full <- create_depth_stats(archive_days, "data", diel = TRUE, GPS = system.file("extdata", "data", "GPS.csv", package = "FishDiveR"))
  expect_equal(filled, full, ignore_attr = TRUE)
  unlink(file)

  shallow <- create_depth_stats(archive_days, "data", surface_threshold = 2)
  default <- create_depth_stats(archive_days, "data")
  expect_true(all(shallow$surface_proportion <= default$surface_proportion))
  expect_false(isTRUE(all.equal(shallow$surface_proportion, default$surface_proportion)))
  expect_error(create_depth_stats(archive_days, "data", surface_threshold = -1), "surface_threshold must be")
})
