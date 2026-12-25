# A Wildlife Computers Series file: the layout of the Data Portal's
# '-Series.csv' files, with records every 5 minutes
write_series <- function(file, days = 3, ids = "15P1019", drop = integer(), repeat_row = NULL, shuffle = FALSE, extra = FALSE) {
  times <- as.POSIXct("2024-01-01", tz = "UTC") + seq(0, days * 86400 - 300, by = 300)
  depth <- round(50 + 40 * sin(2 * pi * as.numeric(times) / 86400), 1)
  rows <- data.frame(
    DeployID = rep_len(ids, length(times)), Ptt = 104659, DepthSensor = "", Source = "Transmission", Instr = "MiniPAT",
    Day = paste(format(times, "%d"), month.abb[as.integer(format(times, "%m"))], format(times, "%Y"), sep = "-"), Time = format(times, "%H:%M:%S"), LocationQuality = "", Latitude = "", Longitude = "",
    Depth = depth, DRange = ifelse(depth > 60, 7.25, 3.5), Temperature = round(25 - depth / 10, 1), TRange = 0.25
  )
  if (extra) rows$Activity <- rows$ARange <- ""
  if (length(drop) > 0) rows <- rows[-drop, ]
  if (!is.null(repeat_row)) rows <- rbind(rows, rows[repeat_row, ])
  if (shuffle) rows <- rows[c(nrow(rows):1), ]
  utils::write.csv(rows, file, row.names = FALSE, quote = FALSE, na = "")
  invisible(rows)
}

test_that("read_psat_series() reads a Series file by its column names", {
  file <- tempfile(fileext = ".csv")
  rows <- write_series(file, drop = 10:12, repeat_row = 5, shuffle = TRUE, extra = TRUE)
  messages <- capture_messages(s <- read_psat_series(file, verbose = TRUE))
  expect_equal(names(s), c("date", "depth", "temp", "depth_range", "temp_range", "source"))
  expect_equal(nrow(s), 3 * 288 - 3)
  expect_false(is.unsorted(s$date))
  expect_equal(attr(s$date, "tzone"), "UTC")
  expect_equal(s$date[1], as.POSIXct("2024-01-01 00:00:00", tz = "UTC"))
  expect_equal(s$depth[1:3], c(50, 50.9, 51.7))
  expect_equal(s$temp, 25 - s$depth / 10, tolerance = 0.06)
  expect_equal(unique(s$depth_range), c(3.5, 7.25))
  expect_equal(attr(s, "tag"), "15P1019")
  expect_equal(attr(s, "instrument"), "MiniPAT")
  expect_match(messages[1], "Series file of tag 15P1019: 861 records from 2024-01-01 00:00 to 2024-01-03 23:55 UTC, every 5 min (100% ", fixed = TRUE)
  expect_match(messages[2], "within +/- 3.5 m (median), up to +/- 7.25 m", fixed = TRUE)
  expect_match(messages[3], "1 records at the same time as another were left out.", fixed = TRUE)
})

test_that("read_psat_series() checks its file", {
  file <- tempfile(fileext = ".csv")
  write_series(file, ids = c("A", "B"))
  expect_error(read_psat_series(file), "file has 2 tags (DeployID A and B)", fixed = TRUE)
  expect_error(read_psat_series(tempfile()), "must be the path")
  other <- system.file("extdata", "data/data-Archive.csv", package = "FishDiveR")
  expect_error(read_psat_series(other), "isn't a Wildlife Computers Series file")
  expect_false(is_psat_series(other))
  expect_true(is_psat_series(file))
})

test_that("import_tag_data() imports a Series file, without column numbers", {
  file <- tempfile(fileext = ".csv")
  write_series(file, drop = 100)
  folder <- file.path(tempdir(), "psat_import")
  unlink(folder, recursive = TRUE)
  expect_warning(
    archive <- import_tag_data(
      "psat", "2024-01-01 00:00:00", "2024-01-03 23:55:00", archive = file,
      date_time_col = 99, depth_col = 98, temp_col = 1, time_zone = "UTC", max_fill_mins = 10,
      output = TRUE, output_folder = folder
    ),
    "Filled 1 gap of up to 10 min"
  )
  expect_equal(attr(archive, "interval_s"), 300)
  expect_equal(nrow(archive), 2 * 288)
  expect_equal(sum(archive$filled), 1)
  expect_true("temp" %in% names(archive))
  settings <- readRDS(file.path(folder, "psat", "import_settings.rds"))
  expect_equal(settings$psat$format, "Wildlife Computers Series")
  expect_equal(settings$psat$sources, "Transmission")
  expect_equal(unname(settings$psat$depth_range["max"]), 7.25)

  # Temperatures only with temp_col
  no_temp <- suppressWarnings(import_tag_data("psat", "2024-01-01 00:00:00", "2024-01-03 23:55:00", archive = file, time_zone = "UTC"))
  expect_false("temp" %in% names(no_temp))

  # The methods text and R script describe it
  text <- methods_text(folder, "psat")
  expect_match(text, "The depth and temperature records of tag psat were the time series of a MiniPAT pop-up satellite archival tag (Wildlife Computers) transmitted by satellite, at 5 min intervals.", fixed = TRUE)
  expect_match(text, "as the values were compressed for transmission", fixed = TRUE)
  script <- r_script(folder, "psat")
  expect_match(script, "Wildlife Computers Series file", fixed = TRUE)
  expect_no_match(script, "date_time_col", fixed = TRUE)
  expect_match(archive_date_note(file, 1)$text, "Wildlife Computers Series file", fixed = TRUE)
  unlink(folder, recursive = TRUE)
})

test_that("create_wavelet() warns of a lower period shorter than twice the sampling interval", {
  skip_on_cran()
  file <- tempfile(fileext = ".csv")
  write_series(file)
  archive <- import_tag_data("psat", "2024-01-01 00:00:00", "2024-01-03 23:55:00", archive = file, time_zone = "UTC")
  wavelet <- function(lp) utils::capture.output(create_wavelet(archive, "psat", lower_period_mins = lp, upper_period_hours = 24, plot_wavelet = FALSE))
  expect_warning(wavelet(5), "Choose a lower period of at least 10 minutes")
  expect_no_warning(wavelet(10))
})
