# A week of records every minute: diving, then a warm half day on day 4 (the
# tag eaten by a warm-bodied predator), then floating at the surface from
# midday on day 5 to the end
fate_archive <- function(temp = TRUE) {
  t <- as.POSIXct("2024-01-01", tz = "UTC") + seq(0, 7 * 86400 - 60, 60)
  depth <- 50 + 40 * sin(2 * pi * as.numeric(t) / 7200)
  water <- 22 - depth / 10
  warm <- t >= as.POSIXct("2024-01-04 06:00", tz = "UTC") & t < as.POSIXct("2024-01-04 18:00", tz = "UTC")
  water[warm] <- 26
  floating <- t >= as.POSIXct("2024-01-05 12:00", tz = "UTC")
  depth[floating] <- 0.3 + 0.2 * sin(seq_len(sum(floating)))
  water[floating] <- 22
  archive <- data.frame(date = t, depth = depth, filled = FALSE, long_gap = FALSE)
  if (temp) archive$temp <- water
  archive
}

test_that("check_tag_fate() finds a warm period and a tag floating to the end", {
  fate <- check_tag_fate(fate_archive(), "fate")
  expect_s3_class(fate, "FishDiveR_fate")
  e <- fate$events
  expect_equal(e$type, c("warm", "at the surface"))
  expect_equal(e$start, as.POSIXct(c("2024-01-04 06:00", "2024-01-05 12:00"), tz = "UTC"))
  expect_equal(e$hours, c(12, 60))
  expect_equal(e$to_end, c(FALSE, TRUE))
  expect_equal(e$temp_median[1], 26)
  expect_equal(e$temp_water[1], 21) # 22 - 10 m / 10, at the shallowest
  expect_lt(e$depth_range[2], 0.5)
  # The earliest start after which the record may not be the animal's
  expect_equal(fate$suggested_release, as.POSIXct("2024-01-04 06:00", tz = "UTC"))
  expect_equal(nrow(fate$hourly), 7 * 24)
  expect_equal(sum(fate$hourly$type == "warm", na.rm = TRUE), 12)

  text <- fate_summary(fate)
  expect_match(text[1], "Tag fate: 2 periods to check:", fixed = TRUE)
  expect_match(text[2], "- warm from 2024-01-04 06:00 UTC for 12 h, at 26 ", fixed = TRUE)
  expect_match(text[3], "at the surface from 2024-01-05 12:00 UTC for 2.5 days, at 0.3 m", fixed = TRUE)
  expect_match(text[3], "to the end of the record", fixed = TRUE)
  expect_match(text[4], "set the release time to 2024-01-04 06:00:00 UTC", fixed = TRUE)
  expect_output(print(fate), "2 periods to check")
})

test_that("check_tag_fate() works without temperature, and with other settings", {
  fate <- check_tag_fate(fate_archive(temp = FALSE), "fate")
  expect_equal(fate$events$type, "at the surface")
  expect_false("temp_median" %in% names(fate$events))
  expect_false("temp_median" %in% names(fate$hourly))
  expect_false(fate$settings$temperature)
  expect_match(fate_summary(fate)[3], "set the release time to 2024-01-05 12:00:00 UTC", fixed = TRUE)

  # Longer than the floating period: nothing found
  none <- check_tag_fate(fate_archive(temp = FALSE), "fate", still_hours = 72)
  expect_equal(nrow(none$events), 0)
  expect_true(is.na(none$suggested_release))
  expect_match(fate_summary(none), "no periods at the surface or still at depth for 72 h or more (no temperature", fixed = TRUE)

  # Resting still on the bottom, then diving again
  archive <- fate_archive(temp = FALSE)
  rest <- archive$date >= as.POSIXct("2024-01-02", tz = "UTC") & archive$date < as.POSIXct("2024-01-03 06:00", tz = "UTC")
  archive$depth[rest] <- 120 + 0.5 * sin(seq_len(sum(rest)))
  bottom <- check_tag_fate(archive, "fate")
  expect_equal(bottom$events$type, c("still at depth", "at the surface"))
  expect_equal(bottom$events$hours[1], 30)
  expect_match(fate_summary(bottom), "most likely the animal's own behaviour", fixed = TRUE, all = FALSE)
  # A surface period counts as still at depth when the surface is shallower
  expect_equal(check_tag_fate(archive, "fate", surface_depth = 0)$events$type[2], "still at depth")
})

test_that("check_tag_fate() leaves out filled records and gaps", {
  archive <- fate_archive()
  archive$filled[archive$date >= as.POSIXct("2024-01-04", tz = "UTC") & archive$date < as.POSIXct("2024-01-05", tz = "UTC")] <- TRUE
  fate <- check_tag_fate(archive, "fate")
  expect_equal(fate$events$type, "at the surface")
  expect_equal(nrow(fate$hourly), 6 * 24)
})

test_that("check_tag_fate() checks its arguments and saves its result", {
  expect_error(check_tag_fate(data.frame(x = 1), "fate"), "'date' and 'depth'")
  expect_error(check_tag_fate(fate_archive(), 1), "tag_ID")
  expect_error(check_tag_fate(fate_archive(), "fate", still_range = 0), "still_range")
  expect_error(check_tag_fate(fate_archive(), "fate", surface_depth = -1), "surface_depth")
  expect_error(check_tag_fate(fate_archive(), "fate", output = TRUE), "output_folder")

  folder <- file.path(tempdir(), "fate_output")
  unlink(folder, recursive = TRUE)
  expect_message(check_tag_fate(fate_archive(), "fate", output = TRUE, output_folder = folder, verbose = TRUE), "2 periods to check")
  expect_true(file.exists(file.path(folder, "fate", "tag_fate.rds")))
  written <- utils::read.csv(file.path(folder, "fate", "tag_fate.csv"))
  expect_equal(written$start, c("2024-01-04 06:00:00", "2024-01-05 12:00:00"))
  expect_equal(read_fates(folder, c("fate", "other"))$other, NULL)
  unlink(folder, recursive = TRUE)
})

test_that("plot_tag_fate() plots the hours and the periods found", {
  p <- plot_tag_fate(check_tag_fate(fate_archive(), "fate"))
  expect_s3_class(p, "ggplot")
  expect_silent(ggplot2::ggplot_build(p))
  expect_s3_class(plot_tag_fate(check_tag_fate(fate_archive(temp = FALSE), "fate", still_hours = 72)), "ggplot")
  expect_error(plot_tag_fate(list()), "check_tag_fate")
})

test_that("the methods text and R script describe the fate check", {
  folder <- file.path(tempdir(), "fate_methods")
  unlink(folder, recursive = TRUE)
  check_tag_fate(fate_archive(), "fate", output = TRUE, output_folder = folder)
  text <- methods_text(folder, "fate")
  expect_match(text, "Before analysis, the record was checked", fixed = TRUE, all = FALSE)
  expect_match(text, "Periods found: 1 at the surface and 1 warm (fate).", fixed = TRUE)
  expect_match(text, "Kerstetter, D. W.", fixed = TRUE)
  expect_match(text, "Musyl, M. K.", fixed = TRUE)
  expect_equal(fate_methods(list(a = NULL)), "")

  # Without temperature, warm periods and Kerstetter aren't mentioned
  check_tag_fate(fate_archive(temp = FALSE), "fate", output = TRUE, output_folder = folder)
  text <- methods_text(folder, "fate")
  expect_no_match(text, "Kerstetter", fixed = TRUE)
  expect_no_match(text, "warmer", fixed = TRUE)

  check_tag_fate(fate_archive(), "fate", still_hours = 48, output = TRUE, output_folder = folder)
  script <- r_script(folder, "fate")
  expect_match(script, "fate <- check_tag_fate(", fixed = TRUE)
  expect_match(script, "still_hours = 48", fixed = TRUE)
  expect_no_match(script, "still_range =", fixed = TRUE)
  expect_match(script, "plot_tag_fate(fate)", fixed = TRUE)
  unlink(folder, recursive = TRUE)
})
