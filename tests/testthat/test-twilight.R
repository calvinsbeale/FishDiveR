# Three days of records every minute: 20 m at night and 100 m in the day,
# descending at 8 m a minute from 05:40 to 05:50 and ascending from 18:10 to
# 18:20. With fixed sunrise 06:00 and sunset 18:00 and 30 minutes of twilight,
# dawn is 05:30 to 06:00 and dusk 18:00 to 18:30. Worked by hand: the change
# across dawn is +80 m, halfway (60 m) at 05:45, 15 minutes before sunrise;
# across dusk -80 m, halfway at 18:15, 15 minutes after sunset. Dawn's mean
# depth is (10 * 20 + 660 + 9 * 100) / 30.
migrator <- function(days = 3) {
  date <- as.POSIXct("2024-03-01 00:00:00", tz = "UTC") + (seq_len(days * 1440) - 1) * 60
  mins <- as.numeric(format(date, "%H")) * 60 + as.numeric(format(date, "%M"))
  depth <- ifelse(mins < 340, 20,
    ifelse(mins <= 350, 20 + 8 * (mins - 340),
      ifelse(mins < 1090, 100,
        ifelse(mins <= 1100, 100 - 8 * (mins - 1090), 20)
      )
    )
  )
  archive <- data.frame(date = date, depth = depth, date_only = as.Date(date))
  attr(archive, "time_zone") <- "UTC"
  attr(archive, "interval_s") <- 60
  archive
}

test_that("twilight_stats() measures dawn and dusk worked by hand", {
  tw <- twilight_stats(migrator(), "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00")
  d <- tw$daily
  expect_equal(nrow(d), 3)
  expect_equal(d$twilight_night_depth, rep(20, 3))
  expect_equal(d$twilight_day_depth, rep(100, 3))
  expect_equal(d$twilight_dawn_depth, rep(1760 / 30, 3))
  expect_equal(d$twilight_dawn_length, rep(30, 3))
  expect_equal(d$twilight_dusk_length, rep(30, 3))
  expect_equal(d$twilight_dawn_change, rep(80, 3))
  expect_equal(d$twilight_dusk_change, rep(-80, 3))
  expect_equal(d$twilight_dawn_time, rep(-15, 3))
  expect_equal(d$twilight_dusk_time, rep(15, 3))
  expect_equal(d$twilight_day_vv, rep(0, 3))
  expect_equal(d$twilight_night_vv, rep(0, 3))
  expect_equal(d$twilight_dawn_vv, mean(c(rep(0, 10), rep(8 / 60, 10), rep(0, 10))) * c(1, 1, 1))
  expect_true(all(c("dawn", "dusk") %in% tw$around$event))
  expect_equal(tw$settings$source, "fixed")
})

test_that("small changes aren't timed, and the timing moves with the change", {
  archive <- migrator(1)
  archive$depth <- ifelse(archive$depth > 20, 20 + (archive$depth - 20) / 16, 20)
  tw <- twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00")
  expect_equal(tw$daily$twilight_dawn_change, 5)
  expect_true(is.na(tw$daily$twilight_dawn_time))
  tw <- twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", min_change = 5)
  expect_equal(tw$daily$twilight_dawn_time, -15)

  # Sunrise 20 minutes later: the same descent is 35 minutes before it
  tw <- twilight_stats(migrator(1), "M1", sunrise_time = "06:20:00", sunset_time = "18:00:00", twilight_minutes = 50)
  expect_equal(tw$daily$twilight_dawn_time, -35)
})

test_that("filled records are left out", {
  archive <- migrator(1)
  archive$filled <- format(archive$date, "%H") %in% c("10", "11")
  archive$depth[archive$filled] <- 500
  tw <- twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00")
  expect_equal(tw$daily$twilight_day_depth, 100)
})

test_that("dawn and dusk come from a GPS file", {
  filepath <- system.file("extdata", package = "FishDiveR")
  archive <- readRDS(file.path(filepath, "data/archive_days.rds"))
  gps <- file.path(filepath, "data/GPS.csv")
  tw <- twilight_stats(archive, "data", GPS = gps)
  expect_equal(nrow(tw$daily), 10)
  # Civil twilight near the equator lasts about 22 minutes, nautical longer
  expect_true(all(abs(tw$daily$twilight_dawn_length - 22.5) < 1))
  nautical <- twilight_stats(archive, "data", GPS = gps, twilight = "nautical")
  expect_true(all(nautical$daily$twilight_dawn_length > 45))
  expect_equal(tw$settings$twilight, "civil")

  # Near the pole in June the sun doesn't set: no dawn or dusk
  polar <- data.frame(date = as.Date("2024-06-20") + 0:2, lat = 85, lon = 0)
  archive <- migrator(3)
  archive$date <- archive$date + as.numeric(as.Date("2024-06-20") - as.Date("2024-03-01")) * 86400
  archive$date_only <- as.Date(archive$date)
  tw <- twilight_stats(archive, "M1", GPS = polar)
  expect_true(all(is.na(tw$daily$twilight_dawn_length)))
  expect_true(all(is.na(tw$daily$twilight_dawn_depth)))
})

test_that("each day's diel vertical migration is normal, reverse or none", {
  fixed <- function(archive, ...) twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", ...)$daily
  # 100 m by day and 20 m at night: normal, 80 m deeper by day
  d <- fixed(migrator())
  expect_equal(d$dvm_type, rep("normal", 3))
  expect_equal(d$dvm_difference, rep(80, 3))
  expect_true(all(d$dvm_p < 0.001))
  # 20 m by day and 100 m at night: reverse
  reverse <- migrator()
  reverse$depth <- 120 - reverse$depth
  d <- fixed(reverse)
  expect_equal(d$dvm_type, rep("reverse", 3))
  expect_equal(d$dvm_difference, rep(-80, 3))
  # The same depths by day and night: none
  set.seed(1)
  flat <- migrator()
  flat$depth <- 50 + stats::rnorm(nrow(flat), 0, 5)
  expect_equal(fixed(flat)$dvm_type, rep("none", 3))
  # Smaller than the smallest migration: none
  expect_equal(fixed(migrator(), dvm_min_difference = 100)$dvm_type, rep("none", 3))
  # Too few bins in the day or the night: no type
  d <- fixed(migrator(), dvm_min_bins = 13)
  expect_true(all(is.na(d$dvm_type)))
  expect_true(all(is.na(d$dvm_difference)))
  # Days without both are NA
  day_only <- migrator(1)
  day_only <- day_only[format(day_only$date, "%H") %in% sprintf("%02d", 7:16), ]
  expect_true(is.na(fixed(day_only)$dvm_type))
})

test_that("twilight_stats() checks its arguments", {
  archive <- migrator(1)
  expect_error(twilight_stats(archive, "M1"), "GPS file, or both")
  expect_error(twilight_stats(archive, "M1", sunrise_time = "6am", sunset_time = "18:00:00"), "times such as")
  expect_error(twilight_stats(archive, "M1", sunrise_time = "18:00:00", sunset_time = "06:00:00"), "before sunset_time")
  expect_error(twilight_stats(archive, "M1", GPS = data.frame(date = Sys.Date(), lat = 0, lon = 0), sunrise_time = "06:00:00"), "not both")
  expect_error(twilight_stats(archive, "M1", GPS = data.frame(date = Sys.Date(), lat = 0, lon = 0), twilight = "dusk"), "civil")
  expect_error(twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", span_hours = 0), "span_hours")
  expect_error(twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", dvm_bin_minutes = 0), "dvm_bin_minutes")
  expect_error(twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", dvm_min_difference = -1), "dvm_min_difference")
  expect_error(twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", dvm_alpha = 1), "dvm_alpha")
  expect_error(twilight_stats(archive, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", dvm_min_bins = 1), "dvm_min_bins")
  windowed <- archive
  windowed$window <- "day"
  expect_error(twilight_stats(windowed, "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00"), "windows")
})

test_that("twilight_stats() saves its files, and plots", {
  folder <- file.path(tempdir(), "twilight_out")
  unlink(folder, recursive = TRUE)
  tw <- twilight_stats(migrator(), "M1", sunrise_time = "06:00:00", sunset_time = "18:00:00", output = TRUE, output_folder = folder)
  stats <- file.path(folder, "M1", "3_Stats")
  expect_true(all(file.exists(file.path(stats, c("twilight_stats.csv", "twilight_around.csv", "twilight_settings.rds")))))
  saved <- read_twilight(folder, "M1")
  expect_equal(saved$daily$twilight_dawn_change, tw$daily$twilight_dawn_change)
  expect_equal(readRDS(file.path(stats, "twilight_settings.rds"))$dawn_moves, 3)
  expect_s3_class(plot_twilight(tw), "ggplot")
  expect_s3_class(plot_twilight(saved), "ggplot")
  results <- data.frame(tag_ID = "M1", date_only = tw$daily$date_only, cluster = c(1, 2, 1))
  expect_s3_class(plot_twilight(list(tw), results = results), "ggplot")
  expect_error(plot_twilight(list(1)), "twilight_stats")
  expect_equal(saved$daily$dvm_type, rep("normal", 3))
  expect_equal(readRDS(file.path(stats, "twilight_settings.rds"))$dvm_normal, 3)
  p <- plot_dvm(saved)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  p <- plot_dvm(tw, results = results)
  expect_s3_class(p, "ggplot")
  expect_equal(as.character(p$labels$title), "Diel vertical migration by cluster")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_error(plot_dvm(list(1)), "twilight_stats")
  old <- tw
  old$daily$dvm_type <- NULL
  expect_error(plot_dvm(old), "no diel vertical migration")
  expect_error(plot_dvm(tw, results = results[0, ]), "None of the days")
  unlink(folder, recursive = TRUE)
})

test_that("dawn and dusk are in the results table, methods text, report and R script", {
  skip_on_cran()
  project <- file.path(tempdir(), "twilight_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  archive <- readRDS(file.path(project, "data", "archive_days.rds"))
  twilight_stats(archive, "data", sunrise_time = "06:00:00", sunset_time = "18:00:00", min_change = 20, dvm_min_difference = 20, output = TRUE, output_folder = project)
  stats <- file.path(project, "data", "3_Stats")

  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))
  kmeans_data <- readRDS(file.path(project, "data", "5_k-means", "combined_stats.rds"))
  table <- results_table(kmeans_result, kmeans_data, data_folder = project)
  expect_true(all(c("twilight_night_depth", "twilight_dawn_change", "twilight_dusk_time") %in% names(table)))
  daily <- utils::read.csv(file.path(stats, "twilight_stats.csv"))
  expect_equal(table$twilight_dawn_change, daily$twilight_dawn_change[match(format(table$date_only), daily$date_only)])
  expect_type(table$dvm_type, "character")
  expect_equal(table$dvm_type, daily$dvm_type[match(format(table$date_only), daily$date_only)])
  expect_true(all(table$dvm_type %in% c("normal", "reverse", "none", NA)))

  text <- methods_text(project, "data")
  expect_match(text, "as the 30 minutes before a fixed sunrise (06:00:00)", fixed = TRUE)
  expect_match(text, "Where it was at least 20 m", fixed = TRUE)
  expect_match(text, "Dawn and dusk were described, not clustered.", fixed = TRUE)
  expect_match(text, "diel vertical migration was classified from the mean depths of its real records in 60-minute bins", fixed = TRUE)
  expect_match(text, "at least 20 m deeper than that of its night bins", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "Dawn and dusk in each cluster", fixed = TRUE)
  expect_match(report, "Timing at dawn (min from sunrise)", fixed = TRUE)
  expect_match(report, "The median depth around sunrise and sunset", fixed = TRUE)
  expect_match(report, "Normal migration (% of days)", fixed = TRUE)
  expect_match(report, "with a normal (deeper by day), reverse (deeper by night) or no diel vertical migration", fixed = TRUE)
  profiles <- regmatches(report, regexpr("<h2>Cluster profiles</h2>.*?</table>", report))
  expect_no_match(profiles, "twilight_", fixed = TRUE)

  script <- r_script(project, "data")
  expect_match(script, "twilight <- twilight_stats(", fixed = TRUE)
  expect_match(script, "sunrise_time = \"06:00:00\",", fixed = TRUE)
  expect_match(script, "min_change = 20,", fixed = TRUE)
  expect_no_match(script, "span_hours = ", fixed = TRUE)
  expect_match(script, "plot_twilight(twilight)", fixed = TRUE)
  expect_match(script, "dvm_min_difference = 20,", fixed = TRUE)
  expect_no_match(script, "dvm_bin_minutes = ", fixed = TRUE)
  expect_match(script, "plot_dvm(twilight)", fixed = TRUE)

  # Without it, nothing about dawn and dusk
  unlink(file.path(stats, c("twilight_stats.csv", "twilight_around.csv", "twilight_settings.rds")))
  expect_no_match(methods_text(project, "data"), "Dawn (from the start", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability"), "Dawn and dusk in each cluster", fixed = TRUE)
  expect_no_match(r_script(project, "data"), "twilight_stats", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
