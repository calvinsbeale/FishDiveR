archive_file <- function() system.file("extdata", "data/data-Archive.csv", package = "FishDiveR")
gps_file <- function() system.file("extdata", "data/GPS.csv", package = "FishDiveR")

import_windows <- function(window, tag = "data", ...) {
  import_tag_data(
    tag_ID = tag, tag_deploy_UTC = "2000-01-01 00:00:00", tag_release_UTC = "2000-01-11 23:59:00",
    archive = archive_file(), date_time_col = 1, depth_col = 2, time_zone = "UTC",
    window = window, verbose = FALSE, ...
  )
}

test_that("window settings are checked", {
  expect_null(check_window("day"))
  expect_null(check_window(24))
  expect_equal(check_window(6), 6)
  expect_error(check_window(5), "divides a day evenly")
  expect_error(check_window(0.5), "divides a day evenly")
  expect_error(check_window("night"), "divides a day evenly")
  expect_error(diel_windows(), "Give a GPS file, or both sunrise_time and sunset_time")
  expect_error(diel_windows(sunrise_time = "18:00:00", sunset_time = "06:00:00"), "before sunset_time")
  expect_error(diel_windows(sunrise_time = "6am", sunset_time = "18:00:00"), "must be times")
  expect_error(diel_windows(GPS = gps_file(), sunrise_time = "06:00:00", sunset_time = "18:00:00"), "not both")
  expect_error(diel_windows(GPS = gps_file(), sunrise_type = "dusk"), "must be one of")
  expect_error(
    day_definition(12, window = diel_windows(sunrise_time = "06:00:00", sunset_time = "18:00:00")),
    "can't be used with them"
  )
  expect_output(print(diel_windows(GPS = gps_file(), sunrise_type = "civil", sunset_type = "civil")), "civil dawn")
  # Whole days are still the default
  expect_true(is_default_days(day_definition(window = "day")))
  expect_false(is_default_days(day_definition(window = 12)))
})

test_that("12-hour windows split each day in two, and later steps use them", {
  skip_on_cran()
  archive <- import_windows(12)
  expect_equal(sort(unique(archive$window)), c("00:00", "12:00"))
  keys <- unique(window_key(archive$date_only, archive$window))
  expect_length(keys, 21)
  expect_true(all(table(window_key(archive$date_only, archive$window)) == 720))
  first <- archive[archive$date_only == as.Date("2000-01-01") & archive$window == "12:00", ]
  expect_equal(format(range(first$date), "%d %H:%M", tz = "UTC"), c("01 12:00", "01 23:59"))
  coverage <- attr(archive, "day_coverage")
  expect_true("window" %in% names(coverage))
  expect_equal(kept_days(archive), keys)
  expect_equal(get_day_definition(archive)$window, 12)

  wave <- create_wavelet(archive, "data", plot_wavelet = FALSE, upper_period_hours = 12)
  stats <- create_wavelet_stats(wave, "data")
  expect_equal(window_key(stats$date_only, stats$window), keys)
  depth <- create_depth_stats(archive, "data")
  expect_equal(window_key(depth$date_only, depth$window), keys)
  expect_error(create_depth_stats(archive, "data", diel = TRUE), "can't be used with windows")
})

test_that("diel windows run from sunrise to sunset and sunset to sunrise", {
  fixed <- import_windows(diel_windows(sunrise_time = "06:00:00", sunset_time = "18:00:00"))
  expect_equal(as.vector(table(fixed$window)[c("day", "night")]), c(11, 10) * 720)
  starts <- tapply(fixed$date, window_key(fixed$date_only, fixed$window), min)
  starts <- format(as.POSIXct(starts, origin = "1970-01-01", tz = "UTC"), "%d %H:%M")
  expect_equal(unname(starts[c("2000-01-01 day", "2000-01-01 night")]), c("01 06:00", "01 18:00"))
  # Each night is labelled with the date it starts on
  night <- fixed$date[fixed$date_only == as.Date("2000-01-01") & fixed$window == "night"]
  expect_equal(format(range(night), "%d %H:%M", tz = "UTC"), c("01 18:00", "02 05:59"))

  # At the GPS positions (near the equator, at 0 degrees longitude), civil
  # dawn and dusk are a little before 6:00 and after 18:00 UTC
  gps <- import_windows(diel_windows(GPS = gps_file(), sunrise_type = "civil", sunset_type = "civil"))
  expect_equal(sort(unique(gps$window)), c("day", "night"))
  day1 <- gps$date[gps$date_only == as.Date("2000-01-01") & gps$window == "day"]
  start <- as.numeric(format(min(day1), "%H", tz = "UTC")) * 60 + as.numeric(format(min(day1), "%M", tz = "UTC"))
  expect_true(start > 5 * 60 + 30 && start < 6 * 60)
  expect_gt(sum(gps$window == "day"), sum(gps$window == "night"))
  expect_equal(get_day_definition(gps)$window$source, "GPS")

  # Positions are needed for the whole record
  short_gps <- read.csv(gps_file())[1:3, ]
  short_file <- tempfile(fileext = ".csv")
  utils::write.csv(short_gps, short_file, row.names = FALSE)
  expect_error(import_windows(diel_windows(GPS = short_file)), "No GPS position")
})

test_that("windows near the poles and across clock changes", {
  june <- c(as.POSIXct("2021-06-15", tz = "UTC"), as.POSIXct("2021-06-18", tz = "UTC"))
  gps <- function(lat) data.frame(date = as.Date("2021-06-10") + 0:15, lat = lat, lon = 15)
  north <- day_bounds(june[1], june[2], "Europe/Oslo", day_definition(window = diel_windows(GPS = gps(75))))
  expect_true(all(north$window == "day"))
  south <- day_bounds(june[1], june[2], "Europe/Oslo", day_definition(window = diel_windows(GPS = gps(-75))))
  expect_true(all(south$window == "night"))

  # The clocks go forward on 28 March 2021 in London: the window from
  # midnight is an hour shorter
  dst <- day_bounds(
    as.POSIXct("2021-03-27 01:00", tz = "UTC"), as.POSIXct("2021-03-29 01:00", tz = "UTC"),
    "Europe/London", day_definition(window = 12)
  )
  expect_equal(format(dst$start, "%H:%M"), c("00:00", "12:00", "00:00", "12:00", "00:00", "12:00"))
  expect_equal(as.numeric(diff(dst$start), units = "hours"), c(12, 12, 11, 12, 12))

  # Windows of days from noon belong to the day they fall in
  noon <- day_bounds(
    as.POSIXct("2021-03-10 01:00", tz = "UTC"), as.POSIXct("2021-03-10 23:00", tz = "UTC"),
    "UTC", day_definition(12, window = 6)
  )
  expect_equal(format(noon$date), c("2021-03-09", "2021-03-09", "2021-03-10", "2021-03-10"))
  expect_equal(noon$window, c("00:00", "06:00", "12:00", "18:00"))
})

test_that("windows are matched through PCA, clustering and the results table", {
  skip_on_cran()
  out <- file.path(tempdir(), "windows_chain")
  unlink(out, recursive = TRUE)
  for (tag in c("w1", "w2")) {
    archive <- import_windows(12, tag = tag, output = TRUE, output_folder = out)
    wave <- create_wavelet(archive, tag, plot_wavelet = FALSE, upper_period_hours = 12, output = TRUE, output_folder = out)
    create_wavelet_stats(wave, tag, output = TRUE, output_folder = out)
    create_depth_stats(archive, tag, output = TRUE, output_folder = out)
  }
  pc <- pca_data(data_folder = out, tag_vector = c("w1", "w2"), verbose = FALSE)
  pr <- suppressMessages(pca_results(pc, No_pcs = 3, plot_eigenvalues = FALSE, interactive_mode = FALSE))
  scores <- suppressMessages(pca_scores(pr, plot_loadings = FALSE))
  kd <- suppressMessages(combine_data(pc_scores = scores, data_folder = out, tag_vector = c("w1", "w2")))
  expect_equal(nrow(kd), 42)
  expect_equal(as.character(kd$window[1:2]), c("00:00", "12:00"))
  km <- suppressMessages(k_clustering(kd, k = 2, output = FALSE))
  expect_equal(km$window, as.character(kd$window))
  table <- results_table(km, kd, data_folder = out)
  expect_equal(names(table)[1:3], c("tag_ID", "date_only", "window"))
  expect_true(all(table$coverage == 100))
  expect_match(methods_text(out, c("w1", "w2"), km), "Each day was split into 12-hour windows")
  expect_match(methods_text(out, c("w1", "w2"), km), "depth statistics of 42 windows")
  expect_match(paste(r_script(out, c("w1", "w2"), km), collapse = " "), "window = 12,", fixed = TRUE)
  # Consistency between individuals, with the order of the windows from the
  # archives
  expect_error(individual_consistency(table), "For windows, give data_folder")
  ic <- individual_consistency(table, data_folder = out, n_sim = 99, seed = 1)
  expect_equal(ic$tags$tag_ID, c("w1", "w2"))
  expect_true(ic$settings$windowed)
  expect_true(ic$settings$from_archive)
  methods <- methods_text(out, c("w1", "w2"), km)
  expect_match(methods, "Consistency between individuals was described from each tag's windows", fixed = TRUE)
  expect_match(methods, "Measuring individual-level resource specialization", fixed = TRUE)
  expect_no_match(methods_text(out, c("w1", "w2"), km, consistency = FALSE), "Consistency between individuals", fixed = TRUE)
  # The script's results need the PCA saved
  pca_folder <- file.path(out, "Combined_tags", "4_PCA")
  dir.create(pca_folder, recursive = TRUE, showWarnings = FALSE)
  saveRDS(pc, file.path(pca_folder, "pc_data.rds"))
  saveRDS(pr, file.path(pca_folder, "pc_results.rds"))
  script <- paste(r_script(out, c("w1", "w2"), km), collapse = " ")
  expect_match(script, "consistency <- individual_consistency(", fixed = TRUE)
  expect_match(script, "plot_individual_consistency(consistency)", fixed = TRUE)
  report <- results_report(out, c("w1", "w2"), km, kd, figures = "stability")
  expect_match(report, "<h2>Consistency between individuals</h2>", fixed = TRUE)
  expect_match(report, "Window</th>", fixed = TRUE)
  expect_match(report, "each of the 42 windows", fixed = TRUE)

  # Each window has its own cluster in the plots
  tdr <- plot_cluster_TDR("w1", data_folder = out, kmeans_result = km)
  expect_s3_class(tdr, "ggplot")
  plots <- plot_clusters(c("w1", "w2"), data_folder = out, kmeans_result = km, output = TRUE, output_folder = out, dpi = 30)
  examples <- utils::read.csv(file.path(out, "Combined_tags", "6_Cluster-plots.K=2", "cluster_dates.csv"))
  expect_true(all(examples$window %in% c("00:00", "12:00")))
  shown <- paste(examples$tag_ID, examples$date, examples$window)
  expect_equal(unname(km$cluster[match(shown, paste(km$tag_ID, km$date_only, km$window))]), examples$cluster)

  # A model of windows classifies the windows of other tags
  model <- cluster_model(pr, kd, km, data_folder = out)
  classified <- classify_days(model, tag_vector = "w1", data_folder = out)
  expect_equal(classified$days$window, km$window[km$tag_ID == "w1"])
  expect_equal(classified$days$cluster, unname(km$cluster[km$tag_ID == "w1"]))

  # Wavelet and depth statistics must both be of windows, or both of days
  whole <- import_windows("day", tag = "w1", output = FALSE)
  create_depth_stats(whole, "w1", output = TRUE, output_folder = out)
  expect_error(
    suppressMessages(combine_data(pc_scores = scores, data_folder = out, tag_vector = c("w1", "w2"))),
    "of some tags are of windows"
  )
  expect_error(classify_days(model, tag_vector = "w1", data_folder = out), "differ in their windows")
})
