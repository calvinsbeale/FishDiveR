# An archive at 10 s of three square-ish dives of known shape, from and to
# the surface, imported as import_tag_data() would
dive_archive <- function() {
  t0 <- as.POSIXct("2000-01-01 00:00:00", tz = "UTC")
  # One dive: 60 s descent from 0 to 30 m, 120 s at 30 m, 60 s ascent
  one <- c(seq(0, 30, length.out = 7), rep(30, 11), seq(30, 0, length.out = 7))
  surface <- rep(0, 30)
  depth <- c(surface, one, surface, one * 2, surface, one, surface)
  # Fill the rest of the day at the surface, and a second day the same
  day <- c(depth, rep(0, 8640 - length(depth)))
  depth <- c(day, day)
  archive <- data.frame(date = t0 + 10 * (seq_along(depth) - 1), depth = depth)
  archive$date_only <- as.Date(format(archive$date, "%Y-%m-%d"))
  attr(archive, "time_zone") <- "UTC"
  regularise_archive(archive)
}

test_that("find_dives() finds and measures dives", {
  archive <- dive_archive()
  res <- find_dives(archive, "t", threshold = 5)
  dives <- res$dives
  expect_equal(nrow(dives), 6)
  expect_equal(dives$date_only, as.Date(rep(c("2000-01-01", "2000-01-02"), each = 3)))
  expect_equal(dives$max_depth, rep(c(30, 60, 30), 2))
  expect_true(all(dives$complete))
  expect_false(any(dives$gap))
  # Deeper than 5 m: from the second descent record (5 m is not deeper) to
  # the second-to-last ascent record
  expect_equal(dives$duration_s[1], 210)
  # Bottom phase deeper than 24 m: the last descent record (30 m) to the
  # first ascent record (30 m), plus one record at 25 m either side
  expect_equal(dives$bottom_s[1], 150)
  expect_equal(dives$bottom_fraction[1], 150 / 210)
  expect_equal(dives$descent_s[1], 30)
  expect_equal(dives$descent_rate[1], (25 - 10) / 30)
  expect_equal(dives$ascent_rate[1], (25 - 10) / 30)
  # 30 surface records, and the records at 5 m and 0 m either side
  expect_equal(dives$surface_s[1], 330)
  # The next day's first dive follows the rest of the day at the surface
  expect_gt(dives$surface_s[3], 80000)
  expect_true(is.na(dives$surface_s[6]))
  expect_equal(res$settings$interval_s, 10)
  expect_equal(res$settings$min_duration_s, 20)

  daily <- res$daily
  expect_equal(daily$dive_count, c(3, 3))
  expect_equal(daily$dive_depth_max, c(60, 60))
  expect_equal(daily$dive_depth_median, c(30, 30))
  expect_equal(daily$dive_duration_median_min, c(210, 210) / 60)
  expect_equal(daily$dive_time_pct, rep(100 * (21 + 23 + 21) / 8640, 2))
})

test_that("find_dives() leaves short dives out, and marks incomplete dives and those in long gaps", {
  archive <- dive_archive()
  expect_equal(nrow(find_dives(archive, "t", threshold = 5, min_duration_s = 300)$dives), 0)
  none <- find_dives(archive, "t", threshold = 100)
  expect_equal(nrow(none$dives), 0)
  expect_equal(none$daily$dive_count, c(0, 0))
  expect_true(all(is.na(none$daily$dive_duration_median_min)))

  # A record starting in a dive
  cut <- archive[-seq_len(35), ]
  attributes(cut)[c("interval_s", "day_coverage")] <- attributes(archive)[c("interval_s", "day_coverage")]
  dives <- find_dives(cut, "t", threshold = 5)$dives
  expect_false(dives$complete[1])
  expect_true(all(dives$complete[-1]))

  # A long gap in the second dive
  gappy <- archive
  gappy$long_gap[95:100] <- TRUE
  res <- find_dives(gappy, "t", threshold = 5)
  expect_equal(res$dives$gap, c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE))
  # The surface interval before it isn't known; the daily summary leaves it out
  expect_true(is.na(res$dives$surface_s[1]))
  expect_equal(res$daily$dive_count, c(2, 3))
  expect_equal(res$daily$dive_depth_max[1], 30)
})

test_that("find_dives() checks its arguments", {
  archive <- dive_archive()
  expect_error(find_dives(data.frame(x = 1), "t"), "archive must be")
  expect_error(find_dives(archive, 1), "tag_ID must be")
  expect_error(find_dives(archive, "t", threshold = -1), "threshold must be")
  expect_error(find_dives(archive, "t", bottom = 1), "bottom must be")
  expect_error(find_dives(archive, "t", min_duration_s = -5), "min_duration_s must be")
  expect_error(find_dives(archive, "t", output = TRUE), "output_folder must be provided")
})

test_that("dives are saved, and added to the results table, methods text, report and R script", {
  project <- file.path(tempdir(), "dive_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  archive <- readRDS(file.path(project, "data", "archive_days.rds"))
  expect_message(
    find_dives(archive, "data", threshold = 10, output = TRUE, output_folder = project, verbose = TRUE),
    "Dives deeper than 10 m"
  )
  stats <- file.path(project, "data", "3_Stats")
  expect_true(all(file.exists(file.path(stats, c("dives.csv", "dive_stats.csv", "dive_settings.rds")))))

  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))
  kmeans_data <- readRDS(file.path(project, "data", "5_k-means", "combined_stats.rds"))
  table <- results_table(kmeans_result, kmeans_data, data_folder = project)
  expect_true(all(c("dive_count", "dive_time_pct", "dive_duration_median_min") %in% names(table)))
  daily <- utils::read.csv(file.path(stats, "dive_stats.csv"))
  expect_equal(table$dive_count, daily$dive_count[match(format(table$date_only), daily$date_only)])
  expect_false("dive_count" %in% names(results_table(kmeans_result, kmeans_data)))

  text <- methods_text(project, "data")
  expect_match(text, "Dives were periods deeper than 10 m lasting at least 2 min", fixed = TRUE)
  expect_match(text, "Dives were described, not clustered.", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "Dives in each cluster", fixed = TRUE)
  expect_match(report, "Surface interval (min)", fixed = TRUE)
  # Daily dive summaries aren't in the cluster profiles of the statistics clustered
  profiles <- regmatches(report, regexpr("<h2>Cluster profiles</h2>.*?</table>", report))
  expect_no_match(profiles, "dive_count", fixed = TRUE)

  script <- r_script(project, "data")
  expect_match(script, "dives <- find_dives(", fixed = TRUE)
  expect_match(script, "threshold = 10,", fixed = TRUE)

  # Without dives, nothing about them
  unlink(file.path(stats, c("dives.csv", "dive_stats.csv", "dive_settings.rds")))
  expect_no_match(methods_text(project, "data"), "Dives were", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability"), "Dives in each cluster", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
