# A thermal_structure() result made by hand: each day's bins at 1, 3, 5 and 7
# m, the top two at 20.5 degrees C and the bottom two at 15.5
hand_thermal <- function(records = c(30, 10, 5, 5), days = 1, tag = "T") {
  date <- as.Date("2024-01-01") + seq_len(days) - 1
  list(
    profiles = data.frame(
      tag_ID = tag, date_only = rep(date, each = 4), depth = rep(c(1, 3, 5, 7), days),
      temp = rep(c(20.5, 20.5, 15.5, 15.5), days), records = rep(records, days)
    ),
    daily = data.frame(tag_ID = tag, date_only = date),
    settings = list(bin_width = 2, max_gap = 10)
  )
}

test_that("temperature_preference() gives the selection ratios worked by hand", {
  # Half the water is at each temperature; 40 of 50 records in the warm half
  p <- temperature_preference(hand_thermal(), n_boot = 99, seed = 1)
  s <- p$selection
  expect_equal(s$class, c(15, 20))
  expect_equal(s$temperature, c("15 to 16", "20 to 21"))
  expect_equal(s$available, c(50, 50))
  expect_equal(s$used, c(20, 80))
  expect_equal(s$ratio, c(0.4, 1.6))
  expect_equal(s$B, c(0.2, 0.8))
  # One day is too few for intervals
  expect_true(all(is.na(s$lower)))
  expect_true(all(is.na(s$preference)))
  expect_equal(p$groups$days, 1)
  # Each day counts equally: the mean of the days' proportions
  two <- hand_thermal(days = 2)
  two$profiles$records[5:8] <- c(5, 5, 20, 20)
  expect_equal(temperature_preference(two, n_boot = 99)$selection$used, c(50, 50))
  # Wider classes: still two classes, or all the water in one
  expect_equal(temperature_preference(hand_thermal(), class_width = 10, n_boot = 99)$selection$ratio, c(0.4, 1.6))
  expect_equal(temperature_preference(hand_thermal(), class_width = 25, n_boot = 99)$selection$ratio, 1)
})

test_that("small gaps in a profile are filled and large ones left out", {
  thermal <- hand_thermal()
  thermal$profiles <- data.frame(tag_ID = "T", date_only = as.Date("2024-01-01"), depth = c(1, 9), temp = c(20, 12), records = c(10, 10))
  bins <- FishDiveR:::availability_bins(thermal)
  expect_equal(bins$depth, c(1, 3, 5, 7, 9))
  expect_equal(bins$temp, c(20, 18, 16, 14, 12))
  expect_equal(bins$records, c(10, 0, 0, 0, 10))
  thermal$profiles$depth <- c(1, 17)
  expect_equal(FishDiveR:::availability_bins(thermal)$depth, c(1, 17))
})

test_that("temperature_preference() finds a preference over many days, by tag and by cluster", {
  skip_on_cran()
  set.seed(2)
  days <- 20
  warm <- lapply(1:2, function(j) {
    th <- hand_thermal(days = days, tag = paste0("T", j))
    th$profiles$records <- th$profiles$records + stats::rpois(nrow(th$profiles), 2)
    th
  })
  p <- temperature_preference(warm, seed = 1)
  expect_equal(p$groups$group, c("T1", "T2", "All tags"))
  expect_equal(p$groups$resampled, rep("days", 3))
  s <- p$selection
  expect_equal(s$preference[s$class == 20], rep("selected", 3))
  expect_equal(s$preference[s$class == 15], rep("avoided", 3))
  expect_true(all(s$lower <= s$ratio & s$ratio <= s$upper))
  # The same seed, the same intervals
  expect_equal(temperature_preference(warm, seed = 1)$selection$lower, s$lower)
  # Five tags or more resample tags too
  five <- lapply(1:5, function(j) hand_thermal(days = 6, tag = paste0("T", j)))
  expect_equal(temperature_preference(five, n_boot = 99, seed = 1)$groups$resampled[6], "tags and days")

  results <- data.frame(
    tag_ID = rep(c("T1", "T2"), each = days), date_only = rep(as.Date("2024-01-01") + seq_len(days) - 1, 2),
    cluster = rep(rep(1:2, each = days / 2), 2)
  )
  pc <- temperature_preference(warm, results = results, by = "cluster", seed = 1)
  expect_equal(pc$groups$group, c("1", "2"))
  expect_equal(pc$groups$days, c(20, 20))
  expect_equal(pc$groups$tags, c(2, 2))
  expect_error(temperature_preference(warm, by = "cluster"), "needs results")
  results$tag_ID <- "other"
  expect_error(temperature_preference(warm, results = results, by = "cluster"), "None of the days")
})

test_that("temperature_preference() checks its arguments, saves its file and plots", {
  thermal <- hand_thermal(days = 6)
  expect_error(temperature_preference(list(1)), "thermal_structure")
  expect_error(temperature_preference(thermal, class_width = 0), "class_width")
  expect_error(temperature_preference(thermal, n_boot = 10), "n_boot")
  expect_error(temperature_preference(thermal, alpha = 1), "alpha")
  expect_error(temperature_preference(thermal, min_days = 1), "min_days")
  expect_error(temperature_preference(thermal, output = TRUE), "output_folder")
  empty <- thermal
  empty$profiles <- empty$profiles[0, ]
  expect_error(temperature_preference(empty), "No temperature profiles")
  expect_error(FishDiveR:::preference_settings("yes"), "TRUE, FALSE or a list")
  expect_equal(FishDiveR:::preference_settings(c(class_width = 2)), list(class_width = 2))

  folder <- file.path(tempdir(), "preference_out")
  unlink(folder, recursive = TRUE)
  p <- temperature_preference(thermal, n_boot = 99, seed = 1, output = TRUE, output_folder = folder)
  expect_equal(nrow(utils::read.csv(file.path(folder, "Temperature_preference_by_tag.csv"))), 2)
  unlink(folder, recursive = TRUE)

  plot <- plot_temperature_preference(p)
  expect_s3_class(plot, "ggplot")
  expect_equal(as.character(plot$labels$title), "Temperature preference")
  expect_no_error(ggplot2::ggplot_build(plot))
  expect_error(plot_temperature_preference(list(1)), "temperature_preference")
})

test_that("temperature preference is in the methods text, report and R script", {
  skip_on_cran()
  project <- file.path(tempdir(), "preference_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  archive <- readRDS(file.path(project, "data", "archive_days.rds"))
  archive$temp <- 18 + 3.5 * (1 - tanh((archive$depth - 40) / 8))
  thermal_structure(archive, "data", output = TRUE, output_folder = project)
  expect_equal(read_thermal(project, "data")$settings$bin_width, 2)
  expect_null(read_thermal(project, "nope"))
  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))

  text <- methods_text(project, "data", kmeans_result = kmeans_result)
  expect_match(text, "Temperature preference was measured by Manly's selection ratios (Manly et al. 2002)", fixed = TRUE)
  expect_match(text, "in each 1 ", fixed = TRUE)
  expect_match(text, "Manly, B. F. J., McDonald, L. L.", fixed = TRUE)
  expect_match(methods_text(project, "data", kmeans_result = kmeans_result, preference = list(class_width = 2)), "in each 2 ", fixed = TRUE)
  expect_no_match(methods_text(project, "data", kmeans_result = kmeans_result, preference = FALSE), "Manly", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "<h2>Temperature preference</h2>", fixed = TRUE)
  expect_match(report, "Water available (%)", fixed = TRUE)
  expect_match(report, "for the days of each cluster, all tags together", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability", preference = FALSE), "<h2>Temperature preference</h2>", fixed = TRUE)

  script <- r_script(project, "data")
  expect_match(script, "thermal <- lapply(\"data\", function(tag) read_thermal(project, tag))", fixed = TRUE)
  expect_match(script, "preference <- temperature_preference(", fixed = TRUE)
  expect_match(script, "by = \"cluster\",", fixed = TRUE)
  expect_match(script, "plot_temperature_preference(preference_clusters)", fixed = TRUE)
  expect_no_match(script, "class_width = ", fixed = TRUE)
  script <- r_script(project, "data", preference = list(class_width = 2))
  expect_match(script, "class_width = 2,", fixed = TRUE)
  expect_match(script, "preference = c(class_width = 2),", fixed = TRUE)
  expect_no_match(r_script(project, "data", preference = FALSE), "temperature_preference(", fixed = TRUE)

  # Without a water column, nothing about it
  unlink(file.path(project, "data", "3_Stats", c("thermal_profiles.csv", "thermal_stats.csv", "thermal_settings.rds")))
  expect_no_match(methods_text(project, "data", kmeans_result = kmeans_result), "Manly", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability"), "<h2>Temperature preference</h2>", fixed = TRUE)
  expect_no_match(r_script(project, "data"), "temperature_preference(", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
