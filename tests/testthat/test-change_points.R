# Days of a tag whose statistics step up by `size` noise units at each of
# `shifts`; tag B has no changes
stepped <- function(tag, shifts, days = 60, size = 6, seed = 1) {
  set.seed(seed)
  level <- rep(0, days)
  for (s in shifts) level[s:days] <- level[s:days] + 1
  data.frame(
    tag_ID = tag,
    date_only = as.Date("2024-01-01") + seq_len(days) - 1,
    depth.mean = 50 + 10 * size * level + stats::rnorm(days, 0, 10),
    depth.sd = 10 + stats::rnorm(days, 0, 2),
    depth.max = 100 + stats::rnorm(days, 0, 10),
    mean.abs_vv = 0.1 + stats::rnorm(days, 0, 0.02),
    surface_proportion = 0.3 + stats::rnorm(days, 0, 0.05),
    cluster = as.integer(level + 1)
  )
}

test_that("pelt_mean() finds the best segmentation, as an exhaustive search does", {
  brute <- function(z, pen, m) {
    n <- nrow(z)
    best <- Inf
    best_ends <- NULL
    seg_cost <- function(i) sum(sweep(z[i, , drop = FALSE], 2, colMeans(z[i, , drop = FALSE]))^2)
    search <- function(start, ends, total) {
      if (start > n) {
        if (total < best) {
          best <<- total
          best_ends <<- ends
        }
        return()
      }
      for (e in (start + m - 1):n) {
        if (n - e > 0 && n - e < m) next
        search(e + 1, c(ends, e), total + seg_cost(start:e) + pen)
      }
    }
    search(1, integer(), -pen)
    best_ends
  }
  set.seed(42)
  for (r in 1:60) {
    n <- sample(8:16, 1)
    p <- sample(1:3, 1)
    m <- sample(2:4, 1)
    mu <- matrix(0, n, p)
    for (s in sample(2:(n - 1), sample(0:3, 1))) mu[s:n, ] <- mu[s:n, ] + stats::rnorm(p, 0, 3)
    z <- mu + matrix(stats::rnorm(n * p), n, p)
    pen <- stats::runif(1, 0.5, 3) * (p + 1) * log(n)
    expect_equal(as.integer(FishDiveR:::pelt_mean(z, pen, m)), as.integer(brute(z, pen, m)))
  }
})

test_that("change_points() finds changes where they are, and none where there are none", {
  results <- rbind(stepped("A", c(25, 45)), stepped("B", integer(), seed = 2))
  cp <- change_points(results)
  expect_equal(cp$changes$tag_ID, c("A", "A"))
  expect_equal(cp$changes$date, as.Date("2024-01-01") + c(24, 44))
  expect_equal(cp$changes$days_before, c(24, 20))
  expect_equal(cp$changes$days_after, c(20, 16))
  expect_equal(cp$changes$variable, c("depth.mean", "depth.mean"))
  expect_true(all(cp$changes$shift > 0))
  expect_equal(cp$changes$cluster_before, c(1L, 2L))
  expect_equal(cp$changes$cluster_after, c(2L, 3L))
  expect_equal(cp$segments$days, c(24, 20, 16, 60))
  expect_equal(cp$segments$main_cluster, c(1L, 2L, 3L, 1L))
  expect_equal(cp$segments$cluster_1, c(100, 0, 0, 100))
  expect_equal(cp$segments$depth.mean[1], mean(results$depth.mean[1:24]))
  expect_equal(cp$days$segment[results$tag_ID == "A"], rep(1:3, c(24, 20, 16)))
  # A higher penalty finds fewer; a longer shortest segment rules out short ones
  expect_lte(nrow(change_points(results, penalty = 100)$changes), nrow(cp$changes))
  expect_equal(nrow(change_points(results, min_days = 21)$changes), 1)
  # Too short for a change
  short <- change_points(stepped("C", 5, days = 9))
  expect_equal(short$settings$short, "C")
  expect_equal(nrow(short$changes), 0)
  expect_named(short$changes, c("tag_ID", "date", "days_before", "days_after", "variable", "before", "after", "shift", "cluster_after", "cluster_before"), ignore.order = TRUE)
  # Without clusters
  no_cl <- change_points(stepped("A", 30)[, -8])
  expect_false("cluster_before" %in% names(no_cl$changes))
  expect_false("main_cluster" %in% names(no_cl$segments))
  expect_equal(no_cl$changes$date, as.Date("2024-01-30"))
})

test_that("change_points() checks its arguments, saves its files and plots", {
  results <- stepped("A", 30)
  expect_error(change_points(results[, -1]), "results_table")
  windows <- results
  windows$window <- "day"
  expect_error(change_points(windows), "windows")
  expect_error(change_points(results, penalty = 0), "penalty")
  expect_error(change_points(results, min_days = 1), "min_days")
  expect_error(change_points(results, variables = "nope"), "not in results")
  expect_error(change_points(results, output = TRUE), "output_folder")
  expect_error(FishDiveR:::change_settings("yes"), "TRUE, FALSE or a list")
  expect_equal(FishDiveR:::change_settings(list(penalty = 2)), list(penalty = 2, min_days = 5))

  folder <- file.path(tempdir(), "change_points_out")
  unlink(folder, recursive = TRUE)
  cp <- change_points(rbind(results, stepped("B", integer(), seed = 2)), output = TRUE, output_folder = folder)
  expect_true(all(file.exists(file.path(folder, c("Change_points.csv", "Change_points_segments.csv")))))
  expect_equal(nrow(utils::read.csv(file.path(folder, "Change_points.csv"))), nrow(cp$changes))
  unlink(folder, recursive = TRUE)

  p <- plot_change_points(cp)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  p <- plot_change_points(cp, tag = "A", palette = "colourblind")
  expect_equal(as.character(p$labels$title), "Change points, tag A")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_error(plot_change_points(list(1)), "change_points")
  expect_error(plot_change_points(cp, tag = "Z"), "not in changes")
})

test_that("change points are in the methods text, report and R script", {
  skip_on_cran()
  project <- file.path(tempdir(), "change_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))

  text <- methods_text(project, "data", kmeans_result = kmeans_result)
  expect_match(text, "by pruned exact linear time search (PELT; Killick et al. 2012)", fixed = TRUE)
  expect_match(text, "with segments of at least 5 days.", fixed = TRUE)
  expect_match(text, "Killick, R., Fearnhead, P., & Eckley, I. A. (2012)", fixed = TRUE)
  text <- methods_text(project, "data", kmeans_result = kmeans_result, changes = list(penalty = 2, min_days = 3))
  expect_match(text, "plus 2 times a penalty", fixed = TRUE)
  expect_match(text, "at least 3 days.", fixed = TRUE)
  expect_no_match(methods_text(project, "data", kmeans_result = kmeans_result, changes = FALSE), "PELT", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "<h2>Change points</h2>", fixed = TRUE)
  expect_match(report, "Largest shift", fixed = TRUE)
  expect_match(report, "Tag data: the daily statistics", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability", changes = FALSE), "<h2>Change points</h2>", fixed = TRUE)

  script <- r_script(project, "data")
  expect_match(script, "changes <- change_points(", fixed = TRUE)
  expect_no_match(script, "penalty = ", fixed = TRUE)
  expect_match(script, "print(plot_change_points(changes, tag = tag))", fixed = TRUE)
  script <- r_script(project, "data", changes = list(penalty = 2))
  expect_match(script, "penalty = 2,", fixed = TRUE)
  expect_match(script, "changes = c(penalty = 2),", fixed = TRUE)
  expect_equal(FishDiveR:::change_settings(c(penalty = 2)), list(penalty = 2, min_days = 5))
  expect_no_match(r_script(project, "data", changes = FALSE), "change_points(", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
