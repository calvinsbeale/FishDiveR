test_that("sample_size matches a hand-worked example of days", {
  # Clusters 1, 1, 2, 2: blocks of 1 day have PSi 0.5; of 2 days, 0.5, 1 and
  # 0.5; of 3 days, 5/6; of 4 days, 1
  r <- data.frame(tag_ID = "A", date_only = as.Date("2024-01-01") + 0:3, cluster = c(1, 1, 2, 2))
  s <- sample_size(r, target = 0.8)
  expect_equal(s$days$psi, c(0.5, 2 / 3, 5 / 6, 1))
  expect_equal(s$days$blocks, c(4, 3, 2, 1))
  expect_equal(s$days$clusters, c(1, 4 / 3, 2, 2))
  expect_equal(s$summary$days_needed, 3)
  expect_equal(s$summary$days_needed_most, 3)
  expect_null(s$tags)
  expect_null(s$tags_needed)
  expect_equal(sample_size(r, target = 1)$summary$days_needed, 4)
})

test_that("sample_size matches a hand-worked example of tags", {
  # Time budgets (1, 0), (0, 1) and (0.5, 0.5); all tags (0.5, 0.5)
  r <- data.frame(
    tag_ID = rep(c("A", "B", "C"), each = 2), date_only = rep(as.Date("2024-01-01") + 0:1, 3),
    cluster = c(1, 1, 2, 2, 1, 2)
  )
  s <- sample_size(r)
  expect_equal(s$tags$psi, c(2 / 3, 5 / 6, 1))
  expect_equal(s$tags$sets, c(3, 3, 1))
  expect_equal(s$tags_needed$tags_needed, 3)
  all_tags <- s$days[s$days$tag_ID == "All tags", ]
  expect_equal(all_tags$psi, c(5 / 6, 1))
})

test_that("sample_size draws subsets of tags where there are many, reproducibly", {
  set.seed(4)
  r <- data.frame(
    tag_ID = rep(paste0("T", 1:12), each = 20), date_only = rep(as.Date("2024-01-01") + 0:19, 12),
    cluster = sample(3, 240, replace = TRUE)
  )
  a <- sample_size(r, n_sets = 50, seed = 2)
  b <- sample_size(r, n_sets = 50, seed = 2)
  expect_identical(a$tags, b$tags)
  expect_equal(a$tags$sets[6], 50)
  expect_equal(a$tags$sets[1], 12)
  expect_equal(a$tags$psi[12], 1)
  expect_true(all(diff(a$tags$psi) > -0.05))
})

test_that("sample_size sorts each record by date and ignores days with no cluster", {
  r <- data.frame(tag_ID = "A", date_only = as.Date("2024-01-01") + c(3, 0, 2, 1, 4), cluster = c(2, 1, 2, 1, NA))
  expect_equal(sample_size(r)$days$psi, c(0.5, 2 / 3, 5 / 6, 1))
})

test_that("sample_size checks its arguments", {
  r <- data.frame(tag_ID = "A", date_only = as.Date("2024-01-01") + 0:3, cluster = c(1, 1, 2, 2))
  expect_error(sample_size(r[, 1:2]), "results table")
  expect_error(sample_size(r, target = 1.2), "target")
  expect_error(sample_size(r, n_sets = 2), "n_sets")
  expect_error(sample_size(r, output = TRUE), "output_folder")
  expect_error(sample_size(transform(r, cluster = NA)), "No days")
})

test_that("sample_size works on the example and saves its files", {
  filepath <- system.file("extdata", package = "FishDiveR")
  kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
  kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
  results <- results_table(kmeans_result, kmeans_data)
  out <- tempfile("sample_size")
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  s <- sample_size(results, output = TRUE, output_folder = out)
  expect_equal(nrow(s$days), nrow(results))
  expect_equal(s$days$psi[nrow(s$days)], 1)
  expect_true(all(s$days$psi_low <= s$days$psi + 1e-12))
  expect_true(file.exists(file.path(out, "Sample_size.csv")))
  expect_true(file.exists(file.path(out, "Sample_size_days.csv")))
  expect_false(file.exists(file.path(out, "Sample_size_tags.csv")))
  expect_s3_class(plot_sample_size(s), "ggplot")
  expect_error(plot_sample_size(s, "tags"), "at least 3 tags")
  expect_error(plot_sample_size(list(a = 1)), "sample_size")
})

test_that("plot_sample_size plots several tags", {
  set.seed(5)
  r <- data.frame(
    tag_ID = rep(paste0("T", 1:4), each = 30), date_only = rep(as.Date("2024-01-01") + 0:29, 4),
    cluster = sample(3, 120, replace = TRUE)
  )
  s <- sample_size(r)
  expect_s3_class(plot_sample_size(s), "ggplot")
  expect_s3_class(plot_sample_size(s, "tags"), "ggplot")
})

test_that("the settings of sample_size are read from TRUE, FALSE or a list", {
  expect_equal(sample_size_settings(TRUE), list(target = 0.9))
  expect_null(sample_size_settings(FALSE))
  expect_equal(sample_size_settings(list(target = 0.8)), list(target = 0.8))
  expect_equal(sample_size_settings(c(target = 0.8)), list(target = 0.8))
  expect_error(sample_size_settings(list(n = 3)), "sample_size must be")
})

test_that("the methods text, report and script include the days needed", {
  skip_on_cran()
  project <- file.path(tempdir(), "sample_size_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))

  text <- methods_text(project, "data", kmeans_result = kmeans_result)
  expect_match(text, "were found by comparing every block of consecutive days with the whole record", fixed = TRUE)
  expect_match(text, "Measuring individual-level resource specialization", fixed = TRUE)
  expect_no_match(text, "subsets of tags", fixed = TRUE)
  expect_no_match(methods_text(project, "data", kmeans_result = kmeans_result, sample_size = FALSE), "block of consecutive", fixed = TRUE)
  expect_match(methods_text(project, "data", kmeans_result = kmeans_result, sample_size = list(target = 0.8)), "reached 0.8", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "<h2>How many days and tags are needed</h2>", fixed = TRUE)
  expect_match(report, "Days needed in 95% of blocks", fixed = TRUE)
  expect_match(report, "The PSi of blocks of consecutive days with each tag's whole record.", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability", sample_size = FALSE), "How many days and tags", fixed = TRUE)

  script <- r_script(project, "data")
  expect_match(script, "needed <- sample_size(", fixed = TRUE)
  expect_match(script, "plot_sample_size(needed)", fixed = TRUE)
  expect_no_match(script, "sample_size = ", fixed = TRUE)
  script <- r_script(project, "data", sample_size = FALSE)
  expect_no_match(script, "needed <- sample_size(", fixed = TRUE)
  expect_match(script, "sample_size = FALSE", fixed = TRUE)
  script <- r_script(project, "data", sample_size = list(target = 0.8))
  expect_match(script, "target = 0.8", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
