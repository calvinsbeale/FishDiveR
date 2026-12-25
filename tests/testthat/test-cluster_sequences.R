# Two tags: A over 10 days, B over 6 days with one day (2 March) without a
# cluster
sequence_results <- function() {
  data.frame(
    tag_ID = c(rep("A", 10), rep("B", 5)),
    date_only = c(as.Date("2024-01-01") + 0:9, as.Date(c("2024-02-28", "2024-02-29", "2024-03-01", "2024-03-03", "2024-03-04"))),
    cluster = c(1, 1, 1, 2, 2, 1, 1, 3, 3, 3, 2, 2, 1, 1, 1)
  )
}

test_that("cluster_sequences() counts transitions between consecutive days only", {
  s <- cluster_sequences(sequence_results())
  expect_s3_class(s, "FishDiveR_sequences")
  expected <- matrix(c(4, 1, 1, 2, 2, 0, 0, 0, 2), nrow = 3, byrow = TRUE, dimnames = list(from = 1:3, to = 1:3))
  expect_equal(s$transitions, expected)
  expect_equal(sum(s$transitions), 12)
  expect_equal(unname(s$probabilities[1, ]), c(4, 1, 1) / 6)
  expect_equal(unname(s$probabilities[2, ]), c(0.5, 0.5, 0))
  expect_equal(unname(s$probabilities[3, ]), c(0, 0, 1))
  # Rows in any order give the same result
  shuffled <- sequence_results()[c(15:1), ]
  expect_equal(cluster_sequences(shuffled)$transitions, expected)
})

test_that("cluster_sequences() finds runs, and which are complete", {
  s <- cluster_sequences(sequence_results())
  r <- s$runs
  expect_equal(r$tag_ID, c("A", "A", "A", "A", "B", "B", "B"))
  expect_equal(r$cluster, c(1, 2, 1, 3, 2, 1, 1))
  expect_equal(r$length, c(3, 2, 2, 3, 2, 1, 2))
  # Runs at the ends of a record, or next to the missing day, are incomplete
  expect_equal(r$complete, c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(r$start[6], as.Date("2024-03-01"))

  p <- s$persistence
  expect_equal(p$days, c(8, 4, 3))
  expect_equal(p$runs, c(4, 2, 1))
  expect_equal(p$complete_runs, c(1, 1, 0))
  expect_equal(p$mean_run, c(2, 2, NA))
  expect_equal(p$longest_run, c(3, 2, 3))
  expect_equal(p$stay, c(4 / 6, 0.5, 1))
  expect_equal(p$stay_expected, c(6, 3, 3) / 12)
})

test_that("cluster_sequences() gives the clusters in each month", {
  m <- cluster_sequences(sequence_results())$months
  expect_equal(unique(m$month), c("2024-01", "2024-02", "2024-03"))
  expect_equal(m$days[m$month == "2024-01"], c(5, 2, 3))
  expect_equal(m$percent[m$month == "2024-01"], c(50, 20, 30))
  expect_equal(m$percent[m$month == "2024-02"], c(0, 100, 0))
})

test_that("cluster_sequences() takes k, and checks its input", {
  s <- cluster_sequences(sequence_results(), k = 4)
  expect_equal(dim(s$transitions), c(4, 4))
  expect_true(all(is.na(s$probabilities[4, ])))
  expect_equal(s$persistence$days[4], 0)
  expect_error(cluster_sequences(sequence_results(), k = 2), "k must be")
  expect_error(cluster_sequences(data.frame(x = 1)), "results must be")
  expect_error(cluster_sequences(sequence_results(), output = TRUE), "output_folder")
  expect_output(print(s), "12 transitions between consecutive days")
})

test_that("windows follow each other in the order of the tag's archive", {
  folder <- file.path(tempdir(), "sequence_windows")
  dir.create(file.path(folder, "W"), recursive = TRUE, showWarnings = FALSE)
  archive <- data.frame(date = Sys.time(), depth = 1)
  attr(archive, "day_coverage") <- data.frame(
    date = as.Date(c("2024-01-01", "2024-01-01", "2024-01-02", "2024-01-02", "2024-01-03")),
    window = c("day", "night", "day", "night", "day")
  )
  saveRDS(archive, file.path(folder, "W", "archive_days.rds"))
  results <- data.frame(
    tag_ID = "W",
    date_only = as.Date(c("2024-01-01", "2024-01-01", "2024-01-02", "2024-01-03")),
    window = c("day", "night", "day", "day"),
    cluster = c(1, 2, 2, 1)
  )
  expect_error(cluster_sequences(results), "give data_folder")
  s <- cluster_sequences(results, data_folder = folder)
  # The night of 2 January has no cluster, so the day of 3 January follows nothing
  expect_equal(sum(s$transitions), 2)
  expect_equal(s$transitions[1, 2], 1)
  expect_equal(s$transitions[2, 2], 1)
  expect_equal(s$runs$start_window, c("day", "night", "day"))
  expect_true("windows" %in% names(s$persistence))
  expect_true(s$settings$from_archive)
  unlink(folder, recursive = TRUE)
})

test_that("cluster_sequences() saves csv files, and plots", {
  folder <- file.path(tempdir(), "sequence_output")
  s <- cluster_sequences(sequence_results(), output = TRUE, output_folder = folder)
  expect_true(all(file.exists(file.path(folder, paste0("Cluster_", c("transitions", "runs", "persistence", "months"), "_k=3.csv")))))
  long <- utils::read.csv(file.path(folder, "Cluster_transitions_k=3.csv"))
  expect_equal(nrow(long), 9)
  expect_equal(long$count[long$from == 1 & long$to == 1], 4)
  unlink(folder, recursive = TRUE)
  expect_s3_class(plot_cluster_sequences(s), "ggplot")
  expect_s3_class(plot_cluster_sequences(s, "months", palette = "colourblind"), "ggplot")
  expect_error(plot_cluster_sequences(list()), "cluster_sequences")
})

test_that("the sequences are in the methods text, report and script", {
  skip_on_cran()
  project <- file.path(tempdir(), "sequence_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  expect_match(methods_text(project, "data"), "The sequence of clusters was described by the transitions", fixed = TRUE)
  expect_no_match(methods_text(project, "data", sequences = FALSE), "sequence of clusters", fixed = TRUE)
  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "How the clusters follow each other", fixed = TRUE)
  expect_match(report, "Chance of the same cluster the next day", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability", sequences = FALSE), "How the clusters follow each other", fixed = TRUE)
  script <- r_script(project, "data")
  expect_match(script, "sequences <- cluster_sequences(", fixed = TRUE)
  expect_match(script, "plot_cluster_sequences(sequences, type = \"months\")", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
