test_that("base64_encode() and html_escape() encode as the standards say", {
  # RFC 4648's test vectors
  expect_equal(base64_encode(charToRaw("")), "")
  expect_equal(base64_encode(charToRaw("f")), "Zg==")
  expect_equal(base64_encode(charToRaw("fo")), "Zm8=")
  expect_equal(base64_encode(charToRaw("foo")), "Zm9v")
  expect_equal(base64_encode(charToRaw("foobar")), "Zm9vYmFy")
  expect_equal(base64_encode(as.raw(c(0, 255, 128))), "AP+A")
  expect_equal(html_escape("a < b & \"c\" > d"), "a &lt; b &amp; &quot;c&quot; &gt; d")
})

test_that("results_report() writes one HTML file of the results", {
  project <- file.path(tempdir(), "report_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)

  html <- results_report(project, "data", seed = 1)
  expect_match(html, "^<!DOCTYPE html>")
  expect_match(html, "4 clusters of 10 days from tag data, clustered by k-means.", fixed = TRUE)
  expect_match(html, "<h2>Days in each cluster</h2>", fixed = TRUE)
  expect_match(html, "<h2>Cluster profiles</h2>", fixed = TRUE)
  expect_match(html, "random seed 1", fixed = TRUE)
  expect_match(html, "Hartigan, J. A., &amp; Wong", fixed = TRUE)
  # The depth record is drawn and inside the file; no example days yet
  expect_match(html, "<img src=\"data:image/png;base64,", fixed = TRUE)
  expect_match(html, "No example day figures found", fixed = TRUE)
  expect_false(grepl("<h2>Cluster stability</h2>", html, fixed = TRUE))
  # Each day's cluster
  km <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))
  expect_match(html, paste0("Show the cluster of each of the ", length(km$cluster), " days"), fixed = TRUE)
  counts <- as.vector(table(factor(km$cluster, levels = 1:4)))
  expect_match(html, paste0("<td>", counts[1], " (", round(100 * counts[1] / 10), "%)</td>"), fixed = TRUE)

  # Only the figures asked for
  html <- results_report(project, "data", figures = "wavelets")
  expect_false(grepl("Depth record by cluster", html, fixed = TRUE))

  # Saved beside the k-means results, or to a file
  results_report(project, "data", figures = "wavelets", output = TRUE)
  expect_true(file.exists(file.path(project, "data", "5_k-means", "Results_report_k=4.html")))
  file <- file.path(project, "report.html")
  expect_invisible(results_report(project, "data", figures = "wavelets", file = file))
  expect_match(readLines(file, n = 1), "<!DOCTYPE html>")

  expect_error(results_report(project, "nothing"), "No k-means results found")
})
