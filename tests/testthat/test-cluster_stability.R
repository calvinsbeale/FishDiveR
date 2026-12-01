test_that("solve_assignment() finds the lowest cost, as checking every assignment does", {
  set.seed(42)
  permutations <- function(n) {
    if (n == 1) return(matrix(1))
    p <- permutations(n - 1)
    do.call(rbind, lapply(seq_len(n), function(i) cbind(i, ifelse(p >= i, p + 1, p))))
  }
  for (n in 2:6) {
    cost <- matrix(runif(n * n), n)
    best <- permutations(n)
    totals <- apply(best, 1, function(perm) sum(cost[cbind(seq_len(n), perm)]))
    found <- solve_assignment(cost)
    expect_equal(sum(cost[cbind(seq_len(n), found)]), min(totals))
    expect_equal(sort(found), seq_len(n))
  }
  # More rows than columns: one row is left without a column
  found <- solve_assignment(matrix(c(1, 5, 2, 5, 1, 2), 3))
  expect_equal(found, c(1, 2, NA))
})

test_that("compare_clusters() matches renumbered clusters", {
  reference <- rep(1:4, each = 5)
  # The same clusters with other numbers
  renumbered <- c(3, 1, 4, 2)[reference]
  cmp <- compare_clusters(reference, renumbered)
  expect_equal(unname(cmp$mapping[as.character(1:4)]), c(2, 4, 1, 3))
  expect_equal(cmp$clusters, reference)
  expect_equal(unname(cmp$f1), rep(1, 4))
  expect_equal(cmp$accuracy, 1)
  expect_equal(cmp$adjusted_rand, 1)

  # One day moved between clusters
  moved <- renumbered
  moved[1] <- 1
  cmp <- compare_clusters(reference, moved)
  expect_equal(cmp$accuracy, 19 / 20)
  expect_equal(unname(cmp$f1[1]), 2 * 4 / (5 + 4))
  expect_lt(cmp$adjusted_rand, 1)
  expect_output(print(cmp), "Accuracy 0.950")

  # More clusters than in the reference get new numbers
  split <- reference
  split[1:2] <- 5
  cmp <- compare_clusters(reference, split)
  expect_equal(sort(unname(cmp$mapping)), 1:5)
})

test_that("compare_clusters() matches k-means results by tag and date", {
  a <- list(cluster = c(1, 1, 2, 2), tag_ID = rep("t", 4), date_only = as.Date("2000-01-01") + 0:3)
  b <- list(cluster = c(2, 1, 1), tag_ID = rep("t", 3), date_only = as.Date("2000-01-02") + 0:2)
  cmp <- compare_clusters(a, b)
  expect_equal(cmp$days, 3)
  expect_equal(cmp$accuracy, 1)
})

test_that("cluster_stability() finds well-separated clusters stable", {
  set.seed(1)
  centres <- c(-10, 0, 10)
  data <- data.frame(
    tag_ID = "t", date_only = as.Date("2000-01-01") + 0:59,
    PC1 = rep(centres, each = 20) + rnorm(60), PC2 = rnorm(60)
  )
  stability <- cluster_stability(data, k = 3, standardise = FALSE, n_resamples = 20, nstart = 5, seed = 2)
  expect_s3_class(stability, "cluster_stability")
  expect_equal(nrow(stability$clusters), 3)
  expect_true(all(stability$clusters$f1_mean > 0.99))
  expect_true(all(stability$clusters$stability == "highly stable"))
  expect_equal(stability$overall[["accuracy"]], 1)
  expect_true(all(stability$days$agreement == 1))
  expect_equal(nrow(stability$runs), 20)
  expect_output(print(stability), "Stability of 3 clusters over 20 resamples")

  # Repeatable with a seed
  again <- cluster_stability(data, k = 3, standardise = FALSE, n_resamples = 20, nstart = 5, seed = 2)
  expect_equal(again$runs, stability$runs)

  # Too many clusters split the data at random, and are less stable
  noise <- data.frame(PC1 = rnorm(60), PC2 = rnorm(60))
  unstable <- cluster_stability(noise, k = 5, n_resamples = 20, nstart = 5, seed = 3)
  expect_lt(mean(unstable$clusters$jaccard_mean), 0.85)

  out <- file.path(tempdir(), "stability")
  attr(data, "unique_tag_ID") <- "t"
  cluster_stability(data, k = 3, n_resamples = 5, nstart = 2, seed = 2, output = TRUE, output_folder = out)
  expect_true(file.exists(file.path(out, "t", "5_k-means", "Cluster_stability_k=3.csv")))
  expect_true(file.exists(file.path(out, "t", "5_k-means", "Cluster_stability_k=3.png")))
  unlink(out, recursive = TRUE)

  expect_error(cluster_stability(data, k = 3, fraction = 1.5), "fraction must be")
})

test_that("cluster_palette() gives default, colour-blind and custom colours", {
  expect_equal(unname(cluster_palette(3)), c("#E41A1C", "#377EB8", "#FF7F00"))
  expect_equal(names(cluster_palette(3)), c("1", "2", "3"))
  expect_length(cluster_palette(20), 20)
  expect_equal(unname(cluster_palette(2, "colourblind")), c("#0072B2", "#D55E00"))
  expect_length(unique(cluster_palette(12, "colourblind")), 12)
  expect_equal(unname(cluster_palette(2, c("red", "blue", "green"))), c("red", "blue"))
  expect_error(cluster_palette(3, c("red", "blue")), "at least as many colours")
  expect_error(cluster_palette(3, "rainbow"), "palette must be")
})
