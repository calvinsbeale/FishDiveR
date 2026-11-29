test_that("run_pca() gives FactoMineR's results", {
  pc_data <- readRDS(system.file("extdata", "data", "4_PCA", "pc_data.rds", package = "FishDiveR"))
  X <- pc_data[, grepl("^p[0-9]+_", names(pc_data))]
  pca <- run_pca(X, ncp = 5)
  expect_s3_class(pca, "PCA")
  expect_equal(colnames(pca$eig), c("eigenvalue", "percentage of variance", "cumulative percentage of variance"))
  expect_equal(dim(pca$var$coord), c(ncol(X), 5))
  expect_equal(dim(pca$ind$coord), c(nrow(X), 5))
  # Each component's loadings sum to a positive number
  expect_true(all(colSums(pca$svd$V) > 0))
  # Keeping fewer components gives the first of them
  kept <- keep_components(pca, 2)
  expect_equal(kept$ind$coord, pca$ind$coord[, 1:2])
  expect_equal(nrow(kept$eig), 2)

  skip_if_not_installed("FactoMineR")
  set.seed(9)
  tall <- as.data.frame(matrix(rnorm(200 * 12), 200, 12) %*% matrix(rnorm(144), 12, 12))
  for (case in list(list(X, TRUE, 5), list(X, FALSE, 3), list(X, TRUE, 1), list(tall, TRUE, 6), list(tall, FALSE, 12))) {
    new <- run_pca(case[[1]], scale.unit = case[[2]], ncp = case[[3]])
    old <- FactoMineR::PCA(case[[1]], scale.unit = case[[2]], ncp = case[[3]], graph = FALSE)
    if (case[[3]] == 1) {
      # With one component, FactoMineR's sign depends on the random seed, as
      # it comes from a truncated SVD with a random start
      flip <- sign(old$var$coord[1, 1]) * sign(new$var$coord[1, 1])
      old$var$coord <- old$var$coord * flip
      old$var$cor <- old$var$cor * flip
      old$ind$coord <- old$ind$coord * flip
    }
    expect_equal(new$eig, old$eig, tolerance = 1e-8)
    expect_equal(new$var, old$var, tolerance = 1e-6)
    expect_equal(new$ind, old$ind, tolerance = 1e-6)
    expect_equal(new$call$centre, old$call$centre)
    expect_equal(new$call$ecart.type, old$call$ecart.type)
  }
})

test_that("skewness() and kurtosis() are the moment coefficients", {
  # Deviations from the mean of -1, -1, -1 and 3
  x <- c(0, 0, 0, 4)
  expect_equal(skewness(x), 6 / 3^1.5)
  expect_equal(kurtosis(x), 21 / 9)
  expect_equal(skewness(c(1, 2, 3)), 0)
})
