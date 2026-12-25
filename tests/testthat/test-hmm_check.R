# Tags whose days switch between 3 behaviours, staying in each with chance
# `persist`, with 6 correlated daily statistics
hmm_sim <- function(persist, days = 120, tags = 2, seed = 2) {
  set.seed(seed)
  G <- matrix((1 - persist) / 2, 3, 3)
  diag(G) <- persist
  out <- do.call(rbind, lapply(seq_len(tags), function(tg) {
    s <- integer(days)
    s[1] <- sample(3, 1)
    for (t in 2:days) s[t] <- sample(3, 1, prob = G[s[t - 1], ])
    centre <- rbind(c(0, 0), c(2.2, 0), c(1.1, 2))[s, ]
    lat <- centre + matrix(stats::rnorm(days * 2, 0, 0.8), days, 2)
    x <- cbind(
      lat[, 1], lat[, 1] * 0.9 + stats::rnorm(days, 0, 0.3), lat[, 2], lat[, 2] * 0.8 + stats::rnorm(days, 0, 0.3),
      lat[, 1] + lat[, 2] + stats::rnorm(days, 0, 0.3), stats::rnorm(days)
    )
    data.frame(tag_ID = paste0("T", tg), date_only = as.Date("2024-01-01") + seq_len(days) - 1, x, truth = s)
  }))
  out
}

test_that("the forward algorithm, posteriors and Viterbi path match a search of every path", {
  set.seed(1)
  k <- 3
  len <- 5
  z <- matrix(stats::rnorm(len * 2), len, 2)
  fit <- list(
    mu = matrix(stats::rnorm(k * 2), k), sd = matrix(stats::runif(k * 2, 0.5, 1.5), k), delta = c(0.5, 0.3, 0.2),
    gamma = matrix(c(0.8, 0.1, 0.1, 0.2, 0.7, 0.1, 0.1, 0.3, 0.6), 3, byrow = TRUE)
  )
  logb <- FishDiveR:::hmm_log_dens(z, fit$mu, fit$sd)
  paths <- as.matrix(expand.grid(rep(list(seq_len(k)), len)))
  lp <- apply(paths, 1, function(p) log(fit$delta[p[1]]) + sum(log(fit$gamma[cbind(p[-len], p[-1])])) + sum(logb[cbind(seq_len(len), p)]))
  one <- FishDiveR:::fit_hmm(z, list(seq_len(len)), fit, rep(1e-9, 2), max_iter = 1, tol = 1e-12)
  expect_equal(one$loglik, log(sum(exp(lp))))
  for (t in seq_len(len)) {
    expect_equal(one$posterior[t, ], vapply(seq_len(k), function(j) sum(exp(lp[paths[, t] == j])) / sum(exp(lp)), numeric(1)))
  }
  expect_equal(FishDiveR:::viterbi(fit, z), unname(paths[which.max(lp), ]))
  # Independent: a mixture, whose posteriors are each day's alone
  mix <- FishDiveR:::fit_hmm(z, list(seq_len(len)), fit, rep(1e-9, 2), max_iter = 1, tol = 1e-12, independent = TRUE)
  p <- exp(logb) * matrix(fit$delta, len, k, byrow = TRUE)
  expect_equal(mix$posterior, p / rowSums(p))
  expect_equal(mix$loglik, sum(log(rowSums(p))))
})

test_that("hmm_check() finds persistence where behaviours persist, and not where they don't", {
  d <- hmm_sim(0.9)
  truth <- d$truth
  d$truth <- NULL
  km <- k_clustering(d, k = 3, output = FALSE)
  check <- hmm_check(km, d)
  s <- check$summary
  expect_equal(s$days, 240)
  expect_equal(s$tags, 2)
  expect_equal(s$sequences, 2)
  expect_true(s$converged)
  expect_lt(s$bic_hmm, s$bic_mixture)
  expect_gt(s$variance, 0.9)
  # The HMM finds the true behaviours better than k-means does here
  expect_gt(FishDiveR:::adjusted_rand(truth, check$days$state), FishDiveR:::adjusted_rand(truth, km$cluster))
  expect_true(all(check$clusters$stay_hmm > 0.7))
  expect_equal(check$clusters$days, tabulate(km$cluster, 3))
  expect_equal(check$clusters$state_days, tabulate(check$days$state, 3))
  expect_equal(s$agree, 100 * mean(check$days$agree))
  expect_equal(unname(rowSums(check$transitions)), rep(1, 3))
  expect_true(all(check$days$probability > 0 & check$days$probability <= 1))

  d <- hmm_sim(1 / 3)
  d$truth <- NULL
  check <- hmm_check(k_clustering(d, k = 3, output = FALSE), d)
  expect_gt(check$summary$bic_hmm, check$summary$bic_mixture)
})

test_that("hmm_check() breaks sequences at missing days, and checks its arguments", {
  d <- hmm_sim(0.9, days = 40)
  d$truth <- NULL
  d <- d[-c(10, 11, 50), ]
  km <- k_clustering(d, k = 3, output = FALSE)
  check <- hmm_check(km, d)
  expect_equal(check$summary$sequences, 4)
  expect_equal(nrow(check$days), 77)

  expect_error(hmm_check(list(), d), "k_clustering")
  expect_error(hmm_check(km, d[, -1]), "combine_data")
  expect_error(hmm_check(km, d[-1, ]), "different numbers of days")
  windows <- d
  windows$window <- "day"
  expect_error(hmm_check(km, windows), "windows")
  expect_error(hmm_check(km, d, variance = 0), "variance")
  expect_error(hmm_check(km, d, min_sd = 0), "min_sd")
  expect_error(hmm_check(km, d, max_iter = 0), "max_iter")
  expect_error(hmm_check(km, d, tol = 0), "tol")
  expect_error(hmm_check(km, d, output = TRUE), "output_folder")
})

test_that("hmm_check() works on the example, saves its files and plots", {
  filepath <- system.file("extdata", package = "FishDiveR")
  kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
  kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
  folder <- file.path(tempdir(), "hmm_out")
  unlink(folder, recursive = TRUE)
  check <- hmm_check(kmeans_result, kmeans_data, output = TRUE, output_folder = folder)
  expect_equal(check$summary$days, 10)
  expect_equal(check$days$cluster, as.integer(kmeans_result$cluster))
  # A state never followed by another day has no chance of staying
  expect_true(is.na(check$clusters$stay_hmm[2]))
  expect_true(file.exists(file.path(folder, "HMM_states_k=4.csv")))
  expect_equal(nrow(utils::read.csv(file.path(folder, "HMM_check_k=4.csv"))), 4)
  unlink(folder, recursive = TRUE)

  p <- plot_hmm_check(check)
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  p <- plot_hmm_check(check, "agreement", palette = "colourblind")
  expect_equal(as.character(p$labels$title), "Each cluster's days in each HMM state")
  expect_no_error(ggplot2::ggplot_build(p))
  expect_error(plot_hmm_check(list(1)), "hmm_check")
})

test_that("the HMM check is in the methods text, report and R script", {
  skip_on_cran()
  project <- file.path(tempdir(), "hmm_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  file.copy(system.file("extdata", "data", package = "FishDiveR"), project, recursive = TRUE)
  kmeans_result <- readRDS(file.path(project, "data", "5_k-means", "kmeans_result.rds"))

  text <- methods_text(project, "data", kmeans_result = kmeans_result)
  expect_match(text, "a hidden Markov model (Langrock et al. 2012) with as many states as clusters", fixed = TRUE)
  expect_match(text, "The states agreed with the clusters on 100% of days (adjusted Rand index 1.00)", fixed = TRUE)
  expect_match(text, "Hubert, L., & Arabie, P. (1985)", fixed = TRUE)
  expect_no_match(methods_text(project, "data", kmeans_result = kmeans_result, hmm = FALSE), "Markov", fixed = TRUE)

  report <- results_report(project, "data", figures = "stability")
  expect_match(report, "<h2>Check with a hidden Markov model</h2>", fixed = TRUE)
  expect_match(report, "Chance the next day is the same (HMM)", fixed = TRUE)
  expect_match(report, "Each day's k-means cluster and HMM state.", fixed = TRUE)
  expect_no_match(results_report(project, "data", figures = "stability", hmm = FALSE), "hidden Markov", fixed = TRUE)

  script <- r_script(project, "data")
  expect_match(script, "hmm <- hmm_check(", fixed = TRUE)
  expect_match(script, "plot_hmm_check(hmm, type = \"agreement\")", fixed = TRUE)
  expect_no_match(script, "hmm = FALSE", fixed = TRUE)
  script <- r_script(project, "data", hmm = FALSE)
  expect_no_match(script, "hmm_check(", fixed = TRUE)
  expect_match(script, "hmm = FALSE", fixed = TRUE)
  unlink(project, recursive = TRUE)
})
