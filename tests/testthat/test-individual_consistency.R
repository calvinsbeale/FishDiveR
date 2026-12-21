# A results table of tags with given clusters on consecutive days, and a
# daily statistic
consistency_days <- function(clusters, depth = NULL) {
  do.call(rbind, lapply(names(clusters), function(tag) {
    x <- clusters[[tag]]
    data.frame(
      tag_ID = tag, date_only = as.Date("2020-01-01") + seq_along(x) - 1, cluster = x,
      depth.mean = if (is.null(depth)) seq_along(x) else depth[[tag]],
      stringsAsFactors = FALSE
    )
  }))
}

test_that("similarity() gives the PSi of each tag, IS and Cramer's V", {
  apart <- similarity(rbind(c(10, 0), c(0, 10)))
  expect_equal(apart$psi, c(0.5, 0.5))
  expect_equal(apart$is, 0.5)
  expect_equal(apart$v, 1)
  alike <- similarity(rbind(c(5, 5), c(10, 10)))
  expect_equal(alike$psi, c(1, 1))
  expect_equal(alike$v, 0)
  # A cluster no tag uses doesn't count
  expect_equal(similarity(rbind(c(10, 0, 0), c(0, 10, 0)))$v, 1)
  # PSi of a tag: 1 - half the sum of its differences from all tags together
  mixed <- similarity(rbind(c(6, 4), c(2, 8)))
  expect_equal(mixed$psi, 1 - 0.5 * c(abs(0.6 - 0.4) + abs(0.4 - 0.6), abs(0.2 - 0.4) + abs(0.8 - 0.6)))
})

test_that("anova_repeatability() matches a one-way analysis of variance", {
  set.seed(3)
  g <- rep(1:4, c(8, 10, 12, 10))
  x <- rnorm(40, g * 2)
  fit <- stats::anova(stats::lm(x ~ factor(g)))
  ms <- fit$`Mean Sq`
  n0 <- (40 - sum(c(8, 10, 12, 10)^2) / 40) / 3
  s2 <- (ms[1] - ms[2]) / n0
  expect_equal(anova_repeatability(x, g), s2 / (s2 + ms[2]))
  # Tags that don't differ: at least 0
  expect_equal(anova_repeatability(rep(c(1, 2, 3), 4), rep(1:4, each = 3)), 0)
  expect_true(is.na(anova_repeatability(1:5, rep(1, 5))))
})

test_that("markov_counts() simulates sequences with the transition chances", {
  set.seed(4)
  stay <- markov_counts(20, diag(2), c(0.5, 0.5), 200)
  expect_equal(dim(stay), c(200, 2))
  expect_true(all(rowSums(stay) == 20))
  # Never leaving the first cluster: all 20 days in one cluster
  expect_true(all(stay == 0 | stay == 20))
  switch <- markov_counts(20, matrix(c(0, 1, 1, 0), 2), c(1, 0), 50)
  expect_true(all(switch[, 1] == 10))
})

test_that("individual_consistency() finds animals that use the clusters differently", {
  set.seed(5)
  days <- consistency_days(list(
    a = sample(1:2, 80, replace = TRUE, prob = c(0.85, 0.15)),
    b = sample(1:2, 80, replace = TRUE, prob = c(0.15, 0.85)),
    c = sample(1:2, 80, replace = TRUE, prob = c(0.5, 0.5))
  ))
  res <- individual_consistency(days, n_sim = 199, seed = 1, variables = NULL)
  expect_equal(res$tags$tag_ID, c("a", "b", "c"))
  expect_equal(res$tags$days, c(80, 80, 80))
  expect_equal(res$tags$cluster_1 + res$tags$cluster_2, rep(100, 3))
  expect_lt(res$summary$is_p, 0.05)
  expect_lt(res$summary$cramers_v_p, 0.05)
  expect_lt(res$tags$psi[1], res$tags$psi_expected[1])
  expect_gt(res$tags$psi[3], res$tags$psi[1])
  expect_equal(nrow(res$repeatability), 0)
  expect_equal(res$settings$null, "markov")
  # The same seed gives the same simulations
  expect_equal(individual_consistency(days, n_sim = 199, seed = 1, variables = NULL)$summary, res$summary)
  independent <- individual_consistency(days, null = "independent", n_sim = 199, seed = 1, variables = NULL)
  expect_lt(independent$summary$is_p, 0.05)

  # Animals alike
  alike <- consistency_days(list(
    a = sample(1:2, 80, replace = TRUE), b = sample(1:2, 80, replace = TRUE), c = sample(1:2, 80, replace = TRUE)
  ))
  expect_gt(individual_consistency(alike, n_sim = 199, seed = 1, variables = NULL)$summary$is_p, 0.05)
})

test_that("individual_consistency() keeps long runs in its simulations", {
  # Each tag mostly in its own cluster, but changing only twice: long runs
  # alone could give this, which independent days can't
  days <- consistency_days(list(
    a = c(rep(1, 25), rep(2, 5)), b = c(rep(2, 25), rep(1, 5))
  ))
  markov <- individual_consistency(days, n_sim = 199, seed = 1, variables = NULL)
  independent <- individual_consistency(days, null = "independent", n_sim = 199, seed = 1, variables = NULL)
  expect_equal(markov$summary$is, independent$summary$is)
  expect_gt(markov$summary$is_p, 0.1)
  expect_lt(independent$summary$is_p, 0.01)
  expect_lt(markov$summary$is_expected, independent$summary$is_expected)
})

test_that("individual_consistency() measures repeatability, and leaves out tags with few days", {
  set.seed(6)
  tags <- paste0("t", 1:6)
  clusters <- stats::setNames(lapply(tags, function(t) sample(1:3, 30, replace = TRUE)), tags)
  depth <- stats::setNames(lapply(seq_along(tags), function(i) rnorm(30, 20 * i, 2)), tags)
  days <- consistency_days(clusters, depth)
  days <- rbind(days, data.frame(tag_ID = "short", date_only = as.Date("2020-01-01") + 0:2, cluster = 1, depth.mean = 5))
  res <- individual_consistency(days, n_sim = 99, seed = 1)
  expect_equal(res$left_out, "short")
  expect_equal(res$repeatability$variable, "depth.mean")
  expect_gt(res$repeatability$r, 0.9)
  expect_true(res$repeatability$r_lower <= res$repeatability$r && res$repeatability$r <= res$repeatability$r_upper)
  expect_equal(res$repeatability$tags, 6)
  # Fewer than 5 tags: no interval
  few <- individual_consistency(days[days$tag_ID %in% tags[1:3], ], n_sim = 99, seed = 1)
  expect_true(is.na(few$repeatability$r_lower))

  out <- file.path(tempdir(), "consistency_out")
  unlink(out, recursive = TRUE)
  individual_consistency(days, n_sim = 99, seed = 1, output = TRUE, output_folder = out)
  expect_true(all(file.exists(file.path(out, c("Individual_clusters_k=3.csv", "Individual_consistency_k=3.csv", "Individual_repeatability_k=3.csv")))))
  unlink(out, recursive = TRUE)

  expect_s3_class(plot_individual_consistency(res), "ggplot")
  expect_s3_class(plot_individual_consistency(res, palette = "colourblind"), "ggplot")
  expect_error(plot_individual_consistency(list()), "consistency must be")

  # The report section
  html <- report_consistency(days, NULL, 3, cluster_palette(3), "default")
  expect_match(html[1], "Consistency between individuals", fixed = TRUE)
  expect_true(any(grepl("IS, the mean PSi, was", html, fixed = TRUE)))
  expect_true(any(grepl("Left out with fewer than 5 days: short", html, fixed = TRUE)))
  expect_null(report_consistency(days[days$tag_ID == "t1", ], NULL, 3, cluster_palette(3), "default"))
})

test_that("individual_consistency() checks its arguments", {
  days <- consistency_days(list(a = rep(1:2, 5), b = rep(1:2, 5)))
  expect_error(individual_consistency(data.frame(x = 1)), "results must be")
  expect_error(individual_consistency(days, n_sim = 5), "n_sim must be")
  expect_error(individual_consistency(days, min_days = 0), "min_days must be")
  expect_error(individual_consistency(days, k = 1), "k must be")
  expect_error(individual_consistency(days, variables = "nope"), "variables not in results: nope")
  expect_error(individual_consistency(days, variables = "tag_ID"), "variables must be numeric")
  expect_error(individual_consistency(days[days$tag_ID == "a", ]), "at least 2 tags")
  expect_error(individual_consistency(days, min_days = 20), "at least 2 tags with at least 20 days")
  expect_error(individual_consistency(days, output = TRUE), "output_folder must be provided")
  windows <- days
  windows$window <- "00:00"
  expect_error(individual_consistency(windows), "For windows, give data_folder")
  # Default variables not in the results are skipped
  expect_equal(individual_consistency(days, n_sim = 19, seed = 1)$repeatability$variable, "depth.mean")
})

test_that("the methods text describes consistency between individuals", {
  text <- consistency_methods()
  expect_match(text, "proportional similarity index (PSi; Bolnick et al. 2002)", fixed = TRUE)
  expect_match(text, "behaviours lasted about as long as in the records", fixed = TRUE)
  expect_match(text, "mean absolute vertical speed and proportion of time near the surface", fixed = TRUE)
  expect_match(consistency_methods(TRUE, "independent", variables = character()), "each of its windows was drawn independently", fixed = TRUE)
  expect_no_match(consistency_methods(variables = character()), "repeatability", fixed = TRUE)
})
