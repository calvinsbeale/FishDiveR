# Days of tags whose clusters are drawn with each group's chances
group_days <- function(groups, chances, days = 20, depth = c(A = 50, B = 80), seed = 1) {
  set.seed(seed)
  do.call(rbind, lapply(seq_along(groups), function(i) {
    g <- groups[[i]]
    data.frame(
      tag_ID = names(groups)[i],
      date_only = as.Date("2020-01-01") + seq_len(days) - 1,
      cluster = sample(seq_along(chances[[g]]), days, replace = TRUE, prob = chances[[g]]),
      depth.mean = stats::rnorm(days, depth[[g]], 5),
      stringsAsFactors = FALSE
    )
  }))
}

new_folder <- function() {
  folder <- tempfile("groups")
  dir.create(folder)
  folder
}

two_groups <- function(n = 6) stats::setNames(rep(c("A", "B"), each = n), paste0("t", seq_len(2 * n)))
apart <- list(A = c(0.8, 0.15, 0.05), B = c(0.05, 0.15, 0.8))

test_that("pseudo-F is the analysis of variance's F for one variable, and right for Bray-Curtis", {
  x <- c(1, 2, 4, 7, 8, 12)
  g <- c("a", "a", "b", "b", "c", "c")
  f <- pseudo_f(outer(x, x, "-")^2, g)
  fit <- stats::anova(stats::lm(x ~ g))
  expect_equal(f[["f"]], fit$`F value`[1])
  expect_equal(f[["r2"]], fit$`Sum Sq`[1] / sum(fit$`Sum Sq`))

  # Worked by hand: dissimilarities 0.5 (A1-A2), 1 (A1-B1) and 0.5 (A2-B1)
  p <- rbind(c(1, 0), c(0.5, 0.5), c(0, 1))
  d <- as.matrix(stats::dist(p, method = "manhattan")) / 2
  f <- pseudo_f(d^2, c("A", "A", "B"))
  expect_equal(f[["f"]], 3)
  expect_equal(f[["r2"]], 0.75)

  # Alike within groups: infinite, and all between groups
  expect_equal(pseudo_f(outer(c(1, 1, 2, 2), c(1, 1, 2, 2), "-")^2, c("a", "a", "b", "b"))[["f"]], Inf)
})

test_that("all_divisions gives every way of dividing the tags once", {
  d <- all_divisions(c(2, 2, 1))
  expect_equal(nrow(d), 30)
  expect_equal(nrow(unique(d)), 30)
  expect_true(all(apply(d, 1, function(x) identical(tabulate(x), c(2L, 2L, 1L)))))
  expect_equal(nrow(all_divisions(c(3, 3))), 20)
})

test_that("compare_groups finds groups that differ, and not mixed ones", {
  days <- group_days(two_groups(), apart)
  cg <- compare_groups(days, two_groups(), variables = "depth.mean")
  expect_equal(nrow(cg$tags), 12)
  expect_equal(cg$groups$group, c("A", "B"))
  expect_equal(cg$groups$tags, c(6, 6))
  expect_true(cg$groups$cluster_1[1] > 50 && cg$groups$cluster_3[2] > 50)
  expect_equal(cg$tests$test, c("clusters", "depth.mean"))
  # 924 ways to divide 12 tags into two groups of 6, two of them the same division
  expect_true(all(cg$tests$exact))
  expect_equal(cg$tests$min_p, rep(2 / 924, 2))
  expect_equal(cg$tests$p, cg$tests$min_p)
  expect_true(all(cg$tests$r2 > 0.8))

  mixed <- stats::setNames(rep(c("A", "B"), 6), names(two_groups()))
  cg2 <- compare_groups(days, mixed, variables = "depth.mean")
  expect_true(all(cg2$tests$p > 0.2))
})

test_that("with few tags p can't be small", {
  groups <- two_groups(3)
  cg <- compare_groups(group_days(groups, apart), groups, variables = "depth.mean")
  expect_equal(cg$tests$min_p, c(0.1, 0.1))
  expect_true(all(cg$tests$p >= 0.1))
  expect_match(as.character(plot_compare_groups(cg)$labels$subtitle), "p can't be below 0.1", fixed = TRUE)
})

test_that("random divisions are used where there are more than 10,000", {
  groups <- two_groups(8) # 12,870 ways
  cg <- compare_groups(group_days(groups, apart), groups, variables = NULL, n_perm = 199, seed = 1)
  expect_false(cg$tests$exact)
  expect_equal(cg$tests$p, 1 / 200)
  expect_equal(cg$tests$min_p, 1 / 200)
  expect_equal(nrow(cg$tests), 1)
})

test_that("tags with too few days or no group are left out", {
  groups <- c(two_groups(3), short = "A", lost = NA)
  days <- rbind(
    group_days(two_groups(3), apart),
    group_days(c(short = "A"), apart, days = 3),
    group_days(c(lost = "A"), apart, seed = 2),
    group_days(c(other = "B"), apart, seed = 3)
  )
  cg <- compare_groups(days, groups, variables = "depth.mean")
  expect_equal(nrow(cg$tags), 6)
  expect_setequal(cg$left_out$tag_ID, c("short", "lost", "other"))
  expect_match(cg$left_out$reason[cg$left_out$tag_ID == "short"], "fewer than 5 days")
  expect_equal(cg$left_out$reason[cg$left_out$tag_ID == "lost"], "no group")
})

test_that("groups can be a data frame of groupings", {
  groups <- two_groups(3)
  days <- group_days(groups, apart)
  table <- data.frame(tag_ID = names(groups), sex = unname(groups), site = rep(c("N", "S", "S"), 2))
  expect_error(compare_groups(days, table), "choose one with by")
  expect_error(compare_groups(days, table, by = "age"), "by must be one of")
  cg <- compare_groups(days, table, by = "site", variables = NULL)
  expect_equal(cg$settings$by, "site")
  expect_equal(cg$groups$group, c("N", "S"))
  expect_equal(compare_groups(days, table[c("tag_ID", "sex")], variables = NULL)$settings$by, "sex")
  expect_error(compare_groups(days, rbind(table, table[1, ]), by = "sex"), "more than one row")
})

test_that("compare_groups checks its arguments", {
  groups <- two_groups(3)
  days <- group_days(groups, apart)
  expect_error(compare_groups(days[c("tag_ID", "cluster")], groups), "results must be")
  expect_error(compare_groups(days, unname(groups)), "groups must be")
  expect_error(compare_groups(days, stats::setNames(rep("A", 6), names(groups))), "at least 2 groups")
  expect_error(compare_groups(days, c(t1 = "A", t4 = "B")), "more tags than groups")
  expect_error(compare_groups(days, groups, n_perm = 5), "n_perm")
  expect_error(compare_groups(days, groups, min_days = 0), "min_days")
  expect_error(compare_groups(days, groups, variables = "nope"), "not in results")
  expect_error(compare_groups(days, groups, output = TRUE), "output_folder")
})

test_that("compare_groups saves its tables", {
  folder <- new_folder()
  groups <- two_groups(3)
  compare_groups(group_days(groups, apart), groups, variables = "depth.mean", output = TRUE, output_folder = folder)
  expect_true(all(file.exists(file.path(folder, c("Group_tags_group_k=3.csv", "Group_summary_group_k=3.csv", "Group_tests_group_k=3.csv")))))
})

test_that("plot_compare_groups plots the clusters and the statistics", {
  groups <- two_groups(3)
  cg <- compare_groups(group_days(groups, apart), groups, variables = "depth.mean")
  p <- plot_compare_groups(cg)
  expect_s3_class(p, "ggplot")
  expect_match(as.character(p$labels$title), "Clusters by group")
  expect_s3_class(plot_compare_groups(cg, "statistics"), "ggplot")
  expect_no_error(ggplot2::ggplot_build(plot_compare_groups(cg, "statistics")))
  expect_error(plot_compare_groups(list()), "comparison must be")
  cg$settings$variables <- character()
  expect_error(plot_compare_groups(cg, "statistics"), "no daily statistics")
})

test_that("a project's tag_groups.csv goes into the report and methods text", {
  folder <- new_folder()
  expect_null(read_tag_groups(folder))
  groups <- two_groups(3)
  utils::write.csv(
    data.frame(tag_ID = names(groups), sex = unname(groups), site = c("N", "S", "", "", "", ""), age = "adult"),
    file.path(folder, "tag_groups.csv"),
    row.names = FALSE
  )
  tg <- read_tag_groups(folder, names(groups))
  # site has one tag in each of 2 groups and age one group: neither can be compared
  expect_equal(attr(tg, "groupings"), "sex")
  expect_null(read_tag_groups(folder, c("t1", "t4")))

  days <- group_days(groups, apart)
  days$depth.sd <- days$depth.mean / 5
  html <- report_groups(days, folder, 3, cluster_palette(3), "default")
  expect_match(html[1], "<h2>Differences between groups</h2>", fixed = TRUE)
  expect_true(any(grepl("<h3>By sex</h3>", html, fixed = TRUE)))
  expect_true(any(grepl("Use of the clusters (PERMANOVA)", html, fixed = TRUE)))
  expect_null(report_groups(days, new_folder(), 3, cluster_palette(3), "default"))

  text <- group_methods(c("sex", "site"))
  expect_match(text, "by sex and site", fixed = TRUE)
  expect_match(text, "PERMANOVA; Anderson 2001", fixed = TRUE)
  expect_match(text, "daily mean, standard deviation and maximum depth", fixed = TRUE)
  expect_no_match(group_methods("sex", variables = character()), "one-way analysis", fixed = TRUE)
})
