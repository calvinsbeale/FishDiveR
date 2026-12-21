#' Differences between groups of tags
#'
#' `compare_groups` tests whether groups of tagged animals, such as females
#' and males, sites or seasons, use the clusters differently and differ in
#' their daily statistics, with each tag as the unit.
#'
#' @details
#' Days of the same animal aren't independent: an animal often keeps a
#' behaviour for several days, and its days are more alike than those of
#' different animals. Testing groups with each day as the unit treats a few
#' animals as many and finds differences too often. Here each tag counts
#' once: its percentage of days in each cluster, and its mean of each daily
#' statistic.
#'
#' **Cluster use.** The difference between groups in the tags' percentages of
#' days in each cluster is tested by permutational multivariate analysis of
#' variance (PERMANOVA; Anderson 2001) on the Bray-Curtis dissimilarity
#' between tags, which for percentages is half the summed absolute
#' differences: 0 for two tags that use the clusters alike, 1 for two that
#' share none. Its pseudo-F compares the dissimilarity between groups with
#' that within them, and R squared is the share of the dissimilarity between
#' groups.
#'
#' **Daily statistics.** For each statistic in `variables`, the tags' means
#' are compared by a one-way analysis of variance (F, and R squared, the
#' share of their variance between groups).
#'
#' **p-values.** Each p-value is the share of ways of dividing the tags into
#' groups of the same sizes that give a statistic as high as the real groups.
#' Where there are up to 10,000 ways, all of them are used, and the p-value is
#' exact; otherwise `n_perm` random ones. With few tags there are few ways,
#' so p can't be small however different the groups are: with 3 tags in each
#' of 2 groups there are 20 ways, and swapping the two groups' names gives
#' the same statistic, so the smallest p is 0.1. The smallest p each test
#' could give is in `min_p`.
#'
#' Like [individual_consistency()], this describes the clusters: it doesn't
#' change them. Tags with fewer than `min_days` days with a cluster, or
#' without a group, are left out.
#'
#' @references
#' Anderson, M. J. (2001). A new method for non-parametric multivariate
#' analysis of variance. Austral Ecology, 26, 32-46.
#'
#' @inheritParams individual_consistency
#' @param groups The group of each tag: a data frame with a 'tag_ID' column
#'   and a column for each way of grouping the tags (e.g. 'sex' and 'site'),
#'   such as 'tag_groups.csv' in a project folder, or a vector of groups named
#'   by tag ID. Tags with no group (NA or empty) are left out.
#' @param by The column of `groups` to compare, if it has more than one.
#' @param variables The daily statistics (columns of `results`) to compare. By
#'   default the mean, standard deviation and maximum depth, the mean absolute
#'   vertical speed and the proportion of time near the surface, of those in
#'   `results`. NULL or an empty vector compares none.
#' @param n_perm The number of random divisions of the tags into groups, where
#'   there are more than 10,000 (default 999).
#' @param output Logical. If TRUE, the results are saved as csv files in
#'   `output_folder`: 'Group_tags_by_k=k.csv', 'Group_summary_by_k=k.csv' and
#'   'Group_tests_by_k=k.csv', where by is the grouping. Defaults to FALSE.
#'
#' @returns A list of:
#'   * tags: one row per tag: 'tag_ID', 'group', 'days', the percentage of its
#'     days in each cluster ('cluster_1', 'cluster_2', ...) and its mean of
#'     each statistic in `variables`.
#'   * groups: one row per group: 'group', 'tags', 'days', and the mean of
#'     its tags' percentages and means.
#'   * tests: one row for the clusters and one per statistic: 'test',
#'     'tags', 'statistic' (pseudo-F for the clusters, F for the statistics),
#'     'r2', 'p', 'min_p' (the smallest p the test could give) and 'exact'
#'     (whether every division of the tags was used).
#'   * left_out: the tags left out, with the reason.
#'   * settings: by, k, n_perm, min_days, seed, whether the results are
#'     windows, and the variables.
#'
#' @seealso [plot_compare_groups()] to plot it.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' # The example has one tag: each pair of days stands in for a tag
#' results$tag_ID <- paste0("tag_", rep(1:5, each = 2))
#' groups <- data.frame(tag_ID = paste0("tag_", 1:5), site = c("A", "A", "A", "B", "B"))
#' comparison <- compare_groups(results, groups, min_days = 2)
#' comparison$groups
#' comparison$tests
compare_groups <- function(results,
                           groups,
                           by = NULL,
                           k = NULL,
                           variables = c("depth.mean", "depth.sd", "depth.max", "mean.abs_vv", "surface_proportion"),
                           n_perm = 999,
                           min_days = 5,
                           seed = NULL,
                           output = FALSE,
                           output_folder = NULL) {
  if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
    stop("results must be a results table from results_table(), with 'tag_ID', 'date_only' and 'cluster' columns.")
  }
  if (!is.numeric(n_perm) || length(n_perm) != 1 || is.na(n_perm) || n_perm < 19 || n_perm != floor(n_perm)) {
    stop("n_perm must be a whole number of at least 19, e.g. 999.")
  }
  if (!is.numeric(min_days) || length(min_days) != 1 || is.na(min_days) || min_days < 1 || min_days != floor(min_days)) {
    stop("min_days must be a whole number of days of 1 or more.")
  }
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  tag_group <- group_of_tags(groups, by)
  by <- attr(tag_group, "by")
  results <- as.data.frame(results)
  results <- results[!is.na(results$cluster), , drop = FALSE]
  if (nrow(results) == 0) stop("results has no days with a cluster.")
  if (is.null(k)) k <- max(results$cluster)
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < max(results$cluster)) {
    stop("k must be the number of clusters, at least the highest cluster number in results.")
  }
  variables <- check_variables(results, variables)
  windowed <- "window" %in% names(results) && !all(is.na(results$window))
  if (!is.null(seed)) set.seed(seed)

  # Tags with enough days and a group
  results$tag_ID <- as.character(results$tag_ID)
  days <- table(results$tag_ID)
  short <- names(days)[days < min_days]
  no_group <- setdiff(names(days), c(short, names(tag_group)))
  left_out <- data.frame(
    tag_ID = c(short, no_group),
    reason = c(rep(paste("fewer than", min_days, if (windowed) "windows" else "days"), length(short)), rep("no group", length(no_group))),
    stringsAsFactors = FALSE
  )
  results <- results[!results$tag_ID %in% left_out$tag_ID, , drop = FALSE]
  tags <- sort(unique(results$tag_ID))
  group <- unname(tag_group[tags])
  group_names <- sort(unique(group))
  if (length(group_names) < 2) {
    stop("Comparing groups needs tags in at least 2 groups, each tag with at least ", min_days, " days with a cluster.")
  }
  if (length(tags) <= length(group_names)) {
    stop("Comparing groups needs more tags than groups: at least one group with 2 or more tags.")
  }

  tag <- factor(results$tag_ID, levels = tags)
  counts <- unclass(table(tag, factor(results$cluster, levels = seq_len(k))))
  n <- rowSums(counts)
  pct <- 100 * counts / n

  tag_table <- data.frame(tag_ID = tags, group = group, days = as.numeric(n), stringsAsFactors = FALSE)
  for (j in seq_len(k)) tag_table[[paste0("cluster_", j)]] <- as.numeric(pct[, j])
  for (v in variables) {
    means <- tapply(results[[v]], tag, function(x) mean(x[is.finite(x)]))
    tag_table[[v]] <- ifelse(is.nan(means), NA_real_, as.numeric(means))
  }
  rownames(tag_table) <- NULL

  summary_cols <- c(paste0("cluster_", seq_len(k)), variables)
  group_table <- do.call(rbind, lapply(group_names, function(g) {
    rows <- tag_table[tag_table$group == g, , drop = FALSE]
    out <- data.frame(group = g, tags = nrow(rows), days = sum(rows$days), stringsAsFactors = FALSE)
    for (col in summary_cols) out[[col]] <- mean(rows[[col]], na.rm = TRUE)
    out
  }))
  group_table[summary_cols] <- lapply(group_table[summary_cols], function(x) ifelse(is.nan(x), NA_real_, x))

  # The tests, with each tag as the unit
  props <- pct / 100
  bray_curtis <- as.matrix(stats::dist(props, method = "manhattan")) / 2
  tests <- list(permutation_test(bray_curtis^2, group, n_perm, "clusters"))
  for (v in variables) {
    x <- tag_table[[v]]
    ok <- is.finite(x)
    tests[[length(tests) + 1]] <- if (length(unique(group[ok])) < 2 || sum(ok) <= length(unique(group[ok]))) {
      data.frame(test = v, tags = sum(ok), statistic = NA_real_, r2 = NA_real_, p = NA_real_, min_p = NA_real_, exact = NA, stringsAsFactors = FALSE)
    } else {
      permutation_test(outer(x[ok], x[ok], "-")^2, group[ok], n_perm, v)
    }
  }
  tests <- do.call(rbind, tests)
  rownames(tests) <- NULL

  settings <- list(by = by, k = k, n_perm = n_perm, min_days = min_days, seed = seed, windowed = windowed, variables = variables)
  out <- list(tags = tag_table, groups = group_table, tests = tests, left_out = left_out, settings = settings)

  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    name <- gsub("[^A-Za-z0-9_.-]", "_", by)
    utils::write.csv(tag_table, file.path(output_folder, paste0("Group_tags_", name, "_k=", k, ".csv")), row.names = FALSE)
    utils::write.csv(group_table, file.path(output_folder, paste0("Group_summary_", name, "_k=", k, ".csv")), row.names = FALSE)
    utils::write.csv(tests, file.path(output_folder, paste0("Group_tests_", name, "_k=", k, ".csv")), row.names = FALSE)
  }
  out
}

#' The group of each tag, as a vector named by tag ID, from a data frame of
#' tag_ID and groupings or a named vector. Tags without a group are dropped.
#' @noRd
group_of_tags <- function(groups, by = NULL) {
  if (is.data.frame(groups)) {
    if (!"tag_ID" %in% names(groups)) stop("groups must have a 'tag_ID' column and a column of groups.")
    groupings <- setdiff(names(groups), "tag_ID")
    if (length(groupings) == 0) stop("groups has no column of groups besides 'tag_ID'.")
    if (is.null(by)) {
      if (length(groupings) > 1) stop("groups has several groupings: choose one with by, e.g. by = \"", groupings[1], "\".")
      by <- groupings
    }
    if (!is.character(by) || length(by) != 1 || !by %in% groupings) {
      stop("by must be one of the columns of groups: ", paste(groupings, collapse = ", "), ".")
    }
    tag_ids <- trimws(as.character(groups$tag_ID))
    values <- groups[[by]]
  } else if (is.atomic(groups) && !is.null(names(groups))) {
    if (is.null(by)) by <- "group"
    tag_ids <- trimws(names(groups))
    values <- groups
  } else {
    stop("groups must be a data frame with 'tag_ID' and a column of groups, or a vector of groups named by tag ID.")
  }
  values <- trimws(as.character(values))
  keep <- !is.na(tag_ids) & nzchar(tag_ids) & !is.na(values) & nzchar(values)
  dup <- duplicated(tag_ids[keep])
  if (any(dup)) stop("groups has more than one row for tag(s): ", paste(unique(tag_ids[keep][dup]), collapse = ", "), ".")
  out <- stats::setNames(values[keep], tag_ids[keep])
  attr(out, "by") <- by
  out
}

#' The variables of results to describe: the default ones in results, or
#' those asked for, which must be numeric columns of results
#' @noRd
check_variables <- function(results, variables) {
  variables <- if (is.null(variables)) character() else as.character(variables)
  missing_vars <- setdiff(variables, names(results))
  if (length(missing_vars) > 0) {
    default <- c("depth.mean", "depth.sd", "depth.max", "mean.abs_vv", "surface_proportion")
    if (identical(variables, default)) {
      variables <- intersect(variables, names(results))
    } else {
      stop("variables not in results: ", paste(missing_vars, collapse = ", "), ".")
    }
  }
  not_numeric <- variables[!vapply(results[variables], is.numeric, logical(1))]
  if (length(not_numeric) > 0) stop("variables must be numeric columns of results: ", paste(not_numeric, collapse = ", "), ".")
  variables
}

#' Pseudo-F and R squared between groups from a matrix of squared distances
#' (Anderson 2001). With squared differences of one variable, this is the
#' one-way analysis of variance's F.
#' @noRd
pseudo_f <- function(d2, group) {
  N <- length(group)
  a <- length(unique(group))
  ss_total <- sum(d2[upper.tri(d2)]) / N
  ss_within <- sum(vapply(split(seq_len(N), group), function(i) {
    m <- d2[i, i, drop = FALSE]
    sum(m[upper.tri(m)]) / length(i)
  }, numeric(1)))
  ss_among <- ss_total - ss_within
  if (ss_total <= 0) return(c(f = NA_real_, r2 = NA_real_))
  f <- if (ss_within <= 0) Inf else (ss_among / (a - 1)) / (ss_within / (N - a))
  c(f = max(f, 0), r2 = max(ss_among / ss_total, 0))
}

#' The ways of dividing n tags into groups of the given sizes: a matrix with
#' one row per way and the group number of each tag
#' @noRd
all_divisions <- function(sizes) {
  divide <- function(n, g) {
    if (g == length(sizes)) return(matrix(g, 1, n))
    picks <- utils::combn(n, sizes[g])
    do.call(rbind, lapply(seq_len(ncol(picks)), function(j) {
      chosen <- picks[, j]
      rest <- divide(n - sizes[g], g + 1)
      block <- matrix(0L, nrow(rest), n)
      block[, chosen] <- g
      block[, -chosen] <- rest
      block
    }))
  }
  divide(sum(sizes), 1)
}

#' A permutation test of the difference between groups, from a matrix of
#' squared distances between tags: all divisions of the tags into groups of
#' the same sizes where there are up to 10,000, otherwise n_perm random ones
#' @noRd
permutation_test <- function(d2, group, n_perm, test) {
  observed <- pseudo_f(d2, group)
  if (is.na(observed[["f"]])) {
    return(data.frame(test = test, tags = length(group), statistic = NA_real_, r2 = NA_real_, p = NA_real_, min_p = NA_real_, exact = NA, stringsAsFactors = FALSE))
  }
  code <- as.integer(factor(group))
  sizes <- tabulate(code)
  ways <- exp(lfactorial(sum(sizes)) - sum(lfactorial(sizes)))
  exact <- ways <= 10000
  # Ways that give the same division of the tags, by swapping the names of
  # groups of the same size
  same <- prod(factorial(table(sizes)))
  # As high as the real groups, allowing for rounding
  tol <- if (is.finite(observed[["f"]])) 1e-10 * max(1, abs(observed[["f"]])) else 0
  if (exact) {
    divisions <- all_divisions(sizes)
    f <- apply(divisions, 1, function(g) pseudo_f(d2, g)[["f"]])
    p <- mean(f >= observed[["f"]] - tol)
    min_p <- same / nrow(divisions)
  } else {
    f <- vapply(seq_len(n_perm), function(i) pseudo_f(d2, sample(code))[["f"]], numeric(1))
    p <- (sum(f >= observed[["f"]] - tol) + 1) / (n_perm + 1)
    min_p <- max(1 / (n_perm + 1), same / ways)
  }
  data.frame(
    test = test, tags = length(group), statistic = observed[["f"]], r2 = observed[["r2"]], p = p, min_p = min_p,
    exact = exact, stringsAsFactors = FALSE
  )
}

#' Plot the differences between groups of tags
#'
#' `plot_compare_groups` shows the result of [compare_groups()]: the mean
#' percentage of each group's tags' days in each cluster, or each tag's mean
#' of the daily statistics by group.
#'
#' @param comparison The result of [compare_groups()].
#' @param type "clusters" (the default) for each group's use of the clusters,
#'   or "statistics" for each tag's mean of the daily statistics, with the
#'   group means.
#' @param palette The cluster colours: "default" or "colourblind".
#'
#' @returns A ggplot.
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' results$tag_ID <- paste0("tag_", rep(1:5, each = 2))
#' groups <- data.frame(tag_ID = paste0("tag_", 1:5), site = c("A", "A", "A", "B", "B"))
#' comparison <- compare_groups(results, groups, min_days = 2)
#' plot_compare_groups(comparison)
#' plot_compare_groups(comparison, type = "statistics")
plot_compare_groups <- function(comparison, type = c("clusters", "statistics"), palette = "default") {
  if (!is.list(comparison) || !all(c("tags", "groups", "tests", "settings") %in% names(comparison))) {
    stop("comparison must be the result of compare_groups().")
  }
  type <- match.arg(type)
  s <- comparison$settings
  tests <- comparison$tests
  r2 <- paste0("R", intToUtf8(178))
  groups <- comparison$groups
  labels <- paste0(groups$group, "\n(", groups$tags, ifelse(groups$tags == 1, " tag)", " tags)"))
  if (type == "clusters") {
    k <- s$k
    cols <- paste0("cluster_", seq_len(k))
    long <- data.frame(
      group = factor(rep(labels, each = k), levels = labels),
      cluster = factor(rep(seq_len(k), nrow(groups)), levels = rev(seq_len(k))),
      pct = as.vector(t(as.matrix(groups[cols])))
    )
    t1 <- tests[tests$test == "clusters", ]
    ggplot2::ggplot(long, ggplot2::aes(x = group, y = pct, fill = cluster)) +
      ggplot2::geom_col(width = 0.7) +
      ggplot2::scale_fill_manual(values = stats::setNames(cluster_palette(k, palette), seq_len(k)), breaks = seq_len(k), name = "Cluster") +
      ggplot2::scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 100.5), expand = c(0, 0)) +
      ggplot2::labs(
        x = s$by, y = paste0(if (isTRUE(s$windowed)) "Windows" else "Days", " (%, mean of the tags)"),
        title = paste("Clusters by", s$by),
        subtitle = paste0(
          "Each bar: the mean of its tags' percentages\n",
          "Difference between groups: pseudo-F ", format_f(t1$statistic), ", ", r2, " ", sprintf("%.2f", t1$r2),
          ", p = ", format_p(t1$p), min_p_note(t1$min_p)
        )
      ) +
      ggplot2::theme_bw()
  } else {
    variables <- s$variables
    if (length(variables) == 0) stop("comparison has no daily statistics: compare_groups() was run with no variables.")
    tags <- comparison$tags
    facet <- vapply(variables, function(v) {
      t1 <- tests[tests$test == v, ]
      paste0(v, "\nF ", format_f(t1$statistic), ", p = ", format_p(t1$p))
    }, character(1))
    group_label <- stats::setNames(labels, groups$group)
    long <- data.frame(
      variable = factor(rep(facet, each = nrow(tags)), levels = facet),
      group = factor(rep(group_label[tags$group], length(variables)), levels = labels),
      value = unlist(tags[variables], use.names = FALSE)
    )
    long <- long[is.finite(long$value), , drop = FALSE]
    means <- stats::aggregate(value ~ variable + group, data = long, FUN = mean)
    ggplot2::ggplot(long, ggplot2::aes(x = group, y = value)) +
      ggplot2::geom_crossbar(data = means, ggplot2::aes(ymin = value, ymax = value), width = 0.5, colour = "grey40") +
      ggplot2::geom_point(position = ggplot2::position_jitter(width = 0.08, height = 0, seed = 1), size = 2, alpha = 0.8) +
      ggplot2::facet_wrap(~variable, scales = "free_y") +
      ggplot2::labs(
        x = s$by, y = "Mean of each tag",
        title = paste("Daily statistics by", s$by),
        subtitle = paste0("Points: each tag's mean; lines: the mean of the group's tags", min_p_note(min(tests$min_p, na.rm = TRUE)))
      ) +
      ggplot2::theme_bw()
  }
}

#' An F or pseudo-F as text
#' @noRd
format_f <- function(f) if (is.na(f)) "NA" else if (is.infinite(f)) "infinite" else sprintf("%.2f", f)

#' A line on the smallest p the tests could give, when it is above 0.05
#' @noRd
min_p_note <- function(min_p) {
  if (isTRUE(is.finite(min_p) && min_p > 0.05)) paste0("\nWith so few tags, p can't be below ", format_p(min_p)) else ""
}

#' The project's groups of tags, from tag_groups.csv, and the groupings with
#' at least 2 groups among tag_vector and more tags than groups. NULL without
#' the file or such a grouping.
#' @noRd
read_tag_groups <- function(data_folder, tag_vector = NULL) {
  file <- file.path(data_folder, "tag_groups.csv")
  if (!file.exists(file)) return(NULL)
  groups <- tryCatch(
    utils::read.csv(file, colClasses = "character", na.strings = c("", "NA"), check.names = FALSE),
    error = function(e) NULL
  )
  if (is.null(groups) || !"tag_ID" %in% names(groups)) return(NULL)
  groups$tag_ID <- trimws(groups$tag_ID)
  usable <- Filter(function(by) {
    rows <- if (is.null(tag_vector)) groups else groups[groups$tag_ID %in% tag_vector, , drop = FALSE]
    values <- trimws(rows[[by]])
    values <- values[!is.na(values) & nzchar(values)]
    length(unique(values)) >= 2 && length(values) > length(unique(values))
  }, setdiff(names(groups), "tag_ID"))
  if (length(usable) == 0) return(NULL)
  attr(groups, "groupings") <- usable
  groups
}

#' The methods text on differences between groups of tags. by: the
#' groupings; variables: the daily statistics compared, NULL for the default
#' ones, or none
#' @noRd
group_methods <- function(by, windowed = FALSE, n_perm = 999, min_days = 5, variables = NULL) {
  unit <- if (windowed) "windows" else "days"
  compared <- if (is.null(variables)) {
    "the daily mean, standard deviation and maximum depth, mean absolute vertical speed and proportion of time near the surface"
  } else if (length(variables) > 0) {
    and_list(variables)
  }
  paste0(
    "Differences between groups of tags (by ", and_list(by), ") were tested with each tag as the unit, as ", unit,
    " of the same animal aren't independent, for tags with at least ", min_days, " ", unit, " with a cluster. ",
    "Differences in the use of the clusters were tested by permutational multivariate analysis of variance ",
    "(PERMANOVA; Anderson 2001) on the Bray-Curtis dissimilarities between the tags' percentages of ", unit, " in each cluster",
    if (!is.null(compared)) paste0(", and differences in ", compared, " by one-way analysis of variance of each tag's mean") else "",
    ". p-values came from dividing the tags into groups of the same sizes in every possible way where there were up to 10,000 ",
    "ways, otherwise in ", format(n_perm, big.mark = ","), " random ways."
  )
}
