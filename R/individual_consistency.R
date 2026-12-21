#' Consistency between individuals
#'
#' `individual_consistency` describes how the tagged animals differ from each
#' other: whether each one spends its days in the clusters as the animals do
#' together, or specialises in some of them, and how consistently they differ
#' in their daily statistics.
#'
#' @details
#' **Cluster use.** Each tag's use of the clusters is compared with all tags
#' together by its proportional similarity index (Bolnick et al. 2002):
#' \deqn{PS_i = 1 - 0.5 \sum_j |p_{ij} - q_j|}{PSi = 1 - 0.5 sum(|p_ij - q_j|)}
#' where \eqn{p_{ij}}{p_ij} is the proportion of tag i's days in cluster j and
#' \eqn{q_j}{q_j} that of all tags' days. PSi is 1 for a tag that uses the
#' clusters as all tags do, and near 0 for one that uses clusters the others
#' rarely use. The mean of the tags' PSi, IS, is low when the animals
#' specialise. Cramér's V measures how strongly the cluster depends on the tag,
#' from 0 (not at all) to 1 (each tag has its own clusters).
#'
#' **Testing them.** Tags with few days have a low PSi by chance, so each
#' value is compared with `n_sim` simulations in which every tag has its
#' number of days but the clusters of all tags together. Days in a row aren't
#' independent: an animal often keeps a behaviour for several days. The
#' default `null = "markov"` keeps this: each simulated tag's days follow each
#' other with the chances of each cluster after each other cluster, from all
#' tags together (see [cluster_sequences()]). `null = "independent"` draws
#' each day independently, as in Bolnick et al. (2002), which finds
#' differences between animals too often when behaviours last several days.
#' The p-values are the share of simulations with a PSi or IS as low, or a
#' Cramér's V as high, as the tags'. What can be shown depends on how often
#' the animals change behaviour, not only on how many days they were tagged:
#' two animals that each change cluster once in a month can't be told apart
#' from chance, however different their months look.
#'
#' **Repeatability.** For each daily statistic in `variables`, the
#' repeatability is the share of its variance that is between tags rather
#' than between days of the same tag, from a one-way analysis of variance
#' (Lessells & Boag 1987; Nakagawa & Schielzeth 2010): 0 when the tags don't
#' differ, 1 when each tag's days are all alike. Its 95\% confidence interval
#' comes from resampling the tags (with at least 5 tags), as days of the same
#' tag aren't independent.
#'
#' Like the cluster sequences, this describes the clusters: it doesn't change
#' them. Tags with fewer than `min_days` days with a cluster are left out.
#'
#' @references
#' Bolnick, D. I., Yang, L. H., Fordyce, J. A., Davis, J. M. & Svanbäck, R.
#' (2002). Measuring individual-level resource specialization. Ecology, 83,
#' 2936-2941.
#'
#' Lessells, C. M. & Boag, P. T. (1987). Unrepeatable repeatabilities: a
#' common mistake. The Auk, 104, 116-121.
#'
#' Nakagawa, S. & Schielzeth, H. (2010). Repeatability for Gaussian and
#' non-Gaussian data: a practical guide for biologists. Biological Reviews,
#' 85, 935-956.
#'
#' @param results A results table from [results_table()], or a data frame of
#'   'tag_ID', 'date_only', 'cluster' and, for windows, 'window', with the
#'   daily statistics in `variables`.
#' @param data_folder Optional. The folder of the tags' outputs, for the order
#'   of the days (or windows) from each tag's archive (see
#'   [cluster_sequences()]). Needed for windows with `null = "markov"`.
#' @param k Optional. The number of clusters; by default the highest cluster
#'   number in `results`.
#' @param variables The daily statistics (columns of `results`) whose
#'   repeatability is measured. By default the mean, standard deviation and
#'   maximum depth, the mean absolute vertical speed and the proportion of
#'   time near the surface, of those in `results`. NULL or an empty vector
#'   measures none.
#' @param null "markov" (the default) or "independent": how the simulated
#'   days follow each other (see Details).
#' @param n_sim The number of simulations (default 999).
#' @param min_days The fewest days with a cluster a tag needs (default 5).
#' @param seed Optional. A random seed, for repeatable results.
#' @param output Logical. If TRUE, the results are saved as csv files in
#'   `output_folder`: 'Individual_clusters_k=k.csv',
#'   'Individual_consistency_k=k.csv' and, with variables,
#'   'Individual_repeatability_k=k.csv'. Defaults to FALSE.
#' @param output_folder The folder to save the csv files in, if
#'   `output = TRUE`.
#'
#' @returns A list of:
#'   * tags: one row per tag: 'tag_ID', 'days', the percentage of its days in
#'     each cluster ('cluster_1', 'cluster_2', ...), 'clusters_used', 'psi'
#'     (its PSi), 'psi_expected' (the mean PSi of the simulations) and 'psi_p'.
#'   * summary: one row: 'tags', 'days', 'is' (IS), 'is_expected', 'is_p',
#'     'cramers_v', 'cramers_v_expected' and 'cramers_v_p'.
#'   * repeatability: one row per variable: 'variable', 'tags', 'days', 'r'
#'     and its 95\% confidence interval, 'r_lower' and 'r_upper' (NA with
#'     fewer than 5 tags).
#'   * left_out: the tags left out for too few days.
#'   * settings: k, null, n_sim, min_days, seed, whether the results are
#'     windows, and whether the order came from the archives.
#'
#' @seealso [plot_individual_consistency()] to plot it.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' # The example has one tag: its first and last five days stand in for two
#' results$tag_ID[6:10] <- "data_2"
#' consistency <- individual_consistency(results, min_days = 3, n_sim = 199, seed = 1)
#' consistency$tags
#' consistency$summary
individual_consistency <- function(results,
                                   data_folder = NULL,
                                   k = NULL,
                                   variables = c("depth.mean", "depth.sd", "depth.max", "mean.abs_vv", "surface_proportion"),
                                   null = c("markov", "independent"),
                                   n_sim = 999,
                                   min_days = 5,
                                   seed = NULL,
                                   output = FALSE,
                                   output_folder = NULL) {
  if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
    stop("results must be a results table from results_table(), with 'tag_ID', 'date_only' and 'cluster' columns.")
  }
  null <- match.arg(null)
  if (!is.numeric(n_sim) || length(n_sim) != 1 || is.na(n_sim) || n_sim < 19 || n_sim != floor(n_sim)) {
    stop("n_sim must be a whole number of simulations of at least 19, e.g. 999.")
  }
  if (!is.numeric(min_days) || length(min_days) != 1 || is.na(min_days) || min_days < 1 || min_days != floor(min_days)) {
    stop("min_days must be a whole number of days of 1 or more.")
  }
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  results <- as.data.frame(results)
  results <- results[!is.na(results$cluster), , drop = FALSE]
  if (nrow(results) == 0) stop("results has no days with a cluster.")
  if (is.null(k)) k <- max(results$cluster)
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < max(results$cluster)) {
    stop("k must be the number of clusters, at least the highest cluster number in results.")
  }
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
  windowed <- "window" %in% names(results) && !all(is.na(results$window))
  if (windowed && null == "markov" && is.null(data_folder)) {
    stop("For windows, give data_folder for the order of the windows, or use null = \"independent\".")
  }
  if (!is.null(seed)) set.seed(seed)

  # Tags with enough days
  results$tag_ID <- as.character(results$tag_ID)
  days <- table(results$tag_ID)
  left_out <- names(days)[days < min_days]
  results <- results[!results$tag_ID %in% left_out, , drop = FALSE]
  tags <- sort(unique(results$tag_ID))
  if (length(tags) < 2) {
    stop("Consistency between individuals needs at least 2 tags with at least ", min_days, " days with a cluster.")
  }
  tag <- factor(results$tag_ID, levels = tags)
  counts <- unclass(table(tag, factor(results$cluster, levels = seq_len(k))))
  n <- rowSums(counts)

  observed <- similarity(counts)

  # The simulations: each tag's days, from all tags' clusters together
  q <- colSums(counts) / sum(counts)
  order_from_archive <- FALSE
  sims <- if (null == "independent") {
    lapply(n, function(m) t(stats::rmultinom(n_sim, m, q)))
  } else {
    seqs <- cluster_sequences(results, data_folder = data_folder, k = k)
    order_from_archive <- isTRUE(seqs$settings$from_archive)
    P <- seqs$transitions
    P <- P / ifelse(rowSums(P) > 0, rowSums(P), 1)
    # A cluster never followed by another day: its next day from all days
    empty <- rowSums(P) == 0
    if (any(empty)) P[empty, ] <- matrix(q, nrow = sum(empty), ncol = k, byrow = TRUE)
    lapply(n, function(m) markov_counts(m, P, q, n_sim))
  }
  sim <- lapply(seq_len(n_sim), function(s) similarity(t(vapply(sims, function(x) x[s, ], numeric(k)))))
  sim_psi <- do.call(rbind, lapply(sim, `[[`, "psi"))
  sim_is <- vapply(sim, `[[`, numeric(1), "is")
  sim_v <- vapply(sim, `[[`, numeric(1), "v")
  p_low <- function(sims, obs) (sum(sims <= obs + 1e-12) + 1) / (length(sims) + 1)
  p_high <- function(sims, obs) (sum(sims >= obs - 1e-12) + 1) / (length(sims) + 1)

  pct <- 100 * counts / n
  tag_table <- data.frame(tag_ID = tags, days = as.numeric(n), stringsAsFactors = FALSE)
  for (j in seq_len(k)) tag_table[[paste0("cluster_", j)]] <- as.numeric(pct[, j])
  tag_table$clusters_used <- rowSums(counts > 0)
  tag_table$psi <- observed$psi
  tag_table$psi_expected <- colMeans(sim_psi)
  tag_table$psi_p <- vapply(seq_along(tags), function(i) p_low(sim_psi[, i], observed$psi[i]), numeric(1))
  rownames(tag_table) <- NULL

  summary <- data.frame(
    tags = length(tags), days = sum(n),
    is = observed$is, is_expected = mean(sim_is), is_p = p_low(sim_is, observed$is),
    cramers_v = observed$v, cramers_v_expected = mean(sim_v), cramers_v_p = p_high(sim_v, observed$v)
  )

  repeatability <- do.call(rbind, lapply(variables, function(v) {
    x <- results[[v]]
    ok <- is.finite(x)
    r <- anova_repeatability(x[ok], results$tag_ID[ok])
    ci <- c(NA_real_, NA_real_)
    groups <- unique(results$tag_ID[ok])
    if (!is.na(r) && length(groups) >= 5) {
      by_tag <- split(x[ok], results$tag_ID[ok])
      boot <- vapply(seq_len(n_sim), function(s) {
        pick <- sample(length(by_tag), replace = TRUE)
        anova_repeatability(unlist(by_tag[pick], use.names = FALSE), rep(seq_along(pick), lengths(by_tag[pick])))
      }, numeric(1))
      ci <- stats::quantile(boot, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
    }
    data.frame(variable = v, tags = length(groups), days = sum(ok), r = r, r_lower = ci[1], r_upper = ci[2], stringsAsFactors = FALSE)
  }))
  if (is.null(repeatability)) {
    repeatability <- data.frame(variable = character(), tags = numeric(), days = numeric(), r = numeric(), r_lower = numeric(), r_upper = numeric())
  }

  settings <- list(
    k = k, null = null, n_sim = n_sim, min_days = min_days, seed = seed, windowed = windowed,
    from_archive = order_from_archive, variables = variables
  )
  out <- list(tags = tag_table, summary = summary, repeatability = repeatability, left_out = left_out, settings = settings)

  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(tag_table, file.path(output_folder, paste0("Individual_clusters_k=", k, ".csv")), row.names = FALSE)
    utils::write.csv(summary, file.path(output_folder, paste0("Individual_consistency_k=", k, ".csv")), row.names = FALSE)
    if (nrow(repeatability) > 0) {
      utils::write.csv(repeatability, file.path(output_folder, paste0("Individual_repeatability_k=", k, ".csv")), row.names = FALSE)
    }
  }
  out
}

#' PSi of each row of a tags x clusters table of counts, their mean (IS) and
#' Cramer's V
#' @noRd
similarity <- function(counts) {
  n <- rowSums(counts)
  q <- colSums(counts) / sum(counts)
  p <- counts / n
  psi <- 1 - 0.5 * rowSums(abs(sweep(p, 2, q)))
  used <- colSums(counts) > 0
  v <- if (sum(used) < 2) {
    0
  } else {
    obs <- counts[, used, drop = FALSE]
    expected <- outer(n, colSums(obs)) / sum(obs)
    chi2 <- sum((obs - expected)^2 / expected)
    sqrt(chi2 / (sum(obs) * (min(nrow(obs), ncol(obs)) - 1)))
  }
  list(psi = unname(psi), is = mean(psi), v = v)
}

#' Counts of each cluster in n_sim simulated sequences of m days, each
#' starting from the proportions q and following the transition chances P
#' @noRd
markov_counts <- function(m, P, q, n_sim) {
  k <- length(q)
  cum_P <- t(apply(P, 1, cumsum))
  cum_q <- cumsum(q)
  counts <- matrix(0, n_sim, k)
  state <- findInterval(stats::runif(n_sim), cum_q) + 1L
  state <- pmin(state, k)
  idx <- cbind(seq_len(n_sim), state)
  counts[idx] <- counts[idx] + 1
  if (m > 1) {
    for (d in 2:m) {
      u <- stats::runif(n_sim)
      state <- pmin(rowSums(u >= cum_P[state, , drop = FALSE]) + 1L, k)
      idx <- cbind(seq_len(n_sim), state)
      counts[idx] <- counts[idx] + 1
    }
  }
  counts
}

#' The repeatability of x between groups, from a one-way analysis of
#' variance (Lessells & Boag 1987), at least 0, or NA without 2 groups of 2
#' @noRd
anova_repeatability <- function(x, group) {
  group <- as.character(group)
  sizes <- table(group)
  keep <- group %in% names(sizes)[sizes >= 2]
  x <- x[keep]
  group <- group[keep]
  sizes <- table(group)
  a <- length(sizes)
  N <- length(x)
  if (a < 2 || N - a < 1) return(NA_real_)
  means <- tapply(x, group, mean)
  ms_among <- sum(sizes * (means[names(sizes)] - mean(x))^2) / (a - 1)
  ms_within <- sum((x - means[group])^2) / (N - a)
  n0 <- (N - sum(sizes^2) / N) / (a - 1)
  s2_among <- (ms_among - ms_within) / n0
  if (ms_within + max(s2_among, 0) == 0) return(NA_real_)
  max(s2_among, 0) / (max(s2_among, 0) + ms_within)
}

#' Plot the consistency between individuals
#'
#' `plot_individual_consistency` shows the percentage of each tag's days in
#' each cluster, next to all tags together, with each tag's proportional
#' similarity index (PSi) above its bar (see [individual_consistency()]).
#'
#' @param consistency The result of [individual_consistency()].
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
#' results$tag_ID[6:10] <- "data_2"
#' consistency <- individual_consistency(results, min_days = 3, n_sim = 199, seed = 1)
#' plot_individual_consistency(consistency)
plot_individual_consistency <- function(consistency, palette = "default") {
  if (!is.list(consistency) || !all(c("tags", "summary", "settings") %in% names(consistency))) {
    stop("consistency must be the result of individual_consistency().")
  }
  tags <- consistency$tags
  k <- consistency$settings$k
  all_tags <- "All tags"
  cols <- paste0("cluster_", seq_len(k))
  totals <- colSums(tags[cols] / 100 * tags$days)
  long <- data.frame(
    tag = rep(c(tags$tag_ID, all_tags), each = k),
    cluster = factor(rep(seq_len(k), nrow(tags) + 1), levels = rev(seq_len(k))),
    pct = c(as.vector(t(as.matrix(tags[cols]))), 100 * totals / sum(totals)),
    stringsAsFactors = FALSE
  )
  long$tag <- factor(long$tag, levels = c(tags$tag_ID, all_tags))
  labels <- data.frame(
    tag = factor(c(tags$tag_ID, all_tags), levels = c(tags$tag_ID, all_tags)),
    text = c(sprintf("%.2f", tags$psi), sprintf("IS %.2f", consistency$summary$is))
  )
  s <- consistency$summary
  p <- ggplot2::ggplot(long, ggplot2::aes(x = tag, y = pct, fill = cluster)) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::geom_text(data = labels, ggplot2::aes(x = tag, y = 104, label = text), inherit.aes = FALSE, size = 3) +
    ggplot2::scale_fill_manual(values = stats::setNames(cluster_palette(k, palette), seq_len(k)), breaks = seq_len(k), name = "Cluster") +
    ggplot2::scale_y_continuous(breaks = seq(0, 100, 25), limits = c(0, 108), expand = c(0, 0)) +
    ggplot2::labs(
      x = NULL, y = paste0(if (isTRUE(consistency$settings$windowed)) "Windows" else "Days", " (%)"),
      title = "Clusters of each tag",
      subtitle = paste0(
        "Above each bar: the tag's PSi (1 = uses the clusters as all tags together)\n",
        "IS ", sprintf("%.2f", s$is), " (", sprintf("%.2f", s$is_expected), " expected by chance, p = ", format_p(s$is_p), "); Cram",
        intToUtf8(233), "r's V ", sprintf("%.2f", s$cramers_v), " (p = ", format_p(s$cramers_v_p), ")"
      )
    ) +
    ggplot2::theme_bw()
  if (nrow(tags) > 8) p <- p + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5))
  p
}

#' A p-value as text
#' @noRd
format_p <- function(p) if (is.na(p)) "NA" else if (p < 0.001) "< 0.001" else trimws(formatC(p, format = "fg", digits = 2))

#' The methods text on consistency between individuals. variables: the
#' daily statistics whose repeatability was measured, NULL for the default
#' ones, or none
#' @noRd
consistency_methods <- function(windowed = FALSE, null = "markov", n_sim = 999, min_days = 5, variables = NULL) {
  unit <- if (windowed) "windows" else "days"
  measured <- if (is.null(variables)) {
    "the daily mean, standard deviation and maximum depth, mean absolute vertical speed and proportion of time near the surface"
  } else if (length(variables) > 0) {
    and_list(variables)
  }
  paste0(
    "Consistency between individuals was described from each tag's ", unit, " in each cluster, for tags with at least ", min_days,
    " ", unit, " with a cluster. Each tag's use of the clusters was compared with that of all tags together by its proportional ",
    "similarity index (PSi; Bolnick et al. 2002), their mean (IS) measured how much the animals specialised, and Cram", intToUtf8(233),
    "r's V how strongly the cluster depended on the tag. Each was compared with ", format(n_sim, big.mark = ","),
    " simulations in which each tag kept its number of ", unit, " ",
    if (null == "markov") {
      paste0(
        "and its ", unit, " followed each other with the chances of each cluster after each other cluster in all tags together, ",
        "so that behaviours lasted about as long as in the records"
      )
    } else {
      paste0("and each of its ", unit, " was drawn independently from the clusters of all tags together")
    },
    ".",
    if (!is.null(measured)) {
      paste0(
        " The repeatability between tags of ", measured, " was the share of their variance between tags, from a one-way ",
        "analysis of variance (Lessells & Boag 1987), with 95% confidence intervals from resampling the tags where there were ",
        "at least 5."
      )
    } else {
      ""
    }
  )
}
