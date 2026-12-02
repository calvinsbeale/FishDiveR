#' Compare two clusterings of the same days
#'
#' `compare_clusters` matches the cluster numbers of one clustering to those
#' of a reference, and measures how well they agree. K-means numbers its
#' clusters at random, so the same behaviour can be cluster 1 in one run and
#' cluster 3 in another. Each cluster is matched to the reference cluster that
#' gives the highest total F1 score over all clusters (as in Beale et al.
#' 2026), found exactly with the Hungarian algorithm.
#'
#' @details
#' Use it to compare any two clusterings of the same days, e.g. k-means on
#' records thinned to a coarser sampling interval with [thin_archive()]
#' against the full records, or two values of k.
#'
#' The F1 score of a cluster is the harmonic mean of its precision and recall
#' against the matched reference cluster: 1 when they hold exactly the same
#' days, 0 when they share none. Accuracy is the proportion of days in the
#' matched cluster. The adjusted Rand index (Hubert and Arabie 1985) needs no
#' matching: 1 for the same clusters, about 0 for chance agreement.
#'
#' @param reference The reference clustering: a k-means result from
#'   [k_clustering()], or a vector of cluster numbers.
#' @param clusters The clustering to compare: a k-means result, or a vector of
#'   cluster numbers for the same days. K-means results are matched by tag and
#'   date where both have them, so days left out of one are left out.
#'
#' @returns A list of class 'cluster_comparison':
#'   * 'mapping' the reference cluster matched to each cluster of
#'     \code{clusters} (named by its own number)
#'   * 'clusters' the cluster numbers of \code{clusters}, renumbered to match
#'     the reference
#'   * 'confusion' the table of days in each reference cluster (rows) and
#'     renumbered cluster (columns)
#'   * 'f1' the F1 score of each reference cluster
#'   * 'accuracy', 'macro_f1' (the mean F1 score) and 'adjusted_rand'
#'   * 'days' the number of days compared
#'
#' @export
#'
#' @examples
#' reference <- c(1, 1, 1, 2, 2, 2, 3, 3, 3)
#' # The same clusters, numbered differently, with one day moved
#' other <- c(2, 2, 2, 3, 3, 1, 1, 1, 1)
#' cmp <- compare_clusters(reference, other)
#' cmp$mapping
#' cmp$f1
#' cmp
compare_clusters <- function(reference, clusters) {
  if (is.list(reference) && is.list(clusters)) {
    days <- matched_days(reference, clusters)
    reference <- days$reference
    clusters <- days$clusters
  } else {
    if (is.list(reference)) reference <- reference$cluster
    if (is.list(clusters)) clusters <- clusters$cluster
  }
  if (length(reference) != length(clusters)) {
    stop("reference and clusters must be for the same days: they have ", length(reference), " and ", length(clusters), " days.")
  }
  keep <- !is.na(reference) & !is.na(clusters)
  reference <- reference[keep]
  clusters <- clusters[keep]
  if (length(reference) == 0) stop("No days to compare.")

  ref_levels <- sort(unique(reference))
  cl_levels <- sort(unique(clusters))
  counts <- table(factor(reference, ref_levels), factor(clusters, cl_levels))
  f1 <- f1_matrix(counts)

  # Match clusters to reference clusters for the highest total F1 score.
  # Clusters beyond the number of reference clusters get new numbers.
  match <- solve_assignment(-t(f1))
  mapping <- integer(length(cl_levels))
  matched <- !is.na(match)
  mapping[matched] <- ref_levels[match[matched]]
  if (any(!matched)) mapping[!matched] <- max(ref_levels) + seq_len(sum(!matched))
  names(mapping) <- cl_levels

  renumbered <- unname(mapping[as.character(clusters)])
  all_levels <- sort(union(ref_levels, mapping))
  confusion <- table(Reference = factor(reference, all_levels), Clusters = factor(renumbered, all_levels))
  f1_scores <- diag(f1_matrix(confusion))[seq_along(ref_levels)]
  names(f1_scores) <- ref_levels

  structure(
    list(
      mapping = mapping,
      clusters = renumbered,
      confusion = confusion,
      f1 = f1_scores,
      accuracy = sum(diag(confusion)) / sum(confusion),
      macro_f1 = mean(f1_scores),
      adjusted_rand = adjusted_rand(reference, clusters),
      days = length(reference)
    ),
    class = "cluster_comparison"
  )
}

#' @export
print.cluster_comparison <- function(x, ...) {
  cat("Comparison of two clusterings of ", x$days, " days\n", sep = "")
  cat("Matched clusters (cluster = reference cluster): ", paste0(names(x$mapping), " = ", x$mapping, collapse = ", "), "\n", sep = "")
  cat("F1 score of each reference cluster: ", paste0(names(x$f1), ": ", format(round(x$f1, 3), nsmall = 3), collapse = ", "), "\n", sep = "")
  cat(
    "Accuracy ", format(round(x$accuracy, 3), nsmall = 3), ", mean F1 ", format(round(x$macro_f1, 3), nsmall = 3),
    ", adjusted Rand index ", format(round(x$adjusted_rand, 3), nsmall = 3), "\n",
    sep = ""
  )
  invisible(x)
}

#' Check how stable the clusters are on resampled days
#'
#' `cluster_stability` runs k-means again on many random subsets of the days
#' and measures how often each cluster is found again. Each run's clusters are
#' matched to the clusters of all the days with [compare_clusters()], so the
#' same behaviour keeps the same number.
#'
#' @details
#' Each resample takes \code{fraction} of the days at random, without
#' replacement, and runs k-means with the same settings. For each cluster it
#' records the F1 score against the matched cluster, and the Jaccard
#' similarity of the cluster's days with the most similar cluster of the run
#' (as in Hennig 2007). Hennig's guide to mean Jaccard similarities: below 0.5
#' the cluster has dissolved; 0.6 to 0.75 shows a pattern, but which days
#' belong to it is uncertain; above 0.75 the cluster is stable, and above 0.85
#' highly stable.
#'
#' Each day's agreement is the proportion of the runs that included it in
#' which it was put in its own cluster. Days with low agreement lie between
#' clusters.
#'
#' Clusters that are stable at one k but split or merge at the next suggest k
#' is too high or too low, so it is worth checking the k values suggested by
#' [select_k()].
#'
#' @inheritParams k_clustering
#' @param kmeans_result Optional. The k-means result of all the days, from
#'   [k_clustering()], to check. If NULL (the default), k-means is run on all
#'   the days first.
#' @param n_resamples The number of resamples. Defaults to 100.
#' @param fraction The proportion of days in each resample. Defaults to 0.8.
#' @param seed Optional. A random seed, for repeatable results.
#'
#' @returns A list of class 'cluster_stability':
#'   * 'clusters' a data frame of each cluster's number of days, mean and
#'     standard deviation of its F1 score and Jaccard similarity over the
#'     runs, and its stability by Hennig's guide
#'   * 'overall' the mean accuracy, mean F1 score and adjusted Rand index over
#'     the runs
#'   * 'days' each day's tag, date, cluster, the number of runs that included
#'     it and the proportion of those in which it was in its own cluster
#'   * 'runs' the scores of each run
#'   * 'settings' the settings used
#'   If \code{output = TRUE}, the tables are saved as csv files, with a plot of
#'   the F1 scores, in the '5_k-means' folder as for [k_clustering()].
#'
#' @references Hennig, C. (2007). Cluster-wise assessment of cluster
#'   stability. Computational Statistics & Data Analysis, 52, 258-271.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#'
#' stability <- cluster_stability(
#'   kmeans_data, k = 3, n_resamples = 10, nstart = 5, seed = 1, output = FALSE
#' )
#' stability
cluster_stability <- function(kmeans_data,
                              k,
                              kmeans_result = NULL,
                              standardise = TRUE,
                              nstart = 50,
                              n_resamples = 100,
                              fraction = 0.8,
                              seed = NULL,
                              output = FALSE,
                              output_folder = NULL,
                              palette = "default",
                              verbose = FALSE) {
  if (!is.data.frame(kmeans_data)) stop("kmeans_data must be a data frame.")
  if (!is.numeric(k) || length(k) != 1 || k < 2) stop("k must be a whole number, 2 or more.")
  if (!is.numeric(n_resamples) || length(n_resamples) != 1 || n_resamples < 1) stop("n_resamples must be 1 or more.")
  if (!is.numeric(fraction) || length(fraction) != 1 || fraction <= 0 || fraction >= 1) stop("fraction must be between 0 and 1.")
  if (!is.numeric(nstart) || length(nstart) != 1 || nstart < 1) stop("nstart must be 1 or more.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  k <- round(k)
  if (!is.null(seed)) set.seed(seed)

  x <- kmeans_matrix(kmeans_data, standardise)
  n <- nrow(x)
  size <- round(fraction * n)
  if (size <= k) stop("Each resample would have ", size, " days, too few for ", k, " clusters.")

  # The clusters of all the days
  if (is.null(kmeans_result)) {
    if (verbose) message("Running k-means on all ", n, " days")
    reference <- stats::kmeans(x, centers = k, nstart = nstart, iter.max = 50)$cluster
  } else {
    reference <- kmeans_result$cluster
    if (length(reference) != n) stop("kmeans_result has ", length(reference), " days, but kmeans_data has ", n, ".")
    k <- length(unique(reference))
  }
  ref_levels <- sort(unique(reference))

  f1 <- jaccard <- matrix(NA_real_, n_resamples, length(ref_levels), dimnames = list(NULL, ref_levels))
  runs <- data.frame(run = seq_len(n_resamples), accuracy = NA_real_, macro_f1 = NA_real_, adjusted_rand = NA_real_)
  times_sampled <- agreed <- numeric(n)
  started <- Sys.time()
  reported <- -Inf
  for (b in seq_len(n_resamples)) {
    rows <- sort(sample.int(n, size))
    km <- stats::kmeans(x[rows, , drop = FALSE], centers = k, nstart = nstart, iter.max = 50)
    cmp <- compare_clusters(reference[rows], km$cluster)
    f1[b, names(cmp$f1)] <- cmp$f1
    runs[b, c("accuracy", "macro_f1", "adjusted_rand")] <- c(cmp$accuracy, cmp$macro_f1, cmp$adjusted_rand)
    times_sampled[rows] <- times_sampled[rows] + 1
    agreed[rows] <- agreed[rows] + (cmp$clusters == reference[rows])
    # Jaccard similarity of each cluster with its most similar cluster
    counts <- table(factor(reference[rows], ref_levels), km$cluster)
    union_size <- outer(rowSums(counts), colSums(counts), `+`) - counts
    jaccard[b, ] <- apply(counts / union_size, 1, max)

    if (verbose && b %% max(10, ceiling(n_resamples / 10)) == 0) message("Resample ", b, " of ", n_resamples)
    # Progress in the app's job panel, twice a second at most
    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    if (elapsed - reported >= 0.5) {
      reported <- elapsed
      left <- elapsed / b * (n_resamples - b)
      job_detail(
        paste0("Resample ", b, " of ", n_resamples, if (b >= 5 && left >= 5) paste0(", about ", format_duration(left), " left")),
        fraction = b / n_resamples
      )
    }
  }

  mean_jaccard <- colMeans(jaccard, na.rm = TRUE)
  clusters <- data.frame(
    cluster = ref_levels,
    days = as.vector(table(factor(reference, ref_levels))),
    f1_mean = colMeans(f1, na.rm = TRUE),
    f1_sd = apply(f1, 2, stats::sd, na.rm = TRUE),
    jaccard_mean = mean_jaccard,
    jaccard_sd = apply(jaccard, 2, stats::sd, na.rm = TRUE),
    stability = as.character(cut(
      mean_jaccard, c(-Inf, 0.5, 0.6, 0.75, 0.85, Inf),
      labels = c("dissolved", "unstable", "pattern, uncertain days", "stable", "highly stable"), right = FALSE
    ))
  )
  rownames(clusters) <- NULL
  days <- data.frame(
    tag_ID = if ("tag_ID" %in% names(kmeans_data)) as.character(kmeans_data$tag_ID) else NA_character_,
    date_only = if ("date_only" %in% names(kmeans_data)) as.Date(kmeans_data$date_only) else as.Date(NA),
    cluster = reference,
    times_sampled = times_sampled,
    agreement = ifelse(times_sampled > 0, agreed / times_sampled, NA_real_)
  )
  result <- structure(
    list(
      clusters = clusters,
      overall = c(
        accuracy = mean(runs$accuracy), macro_f1 = mean(runs$macro_f1), adjusted_rand = mean(runs$adjusted_rand)
      ),
      days = days,
      runs = cbind(runs, stats::setNames(as.data.frame(f1), paste0("f1_cluster_", ref_levels))),
      settings = list(k = k, n_resamples = n_resamples, fraction = fraction, nstart = nstart, standardise = standardise, seed = seed)
    ),
    class = "cluster_stability"
  )

  if (isTRUE(output)) {
    unique_tag_ID <- attr(kmeans_data, "unique_tag_ID")
    save_folder <- if (is.null(unique_tag_ID)) {
      file.path(output_folder, "Combined_tags", "5_k-means")
    } else {
      file.path(output_folder, unique_tag_ID, "5_k-means")
    }
    dir.create(save_folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(clusters, file.path(save_folder, paste0("Cluster_stability_k=", k, ".csv")), row.names = FALSE)
    utils::write.csv(days, file.path(save_folder, paste0("Cluster_stability_days_k=", k, ".csv")), row.names = FALSE)
    utils::write.csv(result$runs, file.path(save_folder, paste0("Cluster_stability_runs_k=", k, ".csv")), row.names = FALSE)
    ggplot2::ggsave(
      file.path(save_folder, paste0("Cluster_stability_k=", k, ".png")),
      plot = plot_stability(result, palette), width = 8, height = 6, dpi = 300
    )
    saveRDS(result, file.path(save_folder, paste0("cluster_stability_k=", k, ".rds")))
    if (verbose) message("Output folder: ", save_folder)
  }
  result
}

#' @export
print.cluster_stability <- function(x, ...) {
  s <- x$settings
  cat("Stability of ", s$k, " clusters over ", s$n_resamples, " resamples of ", round(100 * s$fraction), "% of the days\n", sep = "")
  tab <- x$clusters
  tab$f1_mean <- round(tab$f1_mean, 3)
  tab$f1_sd <- round(tab$f1_sd, 3)
  tab$jaccard_mean <- round(tab$jaccard_mean, 3)
  tab$jaccard_sd <- round(tab$jaccard_sd, 3)
  print(tab, row.names = FALSE)
  cat(
    "Mean accuracy ", format(round(x$overall[["accuracy"]], 3), nsmall = 3),
    ", mean F1 ", format(round(x$overall[["macro_f1"]], 3), nsmall = 3),
    ", mean adjusted Rand index ", format(round(x$overall[["adjusted_rand"]], 3), nsmall = 3), "\n",
    sep = ""
  )
  invisible(x)
}

#' Plot of the F1 scores of each cluster over the resamples
#' @noRd
plot_stability <- function(stability, palette = "default") {
  f1_cols <- grep("^f1_cluster_", names(stability$runs), value = TRUE)
  long <- stack_columns(stability$runs[c("run", f1_cols)], "run", "cluster", "f1")
  long$cluster <- factor(sub("f1_cluster_", "", long$cluster), levels = stability$clusters$cluster)
  colours <- cluster_palette(max(as.integer(levels(long$cluster))), palette)
  ggplot2::ggplot(long, ggplot2::aes(x = cluster, y = f1, fill = cluster)) +
    ggplot2::geom_boxplot(outlier.shape = NA, alpha = 0.8, na.rm = TRUE) +
    ggplot2::geom_jitter(width = 0.15, height = 0, size = 0.8, alpha = 0.4, na.rm = TRUE) +
    ggplot2::geom_hline(yintercept = stability$overall[["accuracy"]], linetype = "dashed") +
    ggplot2::scale_fill_manual(values = colours, guide = "none") +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(x = "Cluster", y = "F1 score in each resample", caption = "Dashed line: mean accuracy") +
    ggplot2::theme_classic(base_size = 14)
}

#' Numeric k-means input, standardised as by k_clustering()
#' @noRd
kmeans_matrix <- function(kmeans_data, standardise = TRUE) {
  x <- as.data.frame(kmeans_data)[vapply(kmeans_data, is.numeric, logical(1))]
  if (standardise) {
    for (i in seq_along(x)) {
      if (length(unique(x[[i]])) > 1) x[[i]] <- as.vector(scale(x[[i]]))
    }
  }
  as.matrix(x)
}

#' Cluster numbers of the days two k-means results share, matched by tag and
#' date (or in order, if either has no dates)
#' @noRd
matched_days <- function(reference, clusters) {
  has_dates <- function(km) !is.null(km$date_only) && !is.null(km$tag_ID)
  if (has_dates(reference) && has_dates(clusters)) {
    key_ref <- paste(reference$tag_ID, window_key(reference$date_only, reference$window))
    key_cl <- paste(clusters$tag_ID, window_key(clusters$date_only, clusters$window))
    shared <- intersect(key_ref, key_cl)
    if (length(shared) == 0) stop("The two k-means results share no days (by tag and date).")
    return(list(
      reference = unname(reference$cluster[match(shared, key_ref)]),
      clusters = unname(clusters$cluster[match(shared, key_cl)])
    ))
  }
  list(reference = unname(reference$cluster), clusters = unname(clusters$cluster))
}

#' F1 score of each pair of clusters in a table of counts
#' @noRd
f1_matrix <- function(counts) {
  counts <- unclass(counts)
  total <- outer(rowSums(counts), colSums(counts), `+`)
  ifelse(total > 0, 2 * counts / total, 0)
}

#' Adjusted Rand index of two clusterings (Hubert and Arabie 1985)
#' @noRd
adjusted_rand <- function(a, b) {
  counts <- table(a, b)
  pairs <- function(x) sum(x * (x - 1) / 2)
  index <- pairs(counts)
  rows <- pairs(rowSums(counts))
  cols <- pairs(colSums(counts))
  expected <- rows * cols / pairs(sum(counts))
  maximum <- (rows + cols) / 2
  if (maximum == expected) return(1)
  (index - expected) / (maximum - expected)
}

#' Assignment of rows to columns with the lowest total cost (Hungarian
#' algorithm). Returns the column of each row, or NA for rows left without one
#' when there are more rows than columns.
#' @noRd
solve_assignment <- function(cost) {
  cost <- as.matrix(cost)
  n_row <- nrow(cost)
  n_col <- ncol(cost)
  size <- max(n_row, n_col)
  # Square, padding with zero cost
  a <- matrix(0, size, size)
  a[seq_len(n_row), seq_len(n_col)] <- cost
  # Arrays indexed from 0 in the usual statement of the algorithm are offset
  # by 1 here
  u <- numeric(size + 1)
  v <- numeric(size + 1)
  p <- integer(size + 1)
  way <- integer(size + 1)
  for (i in seq_len(size)) {
    p[1] <- i
    j0 <- 0
    minv <- rep(Inf, size + 1)
    used <- rep(FALSE, size + 1)
    repeat {
      used[j0 + 1] <- TRUE
      i0 <- p[j0 + 1]
      delta <- Inf
      j1 <- 0
      for (j in seq_len(size)) {
        if (!used[j + 1]) {
          cur <- a[i0, j] - u[i0 + 1] - v[j + 1]
          if (cur < minv[j + 1]) {
            minv[j + 1] <- cur
            way[j + 1] <- j0
          }
          if (minv[j + 1] < delta) {
            delta <- minv[j + 1]
            j1 <- j
          }
        }
      }
      for (j in 0:size) {
        if (used[j + 1]) {
          u[p[j + 1] + 1] <- u[p[j + 1] + 1] + delta
          v[j + 1] <- v[j + 1] - delta
        } else {
          minv[j + 1] <- minv[j + 1] - delta
        }
      }
      j0 <- j1
      if (p[j0 + 1] == 0) break
    }
    repeat {
      j1 <- way[j0 + 1]
      p[j0 + 1] <- p[j1 + 1]
      j0 <- j1
      if (j0 == 0) break
    }
  }
  column <- integer(size)
  for (j in seq_len(size)) column[p[j + 1]] <- j
  column <- column[seq_len(n_row)]
  column[column > n_col] <- NA
  column
}
