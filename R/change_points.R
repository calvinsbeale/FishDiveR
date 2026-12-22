#' Change points in each tag's behaviour
#'
#' `change_points` finds the days on which each tag's daily statistics shift
#' to a new level and stay there, such as the start of a migration, a change
#' of habitat or the end of a season, and splits each tag's record into
#' segments between them.
#'
#' @details
#' Clusters say what each day looks like; change points say when a lasting
#' change began. For each tag, its days are put in date order and each
#' statistic in `variables` is scaled by its day-to-day noise: the median
#' absolute difference between consecutive days divided by
#' \eqn{0.6745 \sqrt{2}}{0.6745 * sqrt(2)}, which, unlike the standard
#' deviation, isn't inflated by the shifts being looked for. The changes in
#' the mean of all the scaled statistics together are then found by pruned
#' exact linear time search (PELT; Killick et al. 2012), which finds the
#' segmentation minimising the sum of squared differences from each segment's
#' means plus a penalty for each change. The penalty is `penalty` times the
#' Bayesian information criterion's, \eqn{(p + 1) \log n}{(p + 1) log(n)} for
#' p statistics and n days: a higher `penalty` finds fewer changes. Segments
#' are at least `min_days` days long.
#'
#' An animal often keeps a behaviour for several days, so its daily
#' statistics vary more slowly than independent noise, and short runs of
#' unusual days can be found as changes. A change point is a shift in the
#' average of the daily statistics, not a change of cluster: a record that
#' switches between two clusters every few days has no change point, while
#' one that moves from mostly one cluster to mostly another has one. A change
#' at the end of a record can also be the tag detaching (see
#' [check_tag_fate()]). Days with a missing value in any of the statistics
#' are left out, and days missing from a record are skipped over, so a change
#' can fall in a gap.
#'
#' @references
#' Killick, R., Fearnhead, P. & Eckley, I. A. (2012). Optimal detection of
#' changepoints with a linear computational cost. Journal of the American
#' Statistical Association, 107, 1590-1598.
#'
#' @param results A results table from [results_table()], or a data frame of
#'   'tag_ID', 'date_only' and the daily statistics in `variables`, and
#'   optionally 'cluster'. Days, not windows.
#' @param variables The daily statistics (columns of `results`) whose changes
#'   are found. By default the mean, standard deviation and maximum depth, the
#'   mean absolute vertical speed and the proportion of time near the surface,
#'   of those in `results`.
#' @param penalty A multiple of the penalty for each change (default 1, the
#'   Bayesian information criterion's). Higher finds fewer changes.
#' @param min_days The shortest segment, in days (default 5).
#' @param output Logical. If TRUE, the segments and changes are saved as
#'   'Change_points_segments.csv' and 'Change_points.csv' in
#'   `output_folder`. Defaults to FALSE.
#' @param output_folder The folder to save the csv files in, if
#'   `output = TRUE`.
#'
#' @returns A list of:
#'   * changes: one row per change: 'tag_ID', 'date' (the first day of the new
#'     segment), 'days_before' and 'days_after' (the lengths of the segments
#'     either side), 'variable' (the statistic that shifted most, in units of
#'     its noise), 'before' and 'after' (its mean in the segments either
#'     side), 'shift' (in its noise units), and with clusters
#'     'cluster_before' and 'cluster_after' (each segment's most common
#'     cluster).
#'   * segments: one row per segment: 'tag_ID', 'segment', 'start', 'end',
#'     'days', the mean of each statistic, and with clusters 'main_cluster'
#'     and the percentage of its days in each cluster ('cluster_1', ...).
#'   * days: the days used, with their 'segment'.
#'   * settings: variables, penalty, min_days and the tags too short for a
#'     change (fewer than twice `min_days` days).
#'
#' @seealso [plot_change_points()] to plot them.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' changes <- change_points(results, min_days = 3)
#' changes$changes
#' changes$segments
change_points <- function(results,
                          variables = c("depth.mean", "depth.sd", "depth.max", "mean.abs_vv", "surface_proportion"),
                          penalty = 1,
                          min_days = 5,
                          output = FALSE,
                          output_folder = NULL) {
  if (!is.data.frame(results) || !all(c("tag_ID", "date_only") %in% names(results))) {
    stop("results must be a results table from results_table(), with 'tag_ID' and 'date_only' columns.")
  }
  if ("window" %in% names(results) && !all(is.na(results$window))) {
    stop("Change points are found between days, so they can't be used with windows. Use results with days.")
  }
  if (!is.numeric(penalty) || length(penalty) != 1 || is.na(penalty) || penalty <= 0) stop("penalty must be a number above 0, e.g. 1.")
  if (!is.numeric(min_days) || length(min_days) != 1 || is.na(min_days) || min_days < 2 || min_days != floor(min_days)) {
    stop("min_days must be a whole number of days of 2 or more.")
  }
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  results <- as.data.frame(results)
  variables <- check_variables(results, variables)
  if (length(variables) == 0) stop("No daily statistics to look for changes in: give variables, columns of results.")
  has_cluster <- "cluster" %in% names(results)
  k <- if (has_cluster && any(!is.na(results$cluster))) max(results$cluster, na.rm = TRUE) else 0

  results$tag_ID <- as.character(results$tag_ID)
  results$date_only <- as.Date(results$date_only)
  ok <- stats::complete.cases(results[variables])
  days <- results[ok, intersect(c("tag_ID", "date_only", "cluster", variables), names(results)), drop = FALSE]
  days <- days[order(days$tag_ID, days$date_only), , drop = FALSE]
  if (nrow(days) == 0) stop("No days with all of the statistics: ", paste(variables, collapse = ", "), ".")
  days$segment <- NA_integer_

  changes <- list()
  segments <- list()
  short <- character()
  for (tag in unique(days$tag_ID)) {
    rows <- which(days$tag_ID == tag)
    x <- as.matrix(days[rows, variables, drop = FALSE])
    z <- scale_by_noise(x)
    n <- length(rows)
    if (n < 2 * min_days || ncol(z) == 0) {
      short <- c(short, tag)
      ends <- n
    } else {
      pen <- penalty * (ncol(z) + 1) * log(n)
      ends <- pelt_mean(z, pen, min_days)
    }
    starts <- c(1, utils::head(ends, -1) + 1)
    seg <- rep(seq_along(ends), ends - starts + 1)
    days$segment[rows] <- seg
    noise <- attr(z, "noise")

    for (s in seq_along(ends)) {
      i <- rows[starts[s]:ends[s]]
      out <- data.frame(
        tag_ID = tag, segment = s, start = days$date_only[i[1]], end = days$date_only[i[length(i)]], days = length(i),
        stringsAsFactors = FALSE
      )
      for (v in variables) out[[v]] <- mean(days[[v]][i])
      if (k > 0) {
        cl <- days$cluster[i]
        out$main_cluster <- main_cluster(cl)
        for (j in seq_len(k)) out[[paste0("cluster_", j)]] <- if (all(is.na(cl))) NA_real_ else 100 * mean(cl[!is.na(cl)] == j)
      }
      segments[[length(segments) + 1]] <- out
    }
    for (s in seq_along(ends)[-1]) {
      before <- rows[starts[s - 1]:ends[s - 1]]
      after <- rows[starts[s]:ends[s]]
      m_before <- colMeans(x[before - rows[1] + 1, , drop = FALSE])
      m_after <- colMeans(x[after - rows[1] + 1, , drop = FALSE])
      used <- names(noise)
      shift <- (m_after[used] - m_before[used]) / noise
      v <- used[which.max(abs(shift))]
      out <- data.frame(
        tag_ID = tag, date = days$date_only[after[1]], days_before = length(before), days_after = length(after),
        variable = v, before = unname(m_before[v]), after = unname(m_after[v]), shift = unname(shift[v]),
        stringsAsFactors = FALSE
      )
      if (k > 0) {
        out$cluster_before <- main_cluster(days$cluster[before])
        out$cluster_after <- main_cluster(days$cluster[after])
      }
      changes[[length(changes) + 1]] <- out
    }
  }
  segments <- do.call(rbind, segments)
  rownames(segments) <- NULL
  changes <- if (length(changes) > 0) {
    do.call(rbind, changes)
  } else {
    empty <- data.frame(
      tag_ID = character(), date = as.Date(character()), days_before = numeric(), days_after = numeric(),
      variable = character(), before = numeric(), after = numeric(), shift = numeric(), stringsAsFactors = FALSE
    )
    if (k > 0) empty$cluster_before <- empty$cluster_after <- integer()
    empty
  }
  rownames(changes) <- NULL
  rownames(days) <- NULL

  settings <- list(variables = variables, penalty = penalty, min_days = min_days, short = short, k = k)
  out <- list(changes = changes, segments = segments, days = days, settings = settings)
  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(segments, file.path(output_folder, "Change_points_segments.csv"), row.names = FALSE)
    utils::write.csv(changes, file.path(output_folder, "Change_points.csv"), row.names = FALSE)
  }
  out
}

#' The columns of x scaled by their day-to-day noise (the median absolute
#' difference between consecutive rows, as a standard deviation), less their
#' median. Columns with no noise are dropped. The noise of each column kept
#' is in attr(, "noise").
#' @noRd
scale_by_noise <- function(x) {
  noise <- apply(x, 2, function(v) {
    s <- if (length(v) > 1) stats::median(abs(diff(v))) / (stats::qnorm(0.75) * sqrt(2)) else NA_real_
    if (!is.finite(s) || s <= 0) s <- stats::sd(v)
    if (!is.finite(s) || s <= 0) NA_real_ else s
  })
  keep <- !is.na(noise)
  z <- sweep(sweep(x[, keep, drop = FALSE], 2, apply(x[, keep, drop = FALSE], 2, stats::median)), 2, noise[keep], "/")
  attr(z, "noise") <- noise[keep]
  z
}

#' The ends of the segments minimising the sum of squared differences from
#' each segment's column means plus pen per change, with segments of at
#' least min_len rows, by pruned exact linear time search (Killick et al.
#' 2012)
#' @noRd
pelt_mean <- function(z, pen, min_len) {
  n <- nrow(z)
  s1 <- rbind(0, apply(z, 2, cumsum))
  s2 <- rbind(0, apply(z^2, 2, cumsum))
  # The cost of rows s + 1 to t, for each s
  cost <- function(s, t) {
    sum1 <- sweep(-s1[s + 1, , drop = FALSE], 2, s1[t + 1, ], "+")
    sum2 <- sweep(-s2[s + 1, , drop = FALSE], 2, s2[t + 1, ], "+")
    rowSums(sum2 - sum1^2 / (t - s))
  }
  f <- c(-pen, rep(Inf, n)) # f[t + 1]: the best total for the first t rows
  last <- integer(n + 1)
  candidates <- 0L
  pruned_at <- NA_integer_ # when each candidate was found unable to win
  for (t in seq_len(n)) {
    ready <- t - candidates >= min_len & is.finite(f[candidates + 1])
    if (any(ready)) {
      totals <- f[candidates[ready] + 1] + cost(candidates[ready], t) + pen
      best <- which.min(totals)
      f[t + 1] <- totals[best]
      last[t + 1] <- candidates[ready][best]
      # A start that can't beat t now never will, once t can start a segment
      beaten <- ready & is.na(pruned_at)
      beaten[beaten] <- totals[is.na(pruned_at[ready])] - pen > f[t + 1]
      pruned_at[beaten] <- t
    }
    keep <- is.na(pruned_at) | t + 1 - pruned_at < min_len
    candidates <- c(candidates[keep], t)
    pruned_at <- c(pruned_at[keep], NA_integer_)
  }
  ends <- n
  t <- last[n + 1]
  while (t > 0) {
    ends <- c(t, ends)
    t <- last[t + 1]
  }
  ends
}

#' The most common cluster of a vector of clusters (the lowest on a tie), or
#' NA
#' @noRd
main_cluster <- function(cl) {
  cl <- cl[!is.na(cl)]
  if (length(cl) == 0) return(NA_integer_)
  counts <- table(cl)
  as.integer(names(counts)[which.max(counts)])
}

#' Plot the change points of a tag
#'
#' `plot_change_points` plots the daily statistics of the result of
#' [change_points()] over time, with each segment's mean and a dashed line at
#' each change, and the days coloured by cluster if the results had them.
#'
#' @param changes The result of [change_points()].
#' @param tag The tags to plot; by default all of them, side by side.
#' @param palette The cluster colours: "default" or "colourblind".
#'
#' @returns A ggplot object.
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' changes <- change_points(results, min_days = 3)
#' plot_change_points(changes)
plot_change_points <- function(changes, tag = NULL, palette = "default") {
  if (!is.list(changes) || !all(c("changes", "segments", "days", "settings") %in% names(changes))) {
    stop("changes must be the result of change_points().")
  }
  days <- changes$days
  segs <- changes$segments
  cps <- changes$changes
  if (!is.null(tag)) {
    missing_tags <- setdiff(tag, days$tag_ID)
    if (length(missing_tags) > 0) stop("Tags not in changes: ", paste(missing_tags, collapse = ", "), ".")
    days <- days[days$tag_ID %in% tag, , drop = FALSE]
    segs <- segs[segs$tag_ID %in% tag, , drop = FALSE]
    cps <- cps[cps$tag_ID %in% tag, , drop = FALSE]
  }
  variables <- changes$settings$variables
  k <- changes$settings$k
  long <- data.frame(
    tag_ID = rep(days$tag_ID, length(variables)),
    date = rep(days$date_only, length(variables)),
    variable = factor(rep(variables, each = nrow(days)), levels = variables),
    value = unlist(days[variables], use.names = FALSE),
    cluster = if (k > 0) factor(rep(days$cluster, length(variables)), levels = seq_len(k)) else NA
  )
  steps <- data.frame(
    tag_ID = rep(segs$tag_ID, length(variables)),
    start = rep(segs$start, length(variables)) - 0.5,
    end = rep(segs$end, length(variables)) + 0.5,
    variable = factor(rep(variables, each = nrow(segs)), levels = variables),
    mean = unlist(segs[variables], use.names = FALSE)
  )
  tags <- unique(days$tag_ID)
  p <- ggplot2::ggplot(long, ggplot2::aes(x = date, y = value)) +
    ggplot2::geom_line(colour = "grey60") +
    ggplot2::geom_segment(data = steps, ggplot2::aes(x = start, xend = end, y = mean, yend = mean), inherit.aes = FALSE, linewidth = 0.9) +
    ggplot2::labs(
      x = NULL, y = NULL,
      title = paste0("Change points", if (length(tags) == 1) paste0(", tag ", tags) else ""),
      subtitle = paste0(
        nrow(cps), if (nrow(cps) == 1) " change" else " changes", "; lines: each segment's mean; dashed: the first day of each new segment"
      )
    ) +
    ggplot2::theme_bw()
  if (nrow(cps) > 0) {
    p <- p + ggplot2::geom_vline(data = cps[c("tag_ID", "date")], ggplot2::aes(xintercept = date - 0.5), linetype = "22", colour = "grey30")
  }
  p <- if (k > 0) {
    p + ggplot2::geom_point(ggplot2::aes(colour = cluster), size = 1.6) +
      ggplot2::scale_colour_manual(values = stats::setNames(cluster_palette(k, palette), seq_len(k)), drop = FALSE, name = "Cluster", na.translate = FALSE)
  } else {
    p + ggplot2::geom_point(size = 1.2)
  }
  if (length(tags) > 1) {
    p + ggplot2::facet_grid(variable ~ tag_ID, scales = "free")
  } else {
    p + ggplot2::facet_wrap(~variable, ncol = 1, scales = "free_y")
  }
}

#' The settings of change_points() from TRUE (the defaults), FALSE (NULL)
#' or a list or named vector of them
#' @noRd
change_settings <- function(changes) {
  if (is.null(changes) || isFALSE(changes)) return(NULL)
  defaults <- list(penalty = 1, min_days = 5)
  if (isTRUE(changes)) return(defaults)
  if (is.numeric(changes) && !is.null(names(changes))) changes <- as.list(changes)
  if (is.list(changes) && all(names(changes) %in% names(defaults))) {
    defaults[names(changes)] <- changes
    return(defaults)
  }
  stop("changes must be TRUE, FALSE or a list of change_points() settings, e.g. list(penalty = 2, min_days = 7).")
}

#' The methods text on change points
#' @noRd
change_methods <- function(variables = NULL, penalty = 1, min_days = 5) {
  measured <- if (is.null(variables)) {
    "the daily mean, standard deviation and maximum depth, mean absolute vertical speed and proportion of time near the surface"
  } else {
    and_list(variables)
  }
  paste0(
    "Lasting changes in each tag's behaviour were found as changes in the mean of ", measured, ", each scaled by its ",
    "day-to-day noise (the median absolute difference between consecutive days, as a standard deviation), by pruned exact ",
    "linear time search (PELT; Killick et al. 2012), minimising the squared differences from each segment's means plus ",
    if (penalty == 1) "a penalty" else paste0(penalty, " times a penalty"), " of (p + 1) log(n) for each change, for p ",
    "statistics and n days (the Bayesian information criterion), with segments of at least ", min_days, " days."
  )
}
