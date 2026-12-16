#' How the clusters follow each other
#'
#' `cluster_sequences` describes the order of the clusters in each tag's
#' record: how often each cluster is followed by each other on the next day
#' (or window), how long the animal stays in a cluster (runs of consecutive
#' days in the same cluster), and the clusters in each month. It describes
#' the sequence; it doesn't model it (for that, see e.g. hidden Markov
#' models).
#'
#' @details
#' Days (or windows) follow each other if they are next to each other in the
#' tag's record. A day without a cluster, e.g. left out for too few records,
#' breaks the sequence: no transition is counted across it and it ends a run.
#' The order of the days comes from each tag's archive in `data_folder`
#' (needed for windows); without it, days are consecutive if their dates are.
#'
#' A run is complete if a day of another cluster comes just before and just
#' after it. Runs at the start or end of a record, or next to a day without a
#' cluster, may have been longer, so the mean and median run lengths are of
#' complete runs only.
#'
#' The chance of staying in a cluster (the same cluster on the next day) is
#' compared with the chance expected if the days' clusters were independent:
#' the cluster's share of all the days that follow another day. Staying more
#' often than expected shows that the behaviour persists over days.
#'
#' @param results A results table from [results_table()], or a data frame of
#'   'tag_ID', 'date_only', 'cluster' and, for windows, 'window'.
#' @param data_folder Optional. The folder of the tags' outputs, for the order
#'   of the days (or windows) from each tag's archive. Needed for windows.
#' @param k Optional. The number of clusters; by default the highest cluster
#'   number in `results`.
#' @param output Logical. If TRUE, the results are saved as csv files in
#'   `output_folder`. Defaults to FALSE.
#' @param output_folder The folder to save the csv files in, if
#'   `output = TRUE`: 'Cluster_transitions_k=k.csv', 'Cluster_runs_k=k.csv',
#'   'Cluster_persistence_k=k.csv' and 'Cluster_months_k=k.csv'.
#'
#' @returns A list of:
#'   * transitions: a matrix of the number of times each cluster (rows) was
#'     followed by each cluster (columns) on the next day.
#'   * probabilities: the same as proportions of each row: the chance of each
#'     cluster on the next day.
#'   * runs: a data frame of each run: 'tag_ID', 'cluster', 'start' and 'end'
#'     (dates, with 'start_window' and 'end_window' for windows), 'length'
#'     (days or windows) and 'complete'.
#'   * persistence: a data frame for each cluster of its 'days', 'runs',
#'     'complete_runs', 'mean_run' and 'median_run' (of complete runs),
#'     'longest_run' (of all runs), 'stay' (the chance of the same cluster on
#'     the next day) and 'stay_expected' (if days were independent).
#'   * months: a data frame of each month's ('month', e.g. "2024-03") days in
#'     each cluster ('days') and their percentage of the month's days
#'     ('percent'), all tags together.
#'   * settings: the number of clusters, whether the results are windows, and
#'     whether the order came from the archives.
#'
#' @seealso [plot_cluster_sequences()] to plot them.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' sequences <- cluster_sequences(results)
#' sequences$probabilities
#' sequences$persistence
cluster_sequences <- function(results, data_folder = NULL, k = NULL, output = FALSE, output_folder = NULL) {
  if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
    stop("results must be a results table from results_table(), with 'tag_ID', 'date_only' and 'cluster' columns.")
  }
  if (nrow(results) == 0) stop("results has no days.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  if (is.null(k)) k <- max(results$cluster, na.rm = TRUE)
  if (!is.numeric(k) || length(k) != 1 || is.na(k) || k < max(results$cluster, na.rm = TRUE)) {
    stop("k must be the number of clusters, at least the highest cluster number in results.")
  }
  windowed <- "window" %in% names(results) && !all(is.na(results$window))
  if (windowed && is.null(data_folder)) {
    stop("For windows, give data_folder, for the order of the windows in each tag's archive.")
  }
  unit <- if (windowed) "window" else "day"

  days <- data.frame(
    tag_ID = as.character(results$tag_ID),
    date_only = as.Date(results$date_only),
    window = if (windowed) as.character(results$window) else NA_character_,
    cluster = as.integer(results$cluster),
    stringsAsFactors = FALSE
  )
  days <- days[!is.na(days$cluster), , drop = FALSE]
  key <- function(date, window) if (windowed) window_key(date, window) else format(as.Date(date))

  # Each day's position in its tag's record
  days$pos <- if (windowed) NA_real_ else as.numeric(days$date_only)
  from_archive <- FALSE
  if (!is.null(data_folder)) {
    for (tag in unique(days$tag_ID)) {
      file <- file.path(data_folder, tag, "archive_days.rds")
      if (!file.exists(file)) {
        if (windowed) stop("No archive for tag ", tag, " in ", data_folder, ", for the order of its windows.")
        next
      }
      coverage <- attr(readRDS(file), "day_coverage")
      if (is.null(coverage)) next
      rows <- days$tag_ID == tag
      days$pos[rows] <- match(
        key(days$date_only[rows], days$window[rows]),
        key(coverage$date, if (windowed) coverage$window)
      )
      from_archive <- TRUE
    }
  }
  if (anyNA(days$pos)) {
    missing <- days[is.na(days$pos), , drop = FALSE]
    stop("Day ", key(missing$date_only[1], missing$window[1]), " of tag ", missing$tag_ID[1], " isn't in its archive.")
  }
  days <- days[order(days$tag_ID, days$pos), , drop = FALSE]
  n <- nrow(days)

  # Days followed by the next day of the same tag
  follows <- c(FALSE, days$tag_ID[-1] == days$tag_ID[-n] & days$pos[-1] - days$pos[-n] == 1)
  levels <- seq_len(k)
  from <- factor(days$cluster[which(follows) - 1], levels = levels)
  to <- factor(days$cluster[follows], levels = levels)
  transitions <- unclass(table(from = from, to = to))
  dimnames(transitions) <- list(from = levels, to = levels)
  totals <- rowSums(transitions)
  probabilities <- transitions / ifelse(totals > 0, totals, NA)

  # Runs of consecutive days in the same cluster
  starts_run <- !(follows & c(FALSE, days$cluster[-1] == days$cluster[-n]))
  run <- cumsum(starts_run)
  first <- which(starts_run)
  last <- c(first[-1] - 1, n)
  next_follows <- c(follows[-1], FALSE)
  runs <- data.frame(
    tag_ID = days$tag_ID[first],
    cluster = days$cluster[first],
    start = days$date_only[first],
    start_window = days$window[first],
    end = days$date_only[last],
    end_window = days$window[last],
    length = tabulate(run, nbins = length(first)),
    complete = follows[first] & next_follows[last],
    stringsAsFactors = FALSE
  )
  if (!windowed) runs$start_window <- runs$end_window <- NULL

  # Persistence of each cluster
  stay_expected <- colSums(transitions) / max(sum(transitions), 1)
  persistence <- do.call(rbind, lapply(levels, function(cl) {
    r <- runs[runs$cluster == cl, , drop = FALSE]
    complete <- r$length[r$complete]
    data.frame(
      cluster = cl,
      days = sum(days$cluster == cl),
      runs = nrow(r),
      complete_runs = length(complete),
      mean_run = if (length(complete) > 0) mean(complete) else NA_real_,
      median_run = if (length(complete) > 0) stats::median(complete) else NA_real_,
      longest_run = if (nrow(r) > 0) max(r$length) else NA_real_,
      stay = unname(probabilities[cl, cl]),
      stay_expected = if (sum(transitions) > 0) unname(stay_expected[cl]) else NA_real_
    )
  }))
  if (windowed) names(persistence)[names(persistence) == "days"] <- "windows"

  # Clusters in each month, all tags together
  month <- format(days$date_only, "%Y-%m")
  counts <- table(month = month, cluster = factor(days$cluster, levels = levels))
  months <- as.data.frame(counts, stringsAsFactors = FALSE)
  names(months)[names(months) == "Freq"] <- "days"
  months$cluster <- as.integer(months$cluster)
  month_totals <- tapply(months$days, months$month, sum)
  months$percent <- 100 * months$days / as.numeric(month_totals[months$month])
  months <- months[order(months$month, months$cluster), , drop = FALSE]
  rownames(months) <- NULL

  rownames(runs) <- NULL
  out <- structure(list(
    transitions = transitions,
    probabilities = probabilities,
    runs = runs,
    persistence = persistence,
    months = months,
    settings = list(k = k, windowed = windowed, from_archive = from_archive)
  ), class = "FishDiveR_sequences")

  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    file_of <- function(name) file.path(output_folder, paste0("Cluster_", name, "_k=", k, ".csv"))
    utils::write.csv(transitions_long(out), file_of("transitions"), row.names = FALSE)
    utils::write.csv(runs, file_of("runs"), row.names = FALSE)
    utils::write.csv(persistence, file_of("persistence"), row.names = FALSE)
    utils::write.csv(months, file_of("months"), row.names = FALSE)
  }
  out
}

# The transitions as a long table: from, to, count and probability
#' @noRd
transitions_long <- function(sequences) {
  k <- sequences$settings$k
  long <- data.frame(
    from = rep(seq_len(k), times = k), to = rep(seq_len(k), each = k),
    count = as.vector(sequences$transitions), probability = as.vector(sequences$probabilities)
  )
  long <- long[order(long$from, long$to), , drop = FALSE]
  rownames(long) <- NULL
  long
}

#' @export
print.FishDiveR_sequences <- function(x, ...) {
  unit <- if (x$settings$windowed) "window" else "day"
  cat(
    "Sequences of ", x$settings$k, " clusters: ", sum(x$transitions), " transitions between consecutive ", unit, "s, ",
    nrow(x$runs), " runs (", sum(x$runs$complete), " complete).\n\n",
    sep = ""
  )
  cat("Chance of each cluster (columns) on the ", unit, " after each cluster (rows):\n", sep = "")
  print(round(x$probabilities, 2))
  cat("\nPersistence:\n")
  p <- x$persistence
  for (col in c("mean_run", "median_run", "stay", "stay_expected")) p[[col]] <- round(p[[col]], 2)
  print(p, row.names = FALSE)
  invisible(x)
}

#' Plot how the clusters follow each other
#'
#' `plot_cluster_sequences` plots the results of [cluster_sequences()]: the
#' chance of each cluster on the day after each cluster, or the percentage of
#' days in each cluster in each month.
#'
#' @param sequences The result of [cluster_sequences()].
#' @param type "transitions" (the default) or "months".
#' @param palette The cluster colours, as in [plot_cluster_TDR()], for
#'   "months".
#'
#' @returns A ggplot.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' sequences <- cluster_sequences(results_table(kmeans_result, kmeans_data))
#' plot_cluster_sequences(sequences)
#' plot_cluster_sequences(sequences, type = "months")
plot_cluster_sequences <- function(sequences, type = c("transitions", "months"), palette = "default") {
  if (!inherits(sequences, "FishDiveR_sequences")) stop("sequences must be the result of cluster_sequences().")
  type <- match.arg(type)
  k <- sequences$settings$k
  unit <- if (sequences$settings$windowed) "window" else "day"
  if (type == "transitions") {
    tr <- sequences$transitions
    p <- sequences$probabilities
    df <- data.frame(
      from = factor(rep(seq_len(k), times = k), levels = rev(seq_len(k))),
      to = factor(rep(seq_len(k), each = k), levels = seq_len(k)),
      count = as.vector(tr),
      probability = as.vector(p)
    )
    df$label <- ifelse(is.na(df$probability), "", paste0(formatC(df$probability, format = "f", digits = 2), "\n(", df$count, ")"))
    df$dark <- !is.na(df$probability) & df$probability > 0.5
    return(
      ggplot2::ggplot(df, ggplot2::aes(x = to, y = from, fill = probability)) +
        ggplot2::geom_tile(colour = "white") +
        ggplot2::geom_text(ggplot2::aes(label = label, colour = dark), size = 3.2, lineheight = 0.9, show.legend = FALSE) +
        ggplot2::scale_colour_manual(values = c(`FALSE` = "black", `TRUE` = "white")) +
        ggplot2::scale_fill_gradient(low = "#f0f4f8", high = "#1f4e79", limits = c(0, 1), na.value = "grey90", name = "Chance") +
        ggplot2::labs(x = paste("Cluster on the next", unit), y = paste("Cluster on the", unit)) +
        ggplot2::coord_equal() +
        ggplot2::theme_minimal() +
        ggplot2::theme(panel.grid = ggplot2::element_blank())
    )
  }
  m <- sequences$months
  if (nrow(m) == 0) stop("No months to plot.")
  m$cluster <- factor(m$cluster, levels = seq_len(k))
  totals <- stats::aggregate(days ~ month, data = m, FUN = sum)
  totals$label <- paste0("n = ", totals$days)
  ggplot2::ggplot(m, ggplot2::aes(x = month, y = percent, fill = cluster)) +
    ggplot2::geom_col(width = 0.8) +
    ggplot2::geom_text(data = totals, ggplot2::aes(x = month, y = 102, label = label), inherit.aes = FALSE, vjust = 0, size = 3) +
    ggplot2::scale_fill_manual(values = unname(cluster_palette(k, palette)), name = "Cluster", drop = FALSE) +
    ggplot2::scale_y_continuous(limits = c(0, 108), breaks = seq(0, 100, 25), expand = c(0, 0)) +
    ggplot2::labs(x = "Month", y = paste0("Percentage of ", unit, "s")) +
    ggplot2::theme_bw() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1), panel.grid.major.x = ggplot2::element_blank())
}

# Methods sentence for the sequences
#' @noRd
sequence_methods <- function(windowed = FALSE) {
  unit <- if (windowed) "window" else "day"
  paste0(
    "The sequence of clusters was described by the transitions between clusters on consecutive ", unit, "s, ",
    "the chance of the same cluster on the next ", unit, " compared with that expected if ", unit, "s were independent ",
    "(the cluster's share of all ", unit, "s following another), and runs of consecutive ", unit, "s in the same cluster. ",
    "A ", unit, " without a cluster ended a run, and runs at the ends of a record or next to such a ", unit,
    " were left out of the mean run length, as they may have been longer."
  )
}
