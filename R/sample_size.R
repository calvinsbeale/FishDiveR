#' How many days and tags are needed
#'
#' `sample_size` measures how many days of a tag's record, and how many tags,
#' are needed to describe its time budget (the percentage of its days in
#' each cluster): how close the time budget of shorter records, or of fewer
#' tags, comes to that of the whole data.
#'
#' @details
#' The clusters of the days are kept as they are: the question is how well
#' fewer days describe the behaviours found, not whether k-means would find
#' them (see [cluster_stability()] for that).
#'
#' For days, each block of n consecutive days of a tag's record (every
#' starting day, so the result has no randomness) is compared with the whole
#' record by the proportional similarity index, PSi = 1 - 0.5 * sum |p - q|
#' over the clusters, of the block's percentages p and the record's q (1 for
#' the same time budget, 0 for no cluster in common). Blocks of consecutive
#' days, rather than days drawn at random, are what a shorter deployment
#' would give, and include the runs of similar days a real record has. The
#' days needed is the shortest block whose mean PSi reaches `target`, and
#' the days needed in most blocks the shortest whose 5\% quantile does: a
#' record that long describes the time budget in 95\% of cases.
#'
#' For tags, with at least 3, the time budget of each subset of m tags (each
#' tag counting equally) is compared with that of all tags, for all subsets
#' or, where there are more than `n_sets`, `n_sets` drawn at random.
#'
#' The comparison is with the data in hand, so it can only show whether the
#' time budget had settled before the end of the records: if the days needed
#' are close to the length of the record, longer records would probably have
#' changed it. Behaviour that changes with the season can't be described by
#' fewer days than a season, however many are recorded.
#'
#' @param results A results table from [results_table()], with 'tag_ID',
#'   'date_only' and 'cluster'.
#' @param target The PSi to reach (default 0.9).
#' @param n_sets For tags, the most subsets of each size (default 1000);
#'   where there are more, this many are drawn at random.
#' @param seed Optional. A seed for drawing the subsets of tags.
#' @param output Logical. If TRUE, the curves are saved as
#'   'Sample_size_days.csv' (and 'Sample_size_tags.csv') and the summary as
#'   'Sample_size.csv' in `output_folder`. Defaults to FALSE.
#' @param output_folder The folder to save the csv files in, if
#'   `output = TRUE`.
#'
#' @returns A list of:
#'   * days: one row per tag and block length: 'tag_ID', 'days' (the block
#'     length), 'blocks', 'psi' (the mean PSi), 'psi_low' and 'psi_high'
#'     (its 5\% and 95\% quantiles) and 'clusters' (the mean number of
#'     clusters seen); and 'All tags', the mean of the tags' curves, for the
#'     lengths all tags reach.
#'   * tags: with at least 3 tags, one row per number of tags: 'tags',
#'     'sets', 'psi', 'psi_low' and 'psi_high'; otherwise NULL.
#'   * summary: one row per tag: 'tag_ID', 'days' (in its record),
#'     'days_needed' and 'days_needed_most' (NA where not reached), and
#'     'clusters' (seen in the record).
#'   * tags_needed: with at least 3 tags, the tags needed for a mean PSi of
#'     `target`, and in 95\% of subsets ('tags_needed_most'); otherwise NULL.
#'   * settings: target, n_sets, seed, k and windowed.
#'
#' @seealso [plot_sample_size()] to plot it.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' needed <- sample_size(results)
#' needed$summary
sample_size <- function(results,
                        target = 0.9,
                        n_sets = 1000,
                        seed = NULL,
                        output = FALSE,
                        output_folder = NULL) {
  if (!is.data.frame(results) || !all(c("tag_ID", "date_only", "cluster") %in% names(results))) {
    stop("results must be a results table from results_table(), with 'tag_ID', 'date_only' and 'cluster' columns.")
  }
  if (!is.numeric(target) || length(target) != 1 || is.na(target) || target <= 0 || target > 1) stop("target must be above 0 and at most 1, e.g. 0.9.")
  if (!is.numeric(n_sets) || length(n_sets) != 1 || is.na(n_sets) || n_sets < 10) stop("n_sets must be a number of 10 or more.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")
  results <- as.data.frame(results)
  results <- results[!is.na(results$cluster), , drop = FALSE]
  if (nrow(results) == 0) stop("No days with a cluster in results.")
  windowed <- "window" %in% names(results) && !all(is.na(results$window))
  k <- max(results$cluster)
  ord <- order(as.character(results$tag_ID), as.Date(results$date_only), if (windowed) as.character(results$window) else rep(0, nrow(results)))
  results <- results[ord, , drop = FALSE]
  tags <- unique(as.character(results$tag_ID))

  # Days: every block of consecutive days of each tag
  day_rows <- list()
  summary <- list()
  budgets <- matrix(0, length(tags), k, dimnames = list(tags, NULL))
  for (tag in tags) {
    cl <- as.integer(results$cluster[results$tag_ID == tag])
    n <- length(cl)
    whole <- tabulate(cl, k) / n
    budgets[tag, ] <- whole
    cum <- rbind(0, apply(outer(cl, seq_len(k), "=="), 2, cumsum))
    if (k == 1) cum <- matrix(cum, ncol = 1)
    curve <- t(vapply(seq_len(n), function(len) {
      s <- seq_len(n - len + 1)
      counts <- cum[s + len, , drop = FALSE] - cum[s, , drop = FALSE]
      psi <- 1 - 0.5 * rowSums(abs(sweep(counts / len, 2, whole)))
      c(length(s), mean(psi), stats::quantile(psi, c(0.05, 0.95), names = FALSE), mean(rowSums(counts > 0)))
    }, numeric(5)))
    day_rows[[tag]] <- data.frame(
      tag_ID = tag, days = seq_len(n), blocks = curve[, 1], psi = curve[, 2], psi_low = curve[, 3], psi_high = curve[, 4],
      clusters = curve[, 5], stringsAsFactors = FALSE
    )
    reached <- function(x) if (any(x >= target - 1e-9)) min(which(x >= target - 1e-9)) else NA_integer_
    summary[[tag]] <- data.frame(
      tag_ID = tag, days = n, days_needed = reached(curve[, 2]), days_needed_most = reached(curve[, 3]),
      clusters = sum(whole > 0), stringsAsFactors = FALSE
    )
  }
  days <- do.call(rbind, day_rows)
  summary <- do.call(rbind, summary)
  if (length(tags) > 1) {
    shortest <- min(summary$days)
    common <- days[days$days <= shortest, , drop = FALSE]
    mean_by <- function(col) as.numeric(tapply(common[[col]], common$days, mean))
    days <- rbind(days, data.frame(
      tag_ID = "All tags", days = seq_len(shortest), blocks = as.numeric(tapply(common$blocks, common$days, sum)),
      psi = mean_by("psi"), psi_low = mean_by("psi_low"), psi_high = mean_by("psi_high"), clusters = mean_by("clusters"),
      stringsAsFactors = FALSE
    ))
  }
  rownames(days) <- NULL
  rownames(summary) <- NULL

  # Tags: subsets of tags against all of them
  tag_curve <- NULL
  tags_needed <- NULL
  if (length(tags) >= 3) {
    if (!is.null(seed)) {
      old_seed <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
      on.exit(if (is.null(old_seed)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
      set.seed(seed)
    }
    all_budget <- colMeans(budgets)
    m_tags <- length(tags)
    tag_curve <- do.call(rbind, lapply(seq_len(m_tags), function(m) {
      sets <- if (choose(m_tags, m) <= n_sets) {
        utils::combn(m_tags, m, simplify = FALSE)
      } else {
        lapply(seq_len(n_sets), function(i) sample.int(m_tags, m))
      }
      psi <- vapply(sets, function(s) 1 - 0.5 * sum(abs(colMeans(budgets[s, , drop = FALSE]) - all_budget)), numeric(1))
      data.frame(tags = m, sets = length(sets), psi = mean(psi), psi_low = stats::quantile(psi, 0.05, names = FALSE), psi_high = stats::quantile(psi, 0.95, names = FALSE))
    }))
    reached <- function(x) if (any(x >= target - 1e-9)) min(which(x >= target - 1e-9)) else NA_integer_
    tags_needed <- data.frame(tags = m_tags, tags_needed = reached(tag_curve$psi), tags_needed_most = reached(tag_curve$psi_low))
  }

  settings <- list(target = target, n_sets = n_sets, seed = seed, k = k, windowed = windowed)
  out <- list(days = days, tags = tag_curve, summary = summary, tags_needed = tags_needed, settings = settings)
  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(days, file.path(output_folder, "Sample_size_days.csv"), row.names = FALSE)
    utils::write.csv(summary, file.path(output_folder, "Sample_size.csv"), row.names = FALSE)
    if (!is.null(tag_curve)) utils::write.csv(tag_curve, file.path(output_folder, "Sample_size_tags.csv"), row.names = FALSE)
  }
  out
}

#' Plot how many days and tags are needed
#'
#' `plot_sample_size` plots the result of [sample_size()]: how close the time
#' budget of blocks of consecutive days comes to the whole record's, for each
#' tag ("days"), or that of subsets of tags to all tags' ("tags").
#'
#' @param needed The result of [sample_size()].
#' @param type "days" (the default) or "tags".
#'
#' @returns A ggplot object.
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' results <- results_table(kmeans_result, kmeans_data)
#' plot_sample_size(sample_size(results))
plot_sample_size <- function(needed, type = c("days", "tags")) {
  type <- match.arg(type)
  if (!is.list(needed) || !all(c("days", "summary", "settings") %in% names(needed))) stop("needed must be the result of sample_size().")
  target <- needed$settings$target
  unit <- if (isTRUE(needed$settings$windowed)) "windows" else "days"
  if (type == "tags") {
    t <- needed$tags
    if (is.null(t)) stop("The time budget of fewer tags needs at least 3 tags.")
    tn <- needed$tags_needed
    return(
      ggplot2::ggplot(t, ggplot2::aes(x = tags, y = psi)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = psi_low, ymax = psi_high), fill = "grey80") +
        ggplot2::geom_hline(yintercept = target, linetype = "22", colour = "grey30") +
        ggplot2::geom_line(linewidth = 0.9) +
        ggplot2::geom_point(size = 1.8) +
        ggplot2::scale_x_continuous(breaks = function(l) unique(round(pretty(l))), limits = c(1, NA)) +
        ggplot2::coord_cartesian(ylim = c(min(0, t$psi_low), 1)) +
        ggplot2::labs(
          x = "Tags", y = "PSi with all tags' time budget",
          title = "How many tags are needed",
          subtitle = paste0(
            "Line: mean of the subsets; band: 90% of them; dashed: PSi ", target, "\n",
            if (is.na(tn$tags_needed)) "Not reached on average" else paste0(tn$tags_needed, if (tn$tags_needed == 1) " tag reaches" else " tags reach", " it on average"),
            if (!is.na(tn$tags_needed_most)) paste0(", ", tn$tags_needed_most, " in 95% of subsets") else ""
          )
        ) +
        ggplot2::theme_bw()
    )
  }
  d <- needed$days
  s <- needed$summary
  tags <- unique(s$tag_ID)
  one <- length(tags) == 1
  label <- if (one) {
    paste0(
      "Tag ", tags, ": ", if (is.na(s$days_needed)) "not reached" else paste(s$days_needed, unit, "on average"),
      if (!is.na(s$days_needed_most)) paste0(", ", s$days_needed_most, " in 95% of blocks") else "", ", of ", s$days
    )
  } else {
    got <- s$days_needed[!is.na(s$days_needed)]
    missed <- sum(is.na(s$days_needed))
    paste0(
      if (length(got) == 0) {
        "No tag reached it"
      } else {
        paste0(
          toupper(substring(unit, 1, 1)), substring(unit, 2), " needed on average: median ", format(stats::median(got)),
          if (min(got) < max(got)) paste0(" (", min(got), " to ", max(got), ")") else ""
        )
      },
      if (missed > 0) paste0("; ", missed, " of ", length(tags), " tags didn't reach it") else paste0("; all ", length(tags), " tags reached it")
    )
  }
  p <- ggplot2::ggplot(mapping = ggplot2::aes(x = days, y = psi)) +
    ggplot2::geom_hline(yintercept = target, linetype = "22", colour = "grey30")
  if (one) {
    p <- p + ggplot2::geom_ribbon(data = d, ggplot2::aes(ymin = psi_low, ymax = psi_high), fill = "grey80") +
      ggplot2::geom_line(data = d, linewidth = 0.9)
  } else {
    each <- d[d$tag_ID != "All tags", , drop = FALSE]
    p <- p + ggplot2::geom_line(data = each, ggplot2::aes(group = tag_ID), colour = "grey60", linewidth = 0.5) +
      ggplot2::geom_line(data = d[d$tag_ID == "All tags", , drop = FALSE], linewidth = 1.1)
  }
  p +
    ggplot2::coord_cartesian(ylim = c(min(0, d$psi_low), 1)) +
    ggplot2::labs(
      x = paste0("Consecutive ", unit), y = "PSi with the whole record's time budget",
      title = paste0("How many ", unit, " are needed"),
      subtitle = paste0(
        if (one) "Line: mean of the blocks; band: 90% of them" else "Grey: each tag; black: their mean", "; dashed: PSi ", target, "\n", label
      )
    ) +
    ggplot2::theme_bw()
}

#' The settings of sample_size() from TRUE (the defaults), FALSE (NULL) or a
#' list or named vector of them
#' @noRd
sample_size_settings <- function(sample_size) {
  if (is.null(sample_size) || isFALSE(sample_size)) return(NULL)
  defaults <- list(target = 0.9)
  if (isTRUE(sample_size)) return(defaults)
  if (is.numeric(sample_size) && !is.null(names(sample_size))) sample_size <- as.list(sample_size)
  if (is.list(sample_size) && all(names(sample_size) %in% names(defaults))) {
    defaults[names(sample_size)] <- sample_size
    return(defaults)
  }
  stop("sample_size must be TRUE, FALSE or a list of sample_size() settings, e.g. list(target = 0.8).")
}

#' The methods text on the days and tags needed
#' @noRd
sample_size_methods <- function(target = 0.9, windowed = FALSE, tags = 1) {
  unit <- if (windowed) "window" else "day"
  paste0(
    "The ", unit, "s needed to describe each tag's time budget (the percentage of its ", unit, "s in each cluster) were found by comparing ",
    "every block of consecutive ", unit, "s with the whole record by the proportional similarity index (PSi; Bolnick et al. 2002): the ",
    "shortest block whose mean PSi reached ", target, ", and whose 5% quantile did",
    if (tags >= 3) paste0(
      "; and the tags needed, by comparing the mean time budget of subsets of tags (all subsets, or 1000 drawn at random) with that of ",
      "all tags"
    ) else "",
    "."
  )
}
