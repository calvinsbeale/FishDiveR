#' Check the clusters with a hidden Markov model
#'
#' `hmm_check` fits a hidden Markov model with as many states as clusters to
#' the data k-means clustered, and compares its states with the clusters:
#' a check that the behaviours k-means found aren't an artefact of treating
#' each day as independent.
#'
#' @details
#' K-means treats each day on its own, but an animal's behaviour on one day
#' depends on the day before: it tends to stay in a behaviour for several
#' days. A hidden Markov model (HMM; Langrock et al. 2012) allows for this:
#' each day is in one of k hidden states, each with its own distribution of
#' the daily data, and the chance of each state depends on the state the day
#' before. If the HMM's states are much the same days as the clusters, the
#' clusters don't depend on treating days as independent.
#'
#' The data are those k-means clustered: the numeric columns of
#' `kmeans_data`, standardised as k-means standardised them. These columns are
#' often strongly correlated (the daily depth statistics and the principal
#' component scores made from them), so they are turned into their principal
#' components, which are uncorrelated, and the first ones explaining
#' `variance` of the variance kept. Each state has a normal distribution for
#' each of these, independent within the state, with a standard deviation of
#' at least `min_sd` times the component's overall standard deviation, so a
#' state can't shrink onto a few identical days.
#'
#' Each tag's days are a sequence, broken where days are missing. The model is
#' fitted by the EM (Baum-Welch) algorithm, starting from the clusters: each
#' state's means and standard deviations those of a cluster, and the chances
#' of moving between states those between the clusters on consecutive days.
#' So state j starts as cluster j and, unless the data pull it elsewhere,
#' stays its counterpart. Each day's most likely state comes from the Viterbi
#' algorithm. The same distributions are also fitted without the dependence
#' between days (an independent mixture), and the two compared by the
#' Bayesian information criterion (BIC): a lower BIC for the HMM shows the
#' behaviours persist from day to day more than chance.
#'
#' The agreement is the percentage of days whose state is their cluster's
#' counterpart, and the adjusted Rand index (Hubert and Arabie 1985), which
#' doesn't depend on the states' labels: 1 for the same groups of days, about
#' 0 for groups no more alike than chance. With few days, the model has
#' little to go on, and a state may merge with another.
#'
#' @references Langrock, R., King, R., Matthiopoulos, J., Thomas, L.,
#'   Fortin, D., & Morales, J. M. (2012). Flexible and practical modeling of
#'   animal telemetry data: hidden Markov models and extensions. Ecology, 93,
#'   2336-2342.
#'
#'   Hubert, L., & Arabie, P. (1985). Comparing partitions. Journal of
#'   Classification, 2, 193-218.
#'
#' @param kmeans_result The result of [k_clustering()].
#' @param kmeans_data The data clustered, from [combine_data()].
#' @param variance The share of the variance of the standardised data the
#'   principal components kept must explain (default 0.9).
#' @param min_sd Each state's least standard deviation of each component, as
#'   a share of the component's overall standard deviation (default 0.1).
#' @param max_iter The most iterations of the EM algorithm (default 500).
#' @param tol The EM algorithm stops when the log-likelihood rises by less
#'   than this (default 1e-6, relative).
#' @param output Logical. If TRUE, each day's state is saved as
#'   'HMM_states_k=k.csv' and the agreement as 'HMM_check_k=k.csv' in
#'   `output_folder`. Defaults to FALSE.
#' @param output_folder The folder to save the csv files in, if
#'   `output = TRUE`.
#'
#' @returns A list of:
#'   * days: one row per day: 'tag_ID', 'date_only', 'sequence', 'cluster',
#'     'state' (the HMM's most likely state), 'agree' (whether the state is
#'     the cluster's counterpart) and 'probability' (the chance of that
#'     state given all the data).
#'   * clusters: one row per cluster: 'cluster', 'days', 'agree' (the
#'     percentage of its days in its state), 'state_days' (the days in its
#'     state), 'stay_kmeans' (the chance a day of the cluster is followed by
#'     another, from the clusters) and 'stay_hmm' (from the HMM's
#'     transitions), and 'duration_hmm' (the HMM's mean days in the state,
#'     1 / (1 - stay_hmm)); NA for a state no day is expected to follow.
#'   * transitions: the HMM's chance of each state (columns) on the day after
#'     each state (rows).
#'   * summary: one row: 'days', 'tags', 'sequences', 'components',
#'     'variance' (explained by them), 'agree' (\%), 'adjusted_rand',
#'     'loglik_hmm', 'bic_hmm', 'loglik_mixture', 'bic_mixture',
#'     'iterations' and 'converged'.
#'   * settings: k, variance, min_sd, max_iter, tol and standardise.
#'
#' @seealso [plot_hmm_check()] to plot it.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' check <- hmm_check(kmeans_result, kmeans_data)
#' check$summary
#' check$clusters
hmm_check <- function(kmeans_result,
                      kmeans_data,
                      variance = 0.9,
                      min_sd = 0.1,
                      max_iter = 500,
                      tol = 1e-6,
                      output = FALSE,
                      output_folder = NULL) {
  if (!is.list(kmeans_result) || is.null(kmeans_result$cluster)) stop("kmeans_result must be the result of k_clustering().")
  if (!is.data.frame(kmeans_data) || !all(c("tag_ID", "date_only") %in% names(kmeans_data))) {
    stop("kmeans_data must be the data clustered, from combine_data(), with 'tag_ID' and 'date_only' columns.")
  }
  if (nrow(kmeans_data) != length(kmeans_result$cluster)) stop("kmeans_data must be the data kmeans_result clustered: they have different numbers of days.")
  if ("window" %in% names(kmeans_data) && !all(is.na(kmeans_data$window))) {
    stop("The HMM follows days from one to the next, so it can't be used with windows. Use results with days.")
  }
  if (!is.numeric(variance) || length(variance) != 1 || is.na(variance) || variance <= 0 || variance > 1) stop("variance must be above 0 and at most 1, e.g. 0.9.")
  if (!is.numeric(min_sd) || length(min_sd) != 1 || is.na(min_sd) || min_sd <= 0) stop("min_sd must be above 0, e.g. 0.1.")
  if (!is.numeric(max_iter) || length(max_iter) != 1 || is.na(max_iter) || max_iter < 1) stop("max_iter must be a number of 1 or more.")
  if (!is.numeric(tol) || length(tol) != 1 || is.na(tol) || tol <= 0) stop("tol must be above 0, e.g. 1e-6.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")

  k <- n_clusters(kmeans_result)
  cluster <- as.integer(kmeans_result$cluster)
  standardise <- !isFALSE(kmeans_result$settings$standardise)

  # The data k-means clustered, as it standardised them
  x <- as.matrix(kmeans_data[vapply(kmeans_data, is.numeric, logical(1))])
  if (standardise) {
    varies <- apply(x, 2, function(v) length(unique(v)) > 1)
    x[, varies] <- scale(x[, varies])
  }
  x <- x[, apply(x, 2, function(v) stats::sd(v) > 0), drop = FALSE]
  if (ncol(x) == 0) stop("kmeans_data has no numeric columns that vary.")

  # Their principal components explaining `variance`
  pca <- stats::prcomp(x, center = TRUE, scale. = FALSE)
  explained <- cumsum(pca$sdev^2) / sum(pca$sdev^2)
  m <- min(which(explained >= variance - 1e-9), ncol(pca$x))
  z <- pca$x[, seq_len(m), drop = FALSE]

  # Each tag's days in order, broken where days are missing
  order_i <- order(kmeans_data$tag_ID, as.Date(kmeans_data$date_only))
  tag <- as.character(kmeans_data$tag_ID)[order_i]
  date <- as.Date(kmeans_data$date_only)[order_i]
  new_seq <- c(TRUE, tag[-1] != tag[-length(tag)] | as.numeric(diff(date)) != 1)
  sequence <- cumsum(new_seq)
  z <- z[order_i, , drop = FALSE]
  cl <- cluster[order_i]
  seqs <- split(seq_along(sequence), sequence)

  # Start from the clusters
  floor_sd <- min_sd * apply(z, 2, stats::sd)
  floor_sd[!is.finite(floor_sd) | floor_sd <= 0] <- 1e-6
  start <- list(
    mu = t(vapply(seq_len(k), function(j) if (any(cl == j)) colMeans(z[cl == j, , drop = FALSE]) else colMeans(z), numeric(m))),
    sd = t(vapply(seq_len(k), function(j) {
      s <- if (sum(cl == j) > 1) apply(z[cl == j, , drop = FALSE], 2, stats::sd) else floor_sd
      pmax(s, floor_sd)
    }, numeric(m))),
    delta = (tabulate(cl, k) + 1) / (length(cl) + k)
  )
  counts <- matrix(1, k, k)
  for (s in seqs) if (length(s) > 1) for (t in 2:length(s)) counts[cl[s[t - 1]], cl[s[t]]] <- counts[cl[s[t - 1]], cl[s[t]]] + 1
  start$gamma <- counts / rowSums(counts)
  if (m == 1) {
    start$mu <- matrix(start$mu, k, 1)
    start$sd <- matrix(start$sd, k, 1)
  }

  hmm <- fit_hmm(z, seqs, start, floor_sd, max_iter, tol, independent = FALSE)
  mixture <- fit_hmm(z, seqs, start, floor_sd, max_iter, tol, independent = TRUE)
  state <- integer(length(cl))
  for (s in seqs) state[s] <- viterbi(hmm, z[s, , drop = FALSE])
  post <- hmm$posterior

  n <- nrow(z)
  n_par_mix <- 2 * k * m + (k - 1)
  n_par_hmm <- n_par_mix + k * (k - 1)
  days <- data.frame(
    tag_ID = tag, date_only = date, sequence = sequence, cluster = cl, state = state,
    agree = state == cl, probability = post[cbind(seq_len(n), state)],
    stringsAsFactors = FALSE
  )
  # Chance a cluster's day is followed by the same cluster, from the clusters
  follow <- matrix(0, k, k)
  for (s in seqs) if (length(s) > 1) for (t in 2:length(s)) follow[cl[s[t - 1]], cl[s[t]]] <- follow[cl[s[t - 1]], cl[s[t]]] + 1
  stay_kmeans <- ifelse(rowSums(follow) > 0, diag(follow) / rowSums(follow), NA_real_)
  # Unknown for a state no day is expected to follow
  stay_hmm <- ifelse(round(hmm$from) >= 1, diag(hmm$gamma), NA_real_)
  clusters <- data.frame(
    cluster = seq_len(k),
    days = tabulate(cl, k),
    agree = vapply(seq_len(k), function(j) if (any(cl == j)) 100 * mean(state[cl == j] == j) else NA_real_, numeric(1)),
    state_days = tabulate(state, k),
    stay_kmeans = stay_kmeans,
    stay_hmm = stay_hmm,
    duration_hmm = ifelse(!is.na(stay_hmm) & stay_hmm < 1, 1 / (1 - stay_hmm), NA_real_)
  )
  transitions <- hmm$gamma
  dimnames(transitions) <- list(from = paste("State", seq_len(k)), to = paste("State", seq_len(k)))
  summary <- data.frame(
    days = n, tags = length(unique(tag)), sequences = length(seqs), components = m, variance = explained[m],
    agree = 100 * mean(state == cl), adjusted_rand = adjusted_rand(cl, state),
    loglik_hmm = hmm$loglik, bic_hmm = -2 * hmm$loglik + n_par_hmm * log(n),
    loglik_mixture = mixture$loglik, bic_mixture = -2 * mixture$loglik + n_par_mix * log(n),
    iterations = hmm$iterations, converged = hmm$converged
  )
  settings <- list(k = k, variance = variance, min_sd = min_sd, max_iter = max_iter, tol = tol, standardise = standardise)
  out <- list(days = days, clusters = clusters, transitions = transitions, summary = summary, settings = settings)
  if (isTRUE(output)) {
    dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(days, file.path(output_folder, paste0("HMM_states_k=", k, ".csv")), row.names = FALSE)
    utils::write.csv(clusters, file.path(output_folder, paste0("HMM_check_k=", k, ".csv")), row.names = FALSE)
  }
  out
}

#' Each day's log density in each state (rows days, columns states)
#' @noRd
hmm_log_dens <- function(z, mu, sd) {
  k <- nrow(mu)
  vapply(seq_len(k), function(j) {
    rowSums(stats::dnorm(z, matrix(mu[j, ], nrow(z), ncol(z), byrow = TRUE), matrix(sd[j, ], nrow(z), ncol(z), byrow = TRUE), log = TRUE))
  }, numeric(nrow(z)))
}

#' Fit a normal HMM (or, independent = TRUE, a mixture) to the rows of z in
#' the sequences seqs by EM, from start (mu, sd, delta, gamma)
#' @noRd
fit_hmm <- function(z, seqs, start, floor_sd, max_iter, tol, independent = FALSE) {
  mu <- start$mu
  sd <- start$sd
  delta <- start$delta
  gamma <- if (independent) matrix(delta, length(delta), length(delta), byrow = TRUE) else start$gamma
  k <- length(delta)
  n <- nrow(z)
  old_ll <- -Inf
  converged <- FALSE
  iter <- 0
  repeat {
    iter <- iter + 1
    logb <- hmm_log_dens(z, matrix(mu, k), matrix(sd, k))
    if (is.null(dim(logb))) logb <- matrix(logb, nrow = 1)
    post <- matrix(0, n, k)
    xi <- matrix(0, k, k)
    first <- numeric(k)
    ll <- 0
    for (s in seqs) {
      lb <- logb[s, , drop = FALSE]
      offset <- apply(lb, 1, max)
      b <- exp(lb - offset)
      len <- length(s)
      if (independent) {
        p <- sweep(b, 2, delta, "*")
        tot <- rowSums(p)
        post[s, ] <- p / tot
        ll <- ll + sum(log(tot) + offset)
        next
      }
      alpha <- matrix(0, len, k)
      scale <- numeric(len)
      a <- delta * b[1, ]
      scale[1] <- sum(a)
      alpha[1, ] <- a / scale[1]
      if (len > 1) for (t in 2:len) {
        a <- as.vector(alpha[t - 1, ] %*% gamma) * b[t, ]
        scale[t] <- sum(a)
        alpha[t, ] <- a / scale[t]
      }
      beta <- matrix(1, len, k)
      if (len > 1) for (t in (len - 1):1) {
        bb <- as.vector(gamma %*% (b[t + 1, ] * beta[t + 1, ]))
        beta[t, ] <- bb / scale[t + 1]
      }
      g <- alpha * beta
      g <- g / rowSums(g)
      post[s, ] <- g
      first <- first + g[1, ]
      if (len > 1) for (t in 1:(len - 1)) {
        e <- gamma * outer(alpha[t, ], b[t + 1, ] * beta[t + 1, ])
        xi <- xi + e / sum(e)
      }
      ll <- ll + sum(log(scale) + offset)
    }
    # M step
    weight <- colSums(post)
    for (j in seq_len(k)) {
      if (weight[j] < 1e-8) next
      mu[j, ] <- colSums(post[, j] * z) / weight[j]
      v <- colSums(post[, j] * sweep(z, 2, mu[j, ])^2) / weight[j]
      sd[j, ] <- pmax(sqrt(v), floor_sd)
    }
    if (independent) {
      delta <- weight / n
      gamma <- matrix(delta, k, k, byrow = TRUE)
    } else {
      delta <- first / length(seqs)
      rs <- rowSums(xi)
      gamma <- xi / pmax(rs, 1e-300)
      gamma[rs <= 0, ] <- 1 / k
    }
    if (abs(ll - old_ll) < tol * (abs(ll) + tol)) {
      converged <- TRUE
      break
    }
    if (iter >= max_iter) break
    old_ll <- ll
  }
  list(mu = mu, sd = sd, delta = delta, gamma = gamma, loglik = ll, posterior = post, iterations = iter, converged = converged, from = rowSums(xi))
}

#' The most likely states of the rows of z, one sequence, by the Viterbi
#' algorithm
#' @noRd
viterbi <- function(fit, z) {
  k <- length(fit$delta)
  logb <- hmm_log_dens(z, matrix(fit$mu, k), matrix(fit$sd, k))
  if (is.null(dim(logb))) logb <- matrix(logb, nrow = 1)
  len <- nrow(z)
  lg <- log(fit$gamma)
  v <- matrix(-Inf, len, k)
  back <- matrix(0L, len, k)
  v[1, ] <- log(fit$delta) + logb[1, ]
  if (len > 1) for (t in 2:len) {
    for (j in seq_len(k)) {
      cand <- v[t - 1, ] + lg[, j]
      back[t, j] <- which.max(cand)
      v[t, j] <- max(cand) + logb[t, j]
    }
  }
  path <- integer(len)
  path[len] <- which.max(v[len, ])
  if (len > 1) for (t in (len - 1):1) path[t] <- back[t + 1, path[t + 1]]
  path
}

#' Plot the HMM check
#'
#' `plot_hmm_check` plots the result of [hmm_check()]: each tag's days
#' coloured by their k-means cluster and their HMM state, one above the other
#' ("timeline"), or the percentage of each cluster's days in each state
#' ("agreement").
#'
#' @param check The result of [hmm_check()].
#' @param type "timeline" (the default) or "agreement".
#' @param palette The cluster colours, as in [plot_cluster_TDR()].
#'
#' @returns A ggplot object.
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' kmeans_data <- readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds"))
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#' check <- hmm_check(kmeans_result, kmeans_data)
#' plot_hmm_check(check)
#' plot_hmm_check(check, type = "agreement")
plot_hmm_check <- function(check, type = c("timeline", "agreement"), palette = "default") {
  type <- match.arg(type)
  if (!is.list(check) || !all(c("days", "clusters", "summary", "settings") %in% names(check))) {
    stop("check must be the result of hmm_check().")
  }
  k <- check$settings$k
  d <- check$days
  s <- check$summary
  subtitle <- paste0(
    "Agreement ", round(s$agree), "% of ", s$days, " days; adjusted Rand index ", formatC(s$adjusted_rand, format = "f", digits = 2),
    "\nThe BIC ", if (s$bic_hmm < s$bic_mixture) "favours" else "doesn't favour", " persistence between days"
  )
  colours <- stats::setNames(cluster_palette(k, palette), seq_len(k))
  if (type == "timeline") {
    long <- rbind(
      data.frame(tag_ID = d$tag_ID, date_only = d$date_only, row = "K-means cluster", value = d$cluster),
      data.frame(tag_ID = d$tag_ID, date_only = d$date_only, row = "HMM state", value = d$state)
    )
    long$row <- factor(long$row, levels = c("HMM state", "K-means cluster"))
    long$value <- factor(long$value, levels = seq_len(k))
    ggplot2::ggplot(long, ggplot2::aes(x = date_only, y = row, fill = value)) +
      ggplot2::geom_tile(height = 0.85) +
      ggplot2::scale_fill_manual(values = colours, drop = FALSE, name = "Cluster / state") +
      ggplot2::facet_wrap(~tag_ID, ncol = 1, scales = "free_x") +
      ggplot2::labs(x = NULL, y = NULL, title = "Clusters and HMM states", subtitle = subtitle) +
      ggplot2::theme_bw() +
      ggplot2::theme(panel.grid = ggplot2::element_blank())
  } else {
    tab <- as.data.frame(table(cluster = factor(d$cluster, levels = seq_len(k)), state = factor(d$state, levels = seq_len(k))))
    totals <- tapply(tab$Freq, tab$cluster, sum)
    tab$pct <- ifelse(totals[as.character(tab$cluster)] > 0, 100 * tab$Freq / totals[as.character(tab$cluster)], NA_real_)
    tab$label <- ifelse(tab$Freq > 0, paste0(round(tab$pct), "%\n(", tab$Freq, ")"), "")
    ggplot2::ggplot(tab, ggplot2::aes(x = state, y = cluster, fill = pct)) +
      ggplot2::geom_tile(colour = "white") +
      ggplot2::geom_text(ggplot2::aes(label = label), size = 3.2) +
      ggplot2::scale_fill_gradient(low = "white", high = "#2c7bb6", limits = c(0, 100), na.value = "grey90", name = "% of the\ncluster's days") +
      ggplot2::scale_y_discrete(limits = rev) +
      ggplot2::labs(x = "HMM state", y = "K-means cluster", title = "Each cluster's days in each HMM state", subtitle = subtitle) +
      ggplot2::coord_equal() +
      ggplot2::theme_bw() +
      ggplot2::theme(panel.grid = ggplot2::element_blank())
  }
}

#' The methods text on the HMM check
#' @noRd
hmm_methods <- function(check = NULL, variance = 0.9) {
  base <- paste0(
    "As a check on the clusters, a hidden Markov model (Langrock et al. 2012) with as many states as clusters was fitted to the ",
    "principal components of the standardised data clustered that explained ", round(100 * variance), "% of their variance, each state with an independent ",
    "normal distribution for each, each tag's days a sequence broken where days were missing. It was fitted by the EM algorithm ",
    "from the clusters, each day's most likely state found by the Viterbi algorithm, and the states compared with the clusters by ",
    "the percentage of days in their cluster's state and the adjusted Rand index (Hubert and Arabie 1985). The model was compared ",
    "with an independent mixture of the same distributions by the Bayesian information criterion."
  )
  if (is.null(check)) return(base)
  s <- check$summary
  paste0(
    base, " The states agreed with the clusters on ", round(s$agree), "% of days (adjusted Rand index ",
    formatC(s$adjusted_rand, format = "f", digits = 2), "), and the BIC ", if (s$bic_hmm < s$bic_mixture) "favoured" else "did not favour",
    " the model with dependence between days (", round(s$bic_hmm, 1), " against ", round(s$bic_mixture, 1), ")."
  )
}
