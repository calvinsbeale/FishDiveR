#' Save a clustering as a model to classify new tags
#'
#' `cluster_model` keeps what is needed to put the days of other tags into the
#' clusters found by [k_clustering()]: the principal components of the
#' wavelet statistics from [pca_results()], the standardisation of the
#' k-means input and the cluster centres. Use [classify_days()] to classify
#' new tags with it.
#'
#' @details
#' The model is small (it holds no records or statistics of the days, only
#' each day's cluster and distance from its centre), so it can be shared, e.g.
#' with a paper, for others to classify their tags into the same behaviours.
#'
#' It also keeps the settings each tag of the model was analysed with (day
#' definition, wavelet periods, sampling interval, gap handling, surface
#' threshold and day and night), when `data_folder` is given, so that
#' [classify_days()] can warn when a new tag was analysed differently.
#'
#' As a check, the model classifies its own days: each should be in the
#' cluster k-means put it in, as k-means puts each day in the cluster with the
#' nearest centre.
#'
#' @param pc_results The PCA of the wavelet statistics, from [pca_results()].
#' @param kmeans_data The data clustered by [k_clustering()], from
#'   [combine_data()].
#' @param kmeans_result The k-means result from [k_clustering()].
#' @param data_folder Optional. The folder holding each tag's folder, to keep
#'   the settings each tag was analysed with.
#' @param output TRUE or FALSE. Save the model as
#'   `cluster_model_k=<k>.rds`, in the same folder as the k-means results.
#' @param output_folder The folder to save it in, as given to
#'   [k_clustering()].
#' @param verbose TRUE or FALSE. Report progress.
#'
#' @returns A list of class 'FishDiveR_model' with:
#'   * 'k' the number of clusters, 'tags' the tags of the model and 'days' the
#'     number of days clustered
#'   * 'pca' the variables, centre, scale and loadings of the principal
#'     components
#'   * 'kmeans' the variables, centre and scale used to standardise them, and
#'     the cluster 'centers'
#'   * 'clusters' the days in each cluster and the largest distance of a day
#'     from its centre
#'   * 'training' each day's tag, date, cluster and distance from its centre
#'   * 'settings' each tag's settings, if `data_folder` was given
#'   * 'version' the FishDiveR version and 'created' the date
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' model <- cluster_model(
#'   pc_results = readRDS(file.path(filepath, "data/4_PCA/pc_results.rds")),
#'   kmeans_data = readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds")),
#'   kmeans_result = readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds")),
#'   data_folder = filepath
#' )
#' model
cluster_model <- function(pc_results,
                          kmeans_data,
                          kmeans_result,
                          data_folder = NULL,
                          output = FALSE,
                          output_folder = NULL,
                          verbose = FALSE) {
  if (!inherits(pc_results, "PCA") || is.null(pc_results$svd$V) || is.null(pc_results$call$centre)) {
    stop("pc_results must be the output of pca_results().")
  }
  if (!is.data.frame(kmeans_data)) stop("kmeans_data must be the data frame clustered by k_clustering().")
  if (!is.list(kmeans_result) || is.null(kmeans_result$cluster) || is.null(kmeans_result$centers)) {
    stop("kmeans_result must be the output of k_clustering().")
  }
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")

  # The k-means input, as in k_clustering()
  numeric_data <- kmeans_data[, vapply(kmeans_data, is.numeric, logical(1)), drop = FALSE]
  variables <- names(numeric_data)
  if (!identical(variables, colnames(kmeans_result$centers)) || nrow(numeric_data) != length(kmeans_result$cluster)) {
    stop("kmeans_data is not the data clustered in kmeans_result: they have different variables or days.")
  }
  pcs <- grep("^PC[0-9]+$", variables, value = TRUE)
  if (length(pcs) == 0) stop("kmeans_data has no principal component scores (PC1, PC2, ...).")
  depth_variables <- setdiff(variables, pcs)

  # The principal components, as computed in run_pca(): scores are the
  # centred and scaled variables times the loadings
  loadings <- pc_results$svd$V
  pc_variables <- colnames(pc_results$call$X)
  n_pcs <- as.integer(sub("PC", "", pcs))
  if (!identical(n_pcs, seq_along(pcs)) || length(pcs) > ncol(loadings)) {
    stop("The principal component scores in kmeans_data (", paste(pcs, collapse = ", "), ") don't match pc_results.")
  }
  loadings <- loadings[, seq_along(pcs), drop = FALSE]
  dimnames(loadings) <- list(pc_variables, pcs)
  pca <- list(
    variables = pc_variables,
    centre = stats::setNames(as.numeric(pc_results$call$centre), pc_variables),
    scale = stats::setNames(as.numeric(pc_results$call$ecart.type), pc_variables),
    loadings = loadings,
    variance = unname(pc_results$eig[length(pcs), "cumulative percentage of variance"]),
    standardise = isTRUE(pc_results$call$scale.unit)
  )
  scores <- project_pca(pc_results$call$X, pca)
  if (nrow(scores) != nrow(numeric_data) ||
    !isTRUE(all.equal(unname(scores), unname(as.matrix(numeric_data[, pcs, drop = FALSE])), tolerance = 1e-6))) {
    stop("The principal component scores in kmeans_data are not those of pc_results. Use the pc_results, kmeans_data and kmeans_result of the same analysis.")
  }

  # The standardisation of the k-means input, as in k_clustering(): columns
  # with one value are left as they are
  standardise <- kmeans_result$settings$standardise
  if (is.null(standardise)) {
    standardise <- TRUE
    if (verbose) message("kmeans_result doesn't say whether its input was standardised: assuming it was, as by default.")
  }
  centre <- stats::setNames(rep(0, length(variables)), variables)
  scale <- stats::setNames(rep(1, length(variables)), variables)
  if (isTRUE(standardise)) {
    for (v in variables) {
      if (length(unique(numeric_data[[v]])) > 1) {
        s <- scale(numeric_data[[v]])
        centre[v] <- attr(s, "scaled:center")
        scale[v] <- attr(s, "scaled:scale")
      }
    }
  }
  centers <- kmeans_result$centers
  rownames(centers) <- seq_len(nrow(centers))

  # Each day's nearest centre, which should be its own cluster
  nearest <- nearest_centre(standardise_columns(numeric_data, centre, scale), centers)
  moved <- sum(nearest$cluster != kmeans_result$cluster)
  if (moved > 0) {
    warning(
      moved, " of the ", length(nearest$cluster), " days are nearer the centre of another cluster than their own. ",
      "Check that kmeans_data and kmeans_result are from the same k-means run."
    )
  }
  clusters_of <- as.integer(kmeans_result$cluster)
  training <- data.frame(
    tag_ID = if (!is.null(kmeans_data$tag_ID)) as.character(kmeans_data$tag_ID) else NA_character_,
    date_only = if (!is.null(kmeans_data$date_only)) as.Date(kmeans_data$date_only) else as.Date(NA),
    window = if (!is.null(kmeans_data$window)) as.character(kmeans_data$window) else NA_character_,
    cluster = clusters_of,
    distance = nearest$distance_to[cbind(seq_along(clusters_of), clusters_of)]
  )
  clusters <- data.frame(
    cluster = seq_len(nrow(centers)),
    days = tabulate(clusters_of, nbins = nrow(centers)),
    max_distance = vapply(seq_len(nrow(centers)), function(cl) {
      d <- training$distance[training$cluster == cl]
      if (length(d)) max(d) else NA_real_
    }, numeric(1))
  )

  tags <- unique(training$tag_ID[!is.na(training$tag_ID)])
  model <- list(
    k = nrow(centers),
    tags = tags,
    days = nrow(training),
    pca = pca,
    kmeans = list(
      variables = variables,
      depth_variables = depth_variables,
      standardise = isTRUE(standardise),
      centre = centre,
      scale = scale,
      centers = centers
    ),
    clusters = clusters,
    training = training,
    windowed = !is.null(kmeans_data$window),
    wavelet = list(LP = attr(pc_results, "LP"), UP = attr(pc_results, "UP"), SO = attr(pc_results, "SO")),
    settings = if (!is.null(data_folder)) tag_settings_table(data_folder, tags) else NULL,
    version = as.character(utils::packageVersion("FishDiveR")),
    created = Sys.Date()
  )
  class(model) <- c("FishDiveR_model", "list")

  if (isTRUE(output)) {
    folder <- if (length(tags) == 1) file.path(output_folder, tags, "5_k-means") else file.path(output_folder, "Combined_tags", "5_k-means")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    file <- file.path(folder, paste0("cluster_model_k=", model$k, ".rds"))
    saveRDS(model, file)
    if (verbose) message("Output file: ", file)
  }
  model
}

#' @export
print.FishDiveR_model <- function(x, ...) {
  cat(
    "FishDiveR cluster model: ", x$k, " clusters of ", x$days, " days from ", length(x$tags), " tag(s) (",
    paste(utils::head(x$tags, 5), collapse = ", "), if (length(x$tags) > 5) ", ...", ")\n",
    length(x$pca$variables), " wavelet statistics in ", ncol(x$pca$loadings), " principal components (",
    round(x$pca$variance, 1), "% of the variance), and ", length(x$kmeans$depth_variables), " depth statistics\n",
    "Made with FishDiveR ", x$version, " on ", format(x$created), "\n",
    sep = ""
  )
  print(x$clusters, row.names = FALSE)
  invisible(x)
}

#' Classify the days of new tags with a saved cluster model
#'
#' `classify_days` puts each day of the tags in `tag_vector` into the cluster
#' of a model from [cluster_model()], without clustering again. Each day's
#' wavelet statistics are projected onto the model's principal components,
#' and with its depth statistics standardised as the model's were, the day is
#' put in the cluster with the nearest centre, as k-means does.
#'
#' The tags need their wavelet and depth statistics, from
#' [create_wavelet_stats()] and [create_depth_stats()], made with the same
#' settings as the model's tags: the same wavelet periods (which is required),
#' and ideally the same sampling interval (or [thin_archive()] interval), day
#' definition, gap handling, surface threshold and day and night. The function
#' warns of any settings that differ from the model's.
#'
#' @details
#' A day is flagged as `unusual` when it is farther from its cluster's centre
#' than any of the model's own days in that cluster: it may be a behaviour the
#' model hasn't seen. `percentile` is the percentage of the model's days in
#' that cluster that are nearer the centre than it.
#'
#' The cluster numbers are those of the model, so the result can be given to
#' [plot_cluster_TDR()], [plot_clusters()], [results_table()] and
#' [methods_text()] as `kmeans_result`, and compared with a new clustering by
#' [compare_clusters()].
#'
#' @param model A model from [cluster_model()], or the path of a saved one.
#' @param tag_vector The tags to classify.
#' @param data_folder The folder holding each tag's folder.
#' @param output TRUE or FALSE. Save the classification in
#'   'Classified/5_k-means' in `output_folder`: each day
#'   (`Classified_days_k=<k>.csv`), the days of each tag in each cluster
#'   (`Classified_summary_k=<k>.csv`), and, as for a k-means result, the
#'   result (`kmeans_result.rds`) and the days' depth statistics and principal
#'   component scores (`combined_stats.rds`).
#' @param output_folder The folder to save in.
#' @param verbose TRUE or FALSE. Report progress.
#'
#' @returns A list like that of [k_clustering()], with each day's 'cluster',
#'   'distances' from its cluster centre, 'tag_ID' and 'date_only', the
#'   model's 'centers', the days in each cluster ('size'), and 'days', a data
#'   frame of each day's tag, date, cluster, distance, percentile and whether
#'   it is unusual.
#'
#' @export
#'
#' @examples
#' filepath <- system.file("extdata", package = "FishDiveR")
#' model <- cluster_model(
#'   pc_results = readRDS(file.path(filepath, "data/4_PCA/pc_results.rds")),
#'   kmeans_data = readRDS(file.path(filepath, "data/5_k-means/combined_stats.rds")),
#'   kmeans_result = readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds")),
#'   data_folder = filepath
#' )
#'
#' # Classify a tag with the model. Here it is the model's own tag, so each
#' # day is put in the cluster k-means found for it
#' classified <- classify_days(model, tag_vector = "data", data_folder = filepath)
#' classified$days
classify_days <- function(model,
                          tag_vector,
                          data_folder,
                          output = FALSE,
                          output_folder = NULL,
                          verbose = FALSE) {
  model_file <- NULL
  if (is.character(model) && length(model) == 1) {
    if (!file.exists(model)) stop("No model file at ", model)
    model_file <- normalizePath(model, winslash = "/")
    model <- readRDS(model)
  }
  if (!inherits(model, "FishDiveR_model")) stop("model must be from cluster_model(), or the path of a saved one.")
  if (!is.character(tag_vector) || length(tag_vector) == 0) stop("tag_vector must be a character vector of tag IDs.")
  if (missing(data_folder) || is.null(data_folder)) stop("data_folder must be provided.")
  if (isTRUE(output) && is.null(output_folder)) stop("When output = TRUE, output_folder must be provided.")

  days <- lapply(tag_vector, function(tag) classify_tag_data(model, tag, data_folder, verbose))
  days <- do.call(rbind, days)
  if (is.null(days) || nrow(days) == 0) stop("No days to classify.")

  # Principal component scores, then the standardised k-means input
  scores <- project_pca(days[, model$pca$variables, drop = FALSE], model$pca)
  input <- cbind(days[, model$kmeans$depth_variables, drop = FALSE], as.data.frame(scores))
  input <- input[, model$kmeans$variables, drop = FALSE]
  nearest <- nearest_centre(standardise_columns(input, model$kmeans$centre, model$kmeans$scale), model$kmeans$centers)

  # Distances this close are equal: those of the model's own days are
  # recalculated, and differ from the saved ones by rounding
  tolerance <- function(d) 1e-8 * pmax(1, d)
  training <- model$training
  percentile <- mapply(function(cl, d) {
    own <- training$distance[training$cluster == cl]
    if (length(own)) 100 * mean(own < d - tolerance(d)) else NA_real_
  }, nearest$cluster, nearest$distance)
  farthest <- model$clusters$max_distance[nearest$cluster]
  result_days <- data.frame(
    tag_ID = days$tag_ID,
    date_only = days$date_only,
    window = if (!is.null(days$window)) days$window else NA_character_,
    cluster = nearest$cluster,
    distance = nearest$distance,
    percentile = round(percentile, 1),
    unusual = nearest$distance > farthest + tolerance(farthest)
  )
  result_days$unusual[is.na(result_days$unusual)] <- FALSE
  if (is.null(days$window)) result_days$window <- NULL
  n_unusual <- sum(result_days$unusual)

  result <- list(
    cluster = stats::setNames(result_days$cluster, paste(result_days$tag_ID, window_key(result_days$date_only, days$window))),
    centers = model$kmeans$centers,
    size = tabulate(result_days$cluster, nbins = model$k),
    distances = result_days$distance,
    tag_ID = result_days$tag_ID,
    date_only = result_days$date_only,
    window = if (!is.null(days$window)) result_days$window,
    days = result_days,
    settings = list(
      k = model$k,
      model = list(
        file = model_file,
        tags = model$tags,
        days = model$days,
        version = model$version,
        created = model$created,
        n_pcs = ncol(model$pca$loadings),
        variance = model$pca$variance,
        pca_standardise = model$pca$standardise,
        wavelet_stats = unique(gsub("^p[0-9]+_", "", model$pca$variables)),
        standardise = model$kmeans$standardise
      )
    )
  )
  class(result) <- c("FishDiveR_classified", "list")
  if (verbose) {
    message(
      "Classified ", nrow(result_days), " days of ", length(unique(result_days$tag_ID)), " tag(s) into ", model$k,
      " clusters; ", n_unusual, " are farther from their cluster's centre than any day of the model."
    )
  }

  if (isTRUE(output)) {
    # Saved as a k-means result and its data are, so the results functions
    # and the app's results step can use them
    folder <- file.path(output_folder, "Classified", "5_k-means")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    utils::write.csv(result_days, file.path(folder, paste0("Classified_days_k=", model$k, ".csv")), row.names = FALSE)
    utils::write.csv(classified_summary(result), file.path(folder, paste0("Classified_summary_k=", model$k, ".csv")), row.names = FALSE)
    saveRDS(result, file.path(folder, "kmeans_result.rds"))
    saveRDS(cbind(days[, intersect(c("tag_ID", "date_only", "window", model$kmeans$depth_variables), names(days))], as.data.frame(scores)), file.path(folder, "combined_stats.rds"))
    if (verbose) message("Output folder: ", folder)
  }
  result
}

#' @export
print.FishDiveR_classified <- function(x, ...) {
  cat(
    nrow(x$days), " days of ", length(unique(x$days$tag_ID)), " tag(s) classified into the ", x$settings$k,
    " clusters of a model of ", length(x$settings$model$tags), " tag(s); ", sum(x$days$unusual),
    " unusual (farther from their cluster's centre than any day of the model)\n",
    sep = ""
  )
  print(classified_summary(x), row.names = FALSE)
  invisible(x)
}

# Days of each tag in each cluster, and how many of them are unusual
classified_summary <- function(x) {
  d <- x$days
  grid <- expand.grid(cluster = seq_len(x$settings$k), tag_ID = unique(d$tag_ID), stringsAsFactors = FALSE)
  grid$days <- mapply(function(t, cl) sum(d$tag_ID == t & d$cluster == cl), grid$tag_ID, grid$cluster)
  grid$unusual <- mapply(function(t, cl) sum(d$tag_ID == t & d$cluster == cl & d$unusual), grid$tag_ID, grid$cluster)
  grid[, c("tag_ID", "cluster", "days", "unusual")]
}

# Principal component scores of the rows of X, a data frame of the PCA's
# variables. Missing values are replaced by the variable's mean in the PCA, as
# in run_pca()
project_pca <- function(X, pca) {
  X <- as.matrix(X[, pca$variables, drop = FALSE])
  for (j in seq_len(ncol(X))) {
    X[is.na(X[, j]), j] <- pca$centre[j]
  }
  Z <- sweep(sweep(X, 2, pca$centre, "-"), 2, pca$scale, "/")
  scores <- Z %*% pca$loadings
  colnames(scores) <- colnames(pca$loadings)
  scores
}

# The columns of a data frame centred and scaled, as a matrix
standardise_columns <- function(data, centre, scale) {
  X <- as.matrix(data[, names(centre), drop = FALSE])
  sweep(sweep(X, 2, centre, "-"), 2, scale, "/")
}

# The nearest centre of each row of X (Euclidean distance), with the
# distance to it and to every centre. From the differences, not
# a^2 + b^2 - 2ab, whose rounding is about 1e-7 for a day at the centre
nearest_centre <- function(X, centers) {
  distance_to <- vapply(seq_len(nrow(centers)), function(i) {
    sqrt(rowSums(sweep(X, 2, centers[i, ], "-")^2))
  }, numeric(nrow(X)))
  distance_to <- matrix(distance_to, nrow = nrow(X), ncol = nrow(centers))
  cluster <- max.col(-distance_to, ties.method = "first")
  list(cluster = cluster, distance = distance_to[cbind(seq_along(cluster), cluster)], distance_to = distance_to)
}

# The settings a tag was analysed with that affect its statistics, from its
# saved settings files: one row per tag, as text so they can be compared
tag_settings_table <- function(data_folder, tags) {
  rows <- lapply(tags, function(tag) {
    read <- function(...) {
      file <- file.path(data_folder, tag, ...)
      if (file.exists(file)) readRDS(file) else list()
    }
    import <- read("import_settings.rds")
    wavelet <- read("1_Wavelets", "wavelet_meta.rds")
    wave_stats <- read("3_Stats", "wavelet_stats_settings.rds")
    depth <- read("3_Stats", "depth_stats_settings.rds")
    value <- function(x) if (is.null(x) || length(x) == 0) NA_character_ else paste(format(x), collapse = " ")
    data.frame(
      tag_ID = tag,
      day_start = value(import$day_start),
      solar_longitude = value(import$solar_longitude),
      max_fill_mins = value(import$max_fill_mins),
      min_coverage = value(import$min_coverage),
      surface_offset = if (length(import) == 0) NA_character_ else describe_surface_offset(import$surface_offset),
      window = value(if (is.list(import$window)) describe_window(structure(import$window, class = "FishDiveR_diel_windows")) else import$window),
      sampling_s = value(wavelet$sampling_s),
      mask_ends = value(wave_stats$mask_ends),
      surface_threshold = value(depth$surface_threshold),
      diel = value(depth$diel),
      sunset_type = value(depth$sunset_type),
      sunrise_type = value(depth$sunrise_type),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

# Labels of the settings in tag_settings_table(), for warnings
setting_labels <- c(
  day_start = "day start (hour)",
  solar_longitude = "solar day longitude",
  max_fill_mins = "longest gap filled (min)",
  min_coverage = "minimum day coverage",
  surface_offset = "surface offset",
  window = "window",
  sampling_s = "wavelet sampling interval (s)",
  mask_ends = "masking of the record's ends",
  surface_threshold = "surface threshold (m)",
  diel = "day and night statistics",
  sunset_type = "sunset",
  sunrise_type = "sunrise"
)

# One tag's wavelet and depth statistics for the model's variables, after
# checking its settings against the model's
classify_tag_data <- function(model, tag, data_folder, verbose) {
  wave_file <- file.path(data_folder, tag, "3_Stats", paste0(tag, "_waveStats.csv"))
  depth_file <- file.path(data_folder, tag, "3_Stats", paste0(tag, "_depthStats.csv"))
  if (!file.exists(wave_file)) stop("Tag ", tag, " has no wavelet statistics. Run create_wavelet_stats() for it first.")
  if (!file.exists(depth_file)) stop("Tag ", tag, " has no depth statistics. Run create_depth_stats() for it first.")

  # The wavelet periods must match, or the wavelet statistics differ
  meta_file <- file.path(data_folder, tag, "1_Wavelets", "wavelet_meta.rds")
  if (file.exists(meta_file) && !is.null(model$wavelet$LP)) {
    meta <- readRDS(meta_file)
    same <- isTRUE(all.equal(c(meta$LP, meta$UP, meta$SO), c(model$wavelet$LP, model$wavelet$UP, model$wavelet$SO)))
    if (!same) {
      stop(
        "Tag ", tag, "'s wavelet has periods from ", meta$LP, " min to ", meta$UP, " h with ", meta$SO,
        " suboctaves, but the model's has ", model$wavelet$LP, " min to ", model$wavelet$UP, " h with ", model$wavelet$SO,
        ". Run create_wavelet() for it with the model's periods."
      )
    }
  }

  # Other settings should match
  if (!is.null(model$settings)) {
    own <- tag_settings_table(data_folder, tag)
    differ <- character()
    for (s in setdiff(names(own), "tag_ID")) {
      used <- unique(model$settings[[s]])
      used <- used[!is.na(used)]
      if (length(used) > 0 && !is.na(own[[s]]) && !(own[[s]] %in% used)) {
        differ <- c(differ, paste0(setting_labels[[s]], " ", own[[s]], " (model: ", paste(used, collapse = ", "), ")"))
      }
    }
    if (length(differ) > 0) {
      warning(
        "Tag ", tag, " was analysed with different settings from the model's tags, so its days may be classified differently: ",
        paste(differ, collapse = "; "), ".",
        call. = FALSE
      )
    }
  }

  wave <- utils::read.csv(wave_file)
  depth <- utils::read.csv(depth_file)
  missing_wave <- setdiff(model$pca$variables, names(wave))
  if (length(missing_wave) > 0) {
    stop("Tag ", tag, "'s wavelet statistics have none of ", paste(utils::head(missing_wave, 3), collapse = ", "), if (length(missing_wave) > 3) ", ...", ", which the model uses.")
  }
  missing_depth <- setdiff(model$kmeans$depth_variables, names(depth))
  if (length(missing_depth) > 0) {
    diel <- any(grepl("diff$", missing_depth))
    stop(
      "Tag ", tag, "'s depth statistics have none of ", paste(missing_depth, collapse = ", "), ", which the model uses.",
      if (diel) " Run create_depth_stats() for it with diel = TRUE."
    )
  }

  # Days split into windows (see import_tag_data()'s window) can only be
  # classified with a model of windows, and whole days with a model of days
  tag_windowed <- "window" %in% names(wave)
  if (!is.null(model$windowed) && tag_windowed != model$windowed) {
    stop(
      "Tag ", tag, if (tag_windowed) "'s days are split into windows but the model's are whole days" else "'s statistics are of whole days but the model's are of windows",
      " (see import_tag_data()'s window). Import it again with the model's window, then run its later steps.",
      call. = FALSE
    )
  }
  if (tag_windowed != "window" %in% names(depth)) {
    stop("Tag ", tag, "'s wavelet and depth statistics differ in their windows. Run create_wavelet_stats() and create_depth_stats() again for it.", call. = FALSE)
  }

  # The days with both wavelet and depth statistics, as in combine_data()
  wave$date_only <- as.Date(wave$date_only)
  depth$date_only <- as.Date(depth$date_only)
  rows <- match(window_key(wave$date_only, wave$window), window_key(depth$date_only, depth$window))
  if (anyNA(rows)) {
    warning(sum(is.na(rows)), " day(s) of tag ", tag, " have wavelet but no depth statistics and are left out. Run create_depth_stats() again for it.", call. = FALSE)
  }
  data <- cbind(
    data.frame(tag_ID = tag, date_only = wave$date_only[!is.na(rows)], window = if (!is.null(wave$window)) wave$window[!is.na(rows)] else NA_character_, stringsAsFactors = FALSE),
    depth[rows[!is.na(rows)], model$kmeans$depth_variables, drop = FALSE],
    wave[!is.na(rows), model$pca$variables, drop = FALSE]
  )
  incomplete <- !stats::complete.cases(data[, model$kmeans$depth_variables, drop = FALSE])
  if (any(incomplete)) {
    warning(sum(incomplete), " day(s) of tag ", tag, " have missing depth statistics and are left out.", call. = FALSE)
    data <- data[!incomplete, , drop = FALSE]
  }
  if (is.null(wave$window)) data$window <- NULL
  rownames(data) <- NULL
  if (verbose) message("Tag ", tag, ": ", nrow(data), " days to classify.")
  data
}
