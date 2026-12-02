#' Plot the time-series depth records of the days closest to the centre of each
#' cluster
#'
#' `plot_clusters` plots the time-depth records of the days closest to the
#' centre of each of the clusters. Each cluster is plotted both individually,
#' and faceted together, with both a fixed y-axis and a free y-axis (depth).
#'
#' @name plot_clusters
#'
#' @import ggplot2
#' @importFrom patchwork wrap_plots
#' @importFrom utils head
#' @importFrom data.table uniqueN
#' @importFrom data.table setDT
#'
#' @inheritParams pca_data
#' @inheritParams plot_cluster_TDR
#' @param No_days Numerical. Number of days of each cluster to plot. Defaults to
#'   1.
#' @param color TRUE or FALSE. Output clusters coloured by cluster assignment.
#'   Defaults to TRUE.
#' @param diel_shade TRUE or FALSE. Output plot with night-time shading. Can
#'   be slow! Defaults to FALSE.
#'
#' @returns A plot list of all plots created of each cluster in the data. When
#'   output == TRUE this prints to file one figure for each Cluster with a fixed
#'   y-axis. Additionally outputs a facet plot of all clusters, and a free
#'   y-axis version of all plots.
#'
#' @export
#'
#' @examples
#' # Set file path
#' filepath <- system.file("extdata", package = "FishDiveR")
#'
#' # Load kmeans_result
#' kmeans_result <- readRDS(file.path(filepath, "data/5_k-means/kmeans_result.rds"))
#'
#' # Run plot_clusters function
#' plot_clusters(
#'   tag_vector = "data",
#'   data_folder = filepath,
#'   kmeans_result = kmeans_result,
#'   No_days = 1,
#'   every_nth = 10,
#'   every_s = 0,
#'   Y_lim = c(0, 300, 50),
#'   color = TRUE,
#'   diel_shade = FALSE,
#'   dpi = 100,
#'   output = TRUE,
#'   output_folder = tempdir(),
#'   verbose = TRUE
#' )
#'
# Function to prints to file one figure for each Cluster with a fixed y-axis. Additionally outputs a facet plot of all clusters, and a free y-axis version of all plots.
plot_clusters <- function(tag_vector = tag_list,
                          data_folder = NULL,
                          kmeans_result,
                          No_days = 1,
                          every_nth = 10,
                          every_s = 0,
                          Y_lim = c(0, 250, 50),
                          color = TRUE,
                          diel_shade = FALSE,
                          dpi = 300,
                          output = FALSE,
                          output_folder = NULL,
                          verbose = FALSE,
                          palette = "default") {
  # Check if tag_vector is a character vector
  if (!is.character(tag_vector)) {
    stop("tag_vector should be a vector of characters. Check input.")
  }
  if (is.null(data_folder)) stop("data_folder must be provided.")
  if (!is.list(kmeans_result)) {
    stop("kmeans_result must be a list. \n")
  }
  if ((!is.numeric(No_days) || No_days <= 0)) {
    stop("No_days must be a positive integer.")
  }
  if ((!is.numeric(every_nth) || every_nth <= 0)) {
    stop("every_nth must be a positive integer.")
  }
  if ((!is.numeric(every_s) || every_s < 0)) {
    stop("every_s must be a positive integer.")
  }
  # Check that Y_lim is numeric, positive and exactly 3 elements long
  if (!is.numeric(Y_lim) || length(Y_lim) != 3 || any(Y_lim < 0)) {
    stop("Y_lim must be a numeric vector of length 3 with non-negative values.")
  }
  if (!is.logical(color)) {
    stop("color must be TRUE or FALSE.")
  }
  if (!is.logical(diel_shade)) {
    stop("color must be TRUE or FALSE.")
  }
  if ((!is.numeric(dpi) || dpi <= 0)) {
    stop("dpi must be a positive integer.")
  }
  if (isTRUE(output) && is.null(output_folder)) {
    stop("When output = TRUE, output_folder must be provided.")
  }

  # Check k-means and tag vector match
  unique_tags <- unique(kmeans_result$tag_ID)

  # Check if all elements of tag_vector are present in unique_tags
  tags_match <- all(tag_vector %in% unique_tags)

  # Check if all elements of unique_tags are present in tag_vector
  tags_match_reverse <- all(unique_tags %in% tag_vector)

  # Print the results of the checks
  if ((tags_match & tags_match_reverse) == FALSE) {
    # Identify any tags that are in tag_vector but not in unique_tags
    missing_from_kmeans <- setdiff(tag_vector, unique_tags)
    if (length(missing_from_kmeans) > 0) {
      if (verbose) message("Tags in tag_vector but not in kmeans_result: ", missing_from_kmeans)
    }

    # Identify any tags that are in unique_tags but not in tag_vector
    missing_from_tag_vector <- setdiff(unique_tags, tag_vector)
    if (length(missing_from_tag_vector) > 0) {
      if (verbose) message("Tags in kmeans_result but not in tag_vector: ", missing_from_tag_vector)
    }

    stop("There is a mismatch between tag_vector and the tags in kmeans_result.")
  }

  # Initialize an empty list for storing data frames from each tag
  data_list <- list()

  # Figures are saved, so without an output folder they go to a temporary one
  if (is.null(output_folder)) output_folder <- tempdir()

  # Initialize an empty data frame for storing unique dates and tag IDs
  id_data <- data.frame(date_only = as.Date(character()), tag_ID = character(), stringsAsFactors = FALSE)

  # The days, or windows of days (see import_tag_data()'s window), of a tag's
  # archive
  archive_days_of <- function(archive, tag) {
    cols <- c("date_only", if ("window" %in% names(archive)) "window")
    out <- unique(as.data.frame(archive)[cols])
    data.frame(tag_ID = rep(tag, nrow(out)), out, stringsAsFactors = FALSE, row.names = NULL)
  }

  # Load the archives of the tags in 'tag_vector'
  if (length(tag_vector) > 1) { # Multiple tags

    # tag <- tag_vector[1]
    for (tag in tag_vector) {
      # Load the archive data for each tag
      archive_days <- readRDS(file.path(data_folder, tag, "archive_days.rds"))
      time_zone <- attr(archive_days, "time_zone")
      day_def <- get_day_definition(archive_days)
      archive_days$tag_ID <- tag # Add tag_ID column

      # Print maximum depth
      if (verbose) message(paste0("Tag ", tag, " Maximum depth is ", max(archive_days$depth)))

      # Calculate the time differences between consecutive records
      time_diffs <- diff(as.numeric(archive_days$date, units = "secs"))

      # Check if the original sampling frequency is consistent
      sampling_interval <- unique(time_diffs)

      if (length(sampling_interval) != 1) {
        stop("Error: The original data does not have a consistent sampling frequency.")
      }

      # Print sampling interval
      if (verbose) message(paste0("Data sampling interval is ", sampling_interval, " seconds"))

      if (every_s != 0) {
        # Using time, rather than number of rows to plot data.

        # Check if every_s is a multiple of the original sampling frequency
        if (every_s %% sampling_interval != 0) {
          stop(paste("Error: The specified sampling interval (", every_s, " seconds) is not a multiple of the original sampling interval (", sampling_interval, " seconds).", sep = ""))
        }

        # Get the first timestamp as a numeric value
        start_time <- as.numeric(archive_days$date[1])

        # Filter the dataset by checking if the difference between the current timestamp
        # and the start time is divisible by every_s (the desired interval)
        archive_days <- archive_days[as.numeric(archive_days$date - start_time) %% every_s == 0, ]

        # Print sampling interval
        if (verbose) message("Plotting every ", every_s, " seconds")
      } else {
        if (every_nth != 1) {
          # Subset to every nth record
          crop_sq <- seq(every_nth, nrow(archive_days), by = every_nth)
          archive_days <- archive_days[crop_sq, ]

          # Print sampling interval
          if (verbose) message("Plotting every ", every_nth, " records")
        } else {
          # Print sampling interval
          if (verbose) message("Plotting every record")
        }
      }

      # Times since local midnight, in the tag's own time zone, before tags
      # with different time zones are combined
      archive_days <- add_day_times(archive_days, time_zone, day_def)

      # Fix the time zone to UTC before adding to list to prevent sunrise and sunset changing
      if ("sunrise" %in% names(archive_days)) {
        archive_days$sunrise <- lubridate::force_tz(archive_days$sunrise, "UTC")
        archive_days$sunset <- lubridate::force_tz(archive_days$sunset, "UTC")
      }

      # Append to the list
      data_list[[tag]] <- archive_days

      # Extract unique dates for the current tag and create a temp dataframe
      temp_id_data <- archive_days_of(archive_days, tag)

      # Combine with the id_data dataframe
      id_data <- if (nrow(id_data) == 0) temp_id_data else rbind(id_data, temp_id_data)

      rm(archive_days, sampling_interval, temp_id_data)
    }

    # Combine all tag data frames into one after processing each tag. Now re-sampled at every_nth data points
    # Tags with and without diel times have different columns
    all_archive_ts <- as.data.frame(data.table::rbindlist(data_list, use.names = TRUE, fill = TRUE))
  } else { # Single tag

    # Load the archive data for the single tag
    archive_days <- readRDS(file.path(data_folder, tag_vector, "archive_days.rds"))
    time_zone <- attr(archive_days, "time_zone")
    day_def <- get_day_definition(archive_days)
    archive_days$tag_ID <- tag_vector # Add tag_ID column

    if (verbose) message(paste0("Maximum depth is ", max(archive_days$depth)))

    # Calculate the time differences between consecutive records
    time_diffs <- diff(as.numeric(archive_days$date, units = "secs"))

    # Check if the original sampling frequency is consistent
    sampling_interval <- unique(time_diffs)

    if (length(sampling_interval) != 1) {
      stop("Error: The original data does not have a consistent sampling frequency.")
    }

    # Print sampling interval
    if (verbose) message(paste0("Data sampling interval is ", sampling_interval, " seconds"))

    if (every_s != 0) { # Using time, rather than number of rows to plot data.

      # Check if every_s is a multiple of the original sampling frequency
      if (every_s %% sampling_interval != 0) {
        stop(paste("Error: The specified sampling interval (", every_s, " seconds) is not a multiple of the original sampling interval (", sampling_interval, " seconds).", sep = ""))
      }

      # Get the first timestamp as a numeric value
      start_time <- as.numeric(archive_days$date[1])

      # Filter the dataset by checking if the difference between the current timestamp
      # and the start time is divisible by every_s (the desired interval)
      archive_days <- archive_days[as.numeric(archive_days$date - start_time) %% every_s == 0, ]

      # Print sampling interval
      if (verbose) message("Plotting every ", every_s, " seconds")
    } else {
      if (every_nth != 1) {
        # Subset to every nth record
        crop_sq <- seq(every_nth, nrow(archive_days), by = every_nth)
        archive_days <- archive_days[crop_sq, ]

        # Print sampling interval
        if (verbose) message("Plotting every ", every_nth, " records")
      } else {
        # Print sampling interval
        if (verbose) message("Plotting every record")
      }
    }

    # Times since local midnight
    archive_days <- add_day_times(archive_days, time_zone, day_def)

    # Directly assign the unique dates and tag ID for the single tag
    id_data <- archive_days_of(archive_days, tag_vector)

    # Standardise the output dataframe name for single / multiple tags
    all_archive_ts <- archive_days
  }

  # Calculate distances between each point (day) and corresponding cluster centroid:
  distances <- kmeans_result$distances

  # Set all_archive_ts as a data.table
  data.table::setDT(all_archive_ts)

  # Count unique date_only values for each tag_ID
  unique_dates_by_tag <- all_archive_ts[, list(unique_dates = data.table::uniqueN(date_only)), by = tag_ID]

  # Sum all the unique counts across all tag IDs
  total_unique_dates <- sum(unique_dates_by_tag$unique_dates)

  if (!is.null(kmeans_result$date_only)) {
    # The k-means result has each day's tag and date: use them, as days left
    # out of the analysis (e.g. for gaps) are still in the archives
    archive_windows <- "window" %in% names(id_data)
    id_data <- data.frame(
      date_only = as.Date(kmeans_result$date_only), tag_ID = as.character(kmeans_result$tag_ID),
      stringsAsFactors = FALSE
    )
    if (archive_windows != !is.null(kmeans_result$window)) {
      stop(
        if (archive_windows) "The archives have windows (see import_tag_data()'s window) but the k-means result has whole days."
        else "The k-means result has windows (see import_tag_data()'s window) but the archives have whole days."
      )
    }
    if (archive_windows) id_data$window <- as.character(kmeans_result$window)
  } else if (total_unique_dates != length(kmeans_result$cluster)) {
    if (verbose) message("Data length and number of clusters do not match. Cluster assignment may be incorrect. This error should only be ignored for readme data.")

    # Get length of all_archive_ts
    l <- length(unique(all_archive_ts$date_only))

    # Assign cut cluster list
    kmeans_result$cluster <- kmeans_result$cluster[1:l]

    # Cut distances to match available data length
    distances <- distances[1:l]
  }

  # Add all cluster assignment to id_data
  id_data$cluster <- kmeans_result$cluster

  # Set k as the number of unique clusters
  k <- n_clusters(kmeans_result)

  # Create a data frame with cluster assignments and distances from cluster centroid
  cluster_distances <- data.frame(cluster = id_data$cluster, distance = distances, date_only = id_data$date_only)

  # Sort the data frame by cluster and distance
  sorted_cluster_distances <- cluster_distances[order(cluster_distances$cluster, cluster_distances$distance), ]

  # Create a data frame to hold values
  best_k_representatives <- data.frame()

  # Find the 'No_days' days closest to the cluster centroid for each cluster (i)
  for (i in 1:k) {
    # Subset data for the current cluster 'i' and the 'No_days' required
    cluster_representatives <- head(sorted_cluster_distances[sorted_cluster_distances$cluster == i, ], No_days)

    # Add row column, representing the row number in cluster_distances
    cluster_representatives$row <- as.numeric(rownames(cluster_representatives))

    # Add the date_only, tag_ID, and cluster columns
    cluster_representatives$date <- id_data[cluster_representatives$row, "date_only"]
    cluster_representatives$tag_ID <- id_data[cluster_representatives$row, "tag_ID"]
    if ("window" %in% names(id_data)) cluster_representatives$window <- id_data[cluster_representatives$row, "window"]

    best_k_representatives <- rbind(best_k_representatives, cluster_representatives)

    # Check if the required number of days exist
    if (nrow(cluster_representatives) < No_days) {
      if (verbose) message(paste0("There are less than ", No_days, " representatives available for cluster ", i))
    }
  }

  # Set save folder name based on diel_shade
  if (diel_shade == TRUE) {
    folder <- paste0("6_Cluster-plots.K=", k, "_shaded")
  } else {
    folder <- paste0("6_Cluster-plots.K=", k)
  }

  # Set the save folder location
  if (inherits(kmeans_result, "FishDiveR_classified")) {
    # Days classified with a saved model, apart from the tags' own clusters
    save_folder <- file.path(output_folder, "Classified", folder)
  } else if (length(tag_vector) > 1) {
    # Multiple tags
    save_folder <- file.path(output_folder, "Combined_tags", folder)
  } else {
    # Single tag - tag_vector contains one tag ID
    save_folder <- file.path(output_folder, tag_vector, folder)
  }

  # Create the directory if it doesn't exist
  dir.create(save_folder, recursive = TRUE, showWarnings = FALSE)

  # Save the list of clusters with dates (best_k_representatives, date and tag)
  write.csv(best_k_representatives, file = file.path(save_folder, "cluster_dates.csv"))

  # Save the tag list
  write(tag_vector, file = file.path(save_folder, "tag_IDs.txt"))

  # Warn user of small output
  if (max(kmeans_result$cluster) >= 6) {
    message("\n More than 5 clusters, facet plots will be small. \n")
  }

  # Colours of the clusters
  custom_palette <- cluster_palette(k, palette)

  # Create the lists for the facet plots
  plots_list <- list()
  plots_list_free_Y <- list()

  i <- 1
  # Iterate over each cluster in turn. Select the days closest to the cluster centroid, extract the data and plot them
  for (i in 1:k) {
    # Select the best representatives for the cluster (i):
    selected_days <- best_k_representatives[best_k_representatives$cluster == i, ]

    # Days classified with a saved model may have no days in a cluster
    if (nrow(selected_days) == 0) {
      if (verbose) message("No days in cluster ", i, ". Skipping this cluster.")
      next
    }

    # Extract the data to use
    dates <- id_data[selected_days$row, intersect(c("date_only", "tag_ID", "window", "cluster"), names(id_data))]

    #  Rename the column for matching
    dates$date <- as.Date(dates$date_only)

    if (verbose) message(paste0("Cluster ", i, " dates ", dates$date, " Tag: ", dates$tag_ID))

    # Initialize an empty list to store the extracted data
    data_list <- list()

    # j <- 1
    # Iterate over the rows of 'dates' and extract the matching rows from 'all_archive_ts' using date and tag_ID (duplicated dates in tag_ID's)
    for (j in 1:nrow(dates)) {
      # For each day in dates where date and tag_ID match the cluster, create plot_data
      plot_data <- all_archive_ts[all_archive_ts$date_only == dates$date[j] & all_archive_ts$tag_ID == dates$tag_ID[j], ]
      if (!is.null(dates$window)) plot_data <- plot_data[plot_data$window == dates$window[j], ]

      # Check if plot_data exists
      if (nrow(plot_data) == 0) {
        if (verbose) message(paste0("Cluster ", i, " date ", dates$date[j], " does not exist in the tag archive. Skipping this plot."))
      } else {
        # Add plot_data to data_list
        data_list[[j]] <- plot_data
      }
    }

    # Filter out any NULL entries from data_list to ensure it only contains actual data
    data_list <- Filter(NROW, data_list) # This keeps only non-empty elements

    # If data_list is empty, skip the current iteration of i
    if (length(data_list) == 0) {
      if (verbose) message(paste0("No data collected for Cluster ", i, ". Skipping this cluster."))
      next
    }

    # Combine the extracted data into a single data frame
    plot_data <- do.call(rbind, data_list)

    # If plot_data is empty, skip the current iteration of i
    if (length(plot_data) == 0) {
      if (verbose) message(paste0("No data available for plotting Cluster ", i, ". Skipping this cluster."))
      next
    }

    # Assign a unique number to each day of each tag (tags can share dates)
    day_key <- paste(plot_data$tag_ID, window_key(plot_data$date_only, plot_data$window))
    plot_data$date_number <- match(day_key, unique(day_key))

    # Plot each day against the time since its local midnight, on one axis.
    # A day with a clock change runs 23 or 25 hours.
    axis_time <- function(secs) as.POSIXct(secs, origin = "1970-01-01", tz = "UTC")
    plot_data <- as.data.frame(plot_data)
    plot_data$time <- axis_time(plot_data$day_secs)

    # Create a sequence of specific times incrementing by 6 hours (from the
    # hour days start, e.g. noon for noon-to-noon days)
    offset <- if ("day_offset" %in% names(plot_data)) plot_data$day_offset[1] else 0
    time_breaks <- axis_time(offset + c(6, 12, 18) * 3600)
    # Windows (see import_tag_data()'s window): the time since each window
    # starts, with about four breaks across the longest window
    windowed <- "window" %in% names(plot_data)
    if (windowed) {
      window_hours <- max(plot_data$day_length, na.rm = TRUE) / 3600
      step <- max(1, round(window_hours / 4))
      time_breaks <- axis_time(seq(step, window_hours - 0.01, by = step) * 3600)
    }

    # Start the plot, with night shading underneath the depth line if required
    cluster_plot <- ggplot(data = plot_data, aes(x = time, y = depth))

    # Days without sunrise and sunset times (tags without diel statistics)
    # can't be shaded
    day_rows <- plot_data[!duplicated(plot_data$date_number), ]
    has_sun <- if ("sunrise_secs" %in% names(day_rows)) {
      !is.na(day_rows$sunrise_secs) & !is.na(day_rows$sunset_secs)
    } else if ("day_offset" %in% names(day_rows) && "daytime" %in% names(plot_data)) {
      day_rows$date_number %in% plot_data$date_number[!is.na(plot_data$daytime)]
    } else {
      rep(FALSE, nrow(day_rows))
    }
    if (diel_shade && windowed) {
      if (i == 1) message("No night shading: the days are split into windows (see import_tag_data()'s window).")
    } else if (diel_shade && any(!has_sun)) {
      message(
        "No night shading for ", paste0(day_rows$tag_ID[!has_sun], " ", day_rows$date_only[!has_sun], collapse = ", "),
        ": no sunrise and sunset times. Run create_depth_stats() with diel = TRUE for these tags."
      )
    }

    if (diel_shade && any(has_sun) && !"sunrise_secs" %in% names(day_rows)) {
      # Other day definitions: one rectangle per run of night records in each
      # day, to the next record
      pd <- plot_data[plot_data$date_number %in% day_rows$date_number[has_sun], c("date_number", "day_secs", "daytime")]
      pd <- pd[order(pd$date_number, pd$day_secs), ]
      is_night <- !is.na(pd$daytime) & pd$daytime == 0
      step <- stats::median(diff(pd$day_secs)[diff(pd$date_number) == 0])
      run <- cumsum(c(TRUE, diff(is_night) != 0 | diff(pd$date_number) != 0))
      runs <- data.frame(date_number = pd$date_number, run = run, secs = pd$day_secs)[is_night, ]
      if (nrow(runs) > 0) {
        night <- data.frame(
          date_number = tapply(runs$date_number, runs$run, `[`, 1),
          xmin = axis_time(tapply(runs$secs, runs$run, min)),
          xmax = axis_time(tapply(runs$secs, runs$run, max) + step)
        )
        cluster_plot <- cluster_plot +
          geom_rect(
            data = night,
            aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "grey85"
          )
      }
    } else if (diel_shade && any(has_sun)) {
      # One rectangle per night period (midnight to sunrise, sunset to midnight)
      # for each day, using that day's sunrise and sunset. Spanning -Inf to Inf
      # fills the panel whatever the Y-axis limits.
      day_rows <- day_rows[has_sun, , drop = FALSE]
      night <- data.frame(
        date_number = rep(day_rows$date_number, 2),
        xmin = axis_time(c(rep(0, nrow(day_rows)), day_rows$sunset_secs)),
        xmax = axis_time(c(day_rows$sunrise_secs, day_rows$day_length))
      )
      cluster_plot <- cluster_plot +
        geom_rect(
          data = night,
          aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
          inherit.aes = FALSE, fill = "grey85"
        )
    }

    # Plot the base TDR (in distance from cluster centre order)
    cluster_plot <- cluster_plot +
      geom_line(colour = custom_palette[i], linewidth = 1, na.rm = TRUE) +
      scale_x_datetime(breaks = time_breaks, date_labels = "%H %M", position = "top", expand = c(0.001, 0, 0, 0)) +
      labs(x = if (windowed) "Time since the window started (hours minutes)" else "Time of day", y = "Depth (meters)") +
      theme_bw() +
      theme(
        # axis.text.x = element_text(angle = 45, hjust = -0.05),
        text = element_text(size = 26), ## change all text size in figure inc. change axis text size - For PDF
        plot.margin = unit(c(5.5, 25, 10.5, 5.5), "points"),
        legend.position = "NONE",
        strip.text.y = element_blank()
      ) +
      facet_grid(date_number ~ .)

    fixed_Y_plot <- cluster_plot +
      scale_y_reverse(limits = c(Y_lim[2], Y_lim[1]), breaks = seq(Y_lim[1], Y_lim[2], Y_lim[3]), expand = c(0, 0))

    # fixed_Y_plot

    # Add plot to list for all clusters facet
    plots_list[[i]] <- fixed_Y_plot #+ ggtitle(paste0("Cluster ", i))

    # Save the plot
    ggplot2::ggsave(file.path(save_folder, paste0("Cluster_", i, ".png")), plot = fixed_Y_plot, width = 14.22, height = 10, dpi = dpi)

    ## Plotting the free Y-axis version of TDR

    # Calculate the minimum, maximum, and difference in depth of this cluster (i) for the free Y-axis limits
    max_depth <- max(plot_data$depth, na.rm = TRUE)
    min_depth <- min(plot_data$depth, na.rm = TRUE)
    depth_dif <- max_depth - min_depth

    # Calculate Y-axis limits
    if (max_depth < 10) {
      limits <- c(10, 0)
    } else if (depth_dif < 10) {
      if (min_depth < 10) {
        limits <- c(max_depth + (10 - depth_dif) / 2, 0)
      } else {
        limits <- c(max_depth + (10 - depth_dif) / 2, min_depth - (10 - depth_dif) / 2)
      }
    } else {
      if (min_depth < 10) {
        limits <- c(max_depth + 2, 0)
      } else {
        limits <- c(max_depth + 1, min_depth - 1)
      }
    }

    cluster_plot_free_y <- cluster_plot +
      scale_y_reverse(limits = limits, expand = c(0, 0))

    # cluster_plot_free_y

    # Add plot to list for facet
    plots_list_free_Y[[i]] <- cluster_plot_free_y

    # Save the plot
    ggplot2::ggsave(file.path(save_folder, paste0("FreeY.Cluster_", i, ".png")), plot = cluster_plot_free_y, width = 14.22, height = 10, dpi = dpi)
  }

  if (verbose) message(paste0("Output folder: ", save_folder))

  # ensure lists contain valid ggplot objects
  plots_list <- Filter(function(x) !is.null(x), plots_list)
  plots_list_free_Y <- Filter(function(x) !is.null(x), plots_list_free_Y)

  if (length(plots_list) == 1) {
    if (verbose) message("Only one cluster of plots exists. Cannot facet clusters. Check dates or number of clusters")
    # print(plots_list[[1]])
  }

  # If plots_list is empty, stop the function here
  if (length(plots_list) == 0) {
    if (verbose) message("Plot list is empty. Check dates exist in tag archive.")
    return(NULL)
  }

  # Facet the plots using 'patchwork'
  for (i in 1:length(plots_list)) {
    if (i == 1) { # Keep x-axis ticks for the first plot
      plots_list[[i]] <- plots_list[[i]] +
        labs(x = NULL, y = NULL) +
        theme(
          legend.position = "none",
          axis.text.x = element_text(size = 26),
          axis.text.y = element_text(size = 26)
        )
    } else { # Remove x-axis text and tick marks for all other plots
      plots_list[[i]] <- plots_list[[i]] +
        labs(x = NULL, y = NULL) +
        theme(
          legend.position = "none",
          axis.text.x = element_blank(), # No x-axis text
          axis.ticks.x = element_blank(),
          axis.text.y = element_text(size = 26)
        )
    }

    # Editing the free Y-axis plots for facet
    if (i == 1) { # Keep x-axis ticks for the first plot
      plots_list_free_Y[[i]] <- plots_list_free_Y[[i]] +
        labs(x = NULL, y = NULL) +
        theme(
          legend.position = "none",
          axis.text.x = element_text(size = 26),
          axis.text.y = element_text(size = 26)
        )
    } else { # Remove x-axis ticks for all other plots
      plots_list_free_Y[[i]] <- plots_list_free_Y[[i]] +
        labs(x = NULL, y = NULL) +
        theme(
          legend.position = "none",
          axis.text.x = element_blank(), # No x-axis text
          axis.ticks.x = element_blank(),
          axis.text.y = element_text(size = 26)
        )
    }
  }

  # Combine the plots into a facet plot
  if (max(kmeans_result$cluster) <= 6) {
    ncol <- 1
    width <- 14
  } else {
    ncol <- 2
    width <- 21
  }

  if (output) {
    # Facet the fixed Y-axis plots
    facet_plot_k <- patchwork::wrap_plots(plots_list, ncol = ncol)
    ggplot2::ggsave(file.path(save_folder, "Cluster_facet.png"), plot = facet_plot_k, width = width, height = 21, dpi = dpi)

    # Facet the free Y-axis plots
    facet_plot_k_freey <- patchwork::wrap_plots(plots_list_free_Y, ncol = ncol)
    ggplot2::ggsave(file.path(save_folder, "Cluster_facet_freeY.png"), plot = facet_plot_k_freey, width = width, height = 21, dpi = dpi)

    #print(facet_plot_k_freey)
  }

  return(plots_list)
}
