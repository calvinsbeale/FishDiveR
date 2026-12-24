example_folder <- system.file("extdata", package = "FishDiveR")

example_model <- function(data_folder = example_folder) {
  cluster_model(
    pc_results = readRDS(file.path(example_folder, "data/4_PCA/pc_results.rds")),
    kmeans_data = readRDS(file.path(example_folder, "data/5_k-means/combined_stats.rds")),
    kmeans_result = readRDS(file.path(example_folder, "data/5_k-means/kmeans_result.rds")),
    data_folder = data_folder
  )
}

# A copy of the example tag's statistics, under another tag ID
copy_example_tag <- function(project, tag) {
  dir.create(file.path(project, tag, "3_Stats"), recursive = TRUE)
  dir.create(file.path(project, tag, "1_Wavelets"))
  for (stat in c("waveStats", "depthStats")) {
    file.copy(
      file.path(example_folder, "data", "3_Stats", paste0("data_", stat, ".csv")),
      file.path(project, tag, "3_Stats", paste0(tag, "_", stat, ".csv"))
    )
  }
  file.copy(file.path(example_folder, "data", "1_Wavelets", "wavelet_meta.rds"), file.path(project, tag, "1_Wavelets"))
  file.copy(file.path(example_folder, "data", "archive_days.rds"), file.path(project, tag))
}

test_that("cluster_model() keeps the PCA and clusters, and reproduces its own days", {
  model <- example_model()
  km <- readRDS(file.path(example_folder, "data/5_k-means/kmeans_result.rds"))
  expect_s3_class(model, "FishDiveR_model")
  expect_equal(model$k, 4)
  expect_equal(model$tags, "data")
  expect_equal(model$days, 10)
  expect_equal(ncol(model$pca$loadings), 3)
  expect_equal(model$training$cluster, unname(km$cluster))
  expect_equal(model$training$distance, km$distances)
  expect_equal(model$clusters$days, as.vector(table(km$cluster)))
  expect_output(print(model), "4 clusters of 10 days from 1 tag")
  # Small enough to share
  expect_lt(as.numeric(object.size(model)), 2e5)
})

test_that("cluster_model() refuses results of different analyses", {
  pc_results <- readRDS(file.path(example_folder, "data/4_PCA/pc_results.rds"))
  kmeans_data <- readRDS(file.path(example_folder, "data/5_k-means/combined_stats.rds"))
  km <- readRDS(file.path(example_folder, "data/5_k-means/kmeans_result.rds"))
  expect_error(cluster_model(pc_results, kmeans_data[-1, ], km), "different variables or days")
  other <- kmeans_data
  other$PC1 <- other$PC1 + 1
  expect_error(cluster_model(pc_results, other, km), "not those of pc_results")
  expect_error(cluster_model(list(), kmeans_data, km), "output of pca_results")
})

test_that("classify_days() puts a tag's days in the clusters k-means found", {
  model <- example_model()
  km <- readRDS(file.path(example_folder, "data/5_k-means/kmeans_result.rds"))
  project <- file.path(tempdir(), "classify_project")
  unlink(project, recursive = TRUE)
  copy_example_tag(project, "new")

  cl <- classify_days(model, "new", project, output = TRUE, output_folder = project)
  expect_s3_class(cl, "FishDiveR_classified")
  expect_equal(unname(cl$cluster), unname(km$cluster))
  expect_equal(cl$distances, km$distances)
  expect_equal(cl$tag_ID, rep("new", 10))
  expect_false(any(cl$days$unusual))
  expect_output(print(cl), "10 days of 1 tag\\(s\\) classified")

  # Saved as a k-means result and its data
  folder <- file.path(project, "Classified", "5_k-means")
  expect_true(all(file.exists(file.path(folder, c("Classified_days_k=4.csv", "Classified_summary_k=4.csv", "kmeans_result.rds", "combined_stats.rds")))))
  kd <- readRDS(file.path(folder, "combined_stats.rds"))
  expect_equal(nrow(kd), 10)
  expect_true(all(c("tag_ID", "date_only", "depth.mean", "PC1", "PC3") %in% names(kd)))
  table <- results_table(cl, kd)
  expect_equal(table$cluster, unname(km$cluster))

  # A model file can be given by its path
  model_file <- file.path(project, "model.rds")
  saveRDS(model, model_file)
  expect_equal(classify_days(model_file, "new", project)$cluster, cl$cluster)

  # The plots take the classification, with the model's number of clusters
  tdr <- plot_cluster_TDR("new", data_folder = project, kmeans_result = cl, minmax_bins = 100)
  expect_true(all(stats::na.omit(unique(tdr$cluster)) %in% 1:4))
})

test_that("classify_days() flags days unlike the model's", {
  model <- example_model()
  project <- file.path(tempdir(), "classify_unusual")
  unlink(project, recursive = TRUE)
  copy_example_tag(project, "deep")
  file <- file.path(project, "deep", "3_Stats", "deep_depthStats.csv")
  depth <- utils::read.csv(file)
  depth$depth.max[1] <- depth$depth.max[1] * 10
  utils::write.csv(depth, file, row.names = FALSE)

  cl <- classify_days(model, "deep", project)
  expect_true(cl$days$unusual[1])
  expect_equal(cl$days$percentile[1], 100)
  expect_false(any(cl$days$unusual[-1]))
})

test_that("classify_days() ignores rounding differences from the model's distances", {
  # The distances of the model's own days are recalculated, and differ from
  # those saved in the last digits, by system
  model <- example_model()
  project <- file.path(tempdir(), "classify_rounding")
  unlink(project, recursive = TRUE)
  copy_example_tag(project, "new")
  expected <- classify_days(model, "new", project)$days
  for (nudge in c(-1e-12, 1e-12)) {
    nudged <- model
    nudged$training$distance <- model$training$distance + nudge
    nudged$clusters$max_distance <- model$clusters$max_distance + nudge
    days <- classify_days(nudged, "new", project)$days
    expect_false(any(days$unusual))
    expect_equal(days$percentile, expected$percentile)
  }
  # A real difference still counts
  nearer <- model
  nearer$clusters$max_distance <- model$clusters$max_distance - 1e-4
  expect_true(any(classify_days(nearer, "new", project)$days$unusual))
})

test_that("nearest_centre() gives exact distances, also for a day at its centre", {
  # The order of the columns changes the rounding, as another system would
  km <- readRDS(file.path(example_folder, "data/5_k-means/kmeans_result.rds"))
  kd <- readRDS(file.path(example_folder, "data/5_k-means/combined_stats.rds"))
  X <- scale(as.matrix(kd[, colnames(km$centers)]))
  centers <- t(sapply(1:4, function(i) colMeans(X[km$cluster == i, , drop = FALSE])))
  alone <- which(km$cluster == which(km$size == 1))
  expect_length(alone, 1)
  expected <- unname(as.matrix(stats::dist(rbind(X, centers)))[1:10, 11:14])
  set.seed(1)
  for (i in 1:100) {
    order <- sample(ncol(X))
    nearest <- nearest_centre(X[, order], centers[, order])
    expect_lt(nearest$distance[alone], 1e-12)
  }
  expect_equal(unname(nearest$distance_to), expected, tolerance = 1e-12)
  expect_equal(nearest$cluster, unname(km$cluster))
})

test_that("classify_days() checks the tags were analysed like the model's", {
  project <- file.path(tempdir(), "classify_settings")
  unlink(project, recursive = TRUE)
  copy_example_tag(project, "data")
  saveRDS(list(surface_threshold = 7.5, diel = TRUE), file.path(project, "data", "3_Stats", "depth_stats_settings.rds"))
  model <- example_model(data_folder = project)
  expect_equal(model$settings$surface_threshold, "7.5")

  # Other settings: a warning
  copy_example_tag(project, "other")
  saveRDS(list(surface_threshold = 5, diel = TRUE), file.path(project, "other", "3_Stats", "depth_stats_settings.rds"))
  expect_warning(classify_days(model, "other", project), "surface threshold \\(m\\) 5 \\(model: 7.5\\)")

  # Other wavelet periods: an error
  copy_example_tag(project, "periods")
  saveRDS(list(LP = 10, UP = 1, SO = 12), file.path(project, "periods", "1_Wavelets", "wavelet_meta.rds"))
  expect_error(classify_days(model, "periods", project), "periods from 10 min")

  # Missing statistics the model uses
  copy_example_tag(project, "nodiel")
  file <- file.path(project, "nodiel", "3_Stats", "nodiel_depthStats.csv")
  depth <- utils::read.csv(file)
  utils::write.csv(depth[, !grepl("diff$", names(depth))], file, row.names = FALSE)
  expect_error(classify_days(model, "nodiel", project), "diel = TRUE")
  expect_error(classify_days(model, "missing", project), "no wavelet statistics")
})

test_that("methods_text() and r_script() describe a classification", {
  model <- example_model()
  project <- file.path(tempdir(), "classify_text")
  unlink(project, recursive = TRUE)
  copy_example_tag(project, "new")
  model_file <- file.path(project, "cluster_model_k=4.rds")
  saveRDS(model, model_file)
  cl <- classify_days(model_file, "new", project)

  text <- methods_text(project, "new", kmeans_result = cl)
  expect_match(text, "The 10 days were classified into the 4 clusters of a cluster model of 10 days from tag data")
  expect_match(text, "None of the 10 days were farther")
  expect_false(grepl("random starts", text))

  script <- r_script(project, "new", kmeans_result = cl)
  expect_silent(parse(text = script))
  expect_match(script, "classify_days(", fixed = TRUE)
  expect_match(script, paste0("model_file <- \"", normalizePath(model_file, winslash = "/"), "\""), fixed = TRUE)
  expect_false(grepl("k_clustering(", script, fixed = TRUE))
  lines <- strsplit(script, "\n")[[1]]
  expect_true(all(nchar(lines[startsWith(lines, "#")]) <= 80))
})
