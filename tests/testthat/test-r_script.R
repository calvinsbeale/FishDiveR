test_that("r_script() marks the settings that weren't saved", {
  script <- r_script(system.file("extdata", package = "FishDiveR"), "data")
  expect_silent(parse(text = script))
  expect_match(script, "CHECK: the import settings weren't saved", fixed = TRUE)
  expect_match(script, "lower_period_mins = 5,", fixed = TRUE)
  expect_match(script, "No_pcs = 3,", fixed = TRUE)
  expect_match(script, "k = 4,", fixed = TRUE)
  expect_match(script, "CHECK: no random seed given", fixed = TRUE)
  expect_error(r_script(tempdir(), character()), "tag_vector")

  # Saved next to the PCA and k-means results
  folder <- file.path(tempdir(), "r_script_output")
  unlink(folder, recursive = TRUE)
  dir.create(file.path(folder, "data"), recursive = TRUE)
  r_script(folder, "data", output = TRUE)
  expect_true(file.exists(file.path(folder, "data", "FishDiveR_script.R")))
})

test_that("r_script() writes a script that repeats the analysis", {
  # Runs the whole workflow twice: too slow for CRAN's check time
  skip_on_cran()
  Sys.setenv(RGL_USE_NULL = TRUE)

  project <- file.path(tempdir(), "r_script_project")
  unlink(project, recursive = TRUE)
  dir.create(project)
  tag <- example_tag()
  write_tag_metadata(tag, file.path(project, "tag_metadata.csv"))
  quietly <- function(expr) invisible(utils::capture.output(suppressMessages(suppressWarnings(expr))))

  quietly({
    archive <- import_tag_data(
      tag_ID = "example", tag_deploy_UTC = tag$tag_deploy_UTC, tag_release_UTC = tag$tag_release_UTC,
      archive = tag$archive, time_zone = tag$time_zone, day_start = 12, output = TRUE, output_folder = project
    )
    wavelet <- create_wavelet(
      thin_archive(archive, 120), "example", lower_period_mins = 60, upper_period_hours = 24,
      output = TRUE, output_folder = project, plot_wavelet = FALSE, interactive_mode = FALSE
    )
    create_wavelet_stats(wavelet, "example", mask_ends = TRUE, output = TRUE, output_folder = project)
    create_depth_stats(
      archive, "example", diel = TRUE, GPS = tag$GPS, sunset_type = "civil", surface_threshold = 5,
      output = TRUE, output_folder = project
    )
    pc_data <- pca_data("example", data_folder = project, output = TRUE, output_folder = project)
    pc_results <- pca_results(pc_data, No_pcs = 3, plot_eigenvalues = FALSE, output = TRUE, output_folder = project, interactive_mode = FALSE)
    pc_scores <- pca_scores(pc_results, plot_loadings = FALSE, output = TRUE, output_folder = project)
    kmeans_data <- combine_data("example", data_folder = project, pc_scores = pc_scores, output = TRUE, output_folder = project)
    set.seed(1)
    kmeans_result <- k_clustering(kmeans_data, k = 3, nstart = 10, output = TRUE, output_folder = project)
  })

  script <- r_script(project, "example", seed = 1)
  # Every setting was saved, so nothing is marked to check
  expect_equal(grep("CHECK[:\"]", strsplit(script, "\n")[[1]], value = TRUE), character())
  expect_match(script, "archive = thin_archive(archive_days, 120)", fixed = TRUE)
  expect_match(script, "day_start = 12", fixed = TRUE)
  expect_match(script, "mask_ends = TRUE", fixed = TRUE)
  expect_match(script, "sunset_type = \"civil\"", fixed = TRUE)
  expect_match(script, "surface_threshold = 5", fixed = TRUE)
  # Original files are relative to their common folder
  expect_match(script, paste0("raw_data <- ", deparse(dirname(tag$archive))), fixed = TRUE)
  expect_match(script, "archive = file.path(raw_data, \"data-Archive.csv\")", fixed = TRUE)
  expect_match(script, "GPS = file.path(raw_data, \"GPS.csv\")", fixed = TRUE)
  expect_match(script, "set.seed(1)", fixed = TRUE)

  # Commented for readers: what it does, how to run it, each step's settings
  flat <- gsub("\n# ", " ", script)
  expect_match(script, "# What it does:", fixed = TRUE)
  expect_match(script, "# To run it:", fixed = TRUE)
  expect_match(script, paste0("if (packageVersion(\"FishDiveR\") != \"", utils::packageVersion("FishDiveR"), "\")"), fixed = TRUE)
  expect_match(flat, "thinned to one record every 120 s", fixed = TRUE)
  expect_match(script, "Days run|noon to noon")
  expect_match(flat, "night from civil dusk to civil dawn", fixed = TRUE)
  expect_match(flat, "shallower than 5 m.", fixed = TRUE)
  expect_match(flat, "keeps the first 3, which explain", fixed = TRUE)
  expect_match(script, "plot_cluster_TDR(", fixed = TRUE)
  expect_match(script, "sessionInfo()", fixed = TRUE)
  lines <- strsplit(script, "\n")[[1]]
  expect_true(all(nchar(lines[startsWith(lines, "#")]) <= 80))

  # Run in another folder, it gives the same clusters
  rerun <- normalizePath(file.path(tempdir(), "r_script_rerun"), winslash = "/", mustWork = FALSE)
  unlink(rerun, recursive = TRUE)
  dir.create(rerun)
  script <- sub("project <- [^\n]*", paste0("project <- ", deparse(rerun)), script)
  script <- sub("library(FishDiveR)", "", script, fixed = TRUE)
  env <- new.env(parent = environment())
  quietly(eval(parse(text = script), envir = env))
  expect_equal(env$kmeans_result$cluster, kmeans_result$cluster)
  expect_true(file.exists(file.path(rerun, "example", "5_k-means", "Methods.txt")))
  # With the figures
  expect_gt(length(list.files(rerun, pattern = "Cluster_1\\.png$", recursive = TRUE)), 0)
})
