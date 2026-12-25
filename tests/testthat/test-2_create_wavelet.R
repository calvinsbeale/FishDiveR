test_that("create_wavelet() creates a WaveletComp object", {
  # Set test to use example dataset
  tag <- "data"

  archive_days_file <- system.file("extdata", "data/archive_days.rds", package = "FishDiveR")
  archive_days <- readRDS(archive_days_file)

  # Check if 'archive_days' is a data frame
  expect_true(is.data.frame(archive_days))

  my.wavelet <- create_wavelet(
    archive = archive_days,
    tag_ID = tag,
    wv_period_hours = 24,
    sampling_frequency = 60,
    load_existing_wavelet = FALSE,
    suboctaves = 3,
    lower_period_mins = 360,
    upper_period_hours = 24,
    pval = TRUE,
    output = TRUE,
    output_folder = tempdir(),
    verbose = FALSE,
    plot_wavelet = FALSE,
    max_period_ticks = 6,
    plot_width = 800,
    plot_height = 400,
    interactive_mode = FALSE
  )

  my.w <- create_wavelet(
    archive = archive_days,
    tag_ID = tag,
    wv_period_hours = 24,
    sampling_frequency = NULL,
    load_existing_wavelet = FALSE,
    suboctaves = 12,
    lower_period_mins = 30,
    upper_period_hours = 24,
    pval = FALSE,
    output = TRUE,
    output_folder = tempdir(),
    verbose = TRUE,
    plot_wavelet = TRUE,
    max_period_ticks = 6,
    plot_width = 800,
    plot_height = 400,
    interactive_mode = FALSE
  )

  # Check if 'my.w' is a list
  expect_true(is.list(my.w))

  # Check the length of the list
  # Without the Wave and Ampl matrices FishDiveR doesn't use
  expect_length(my.w, 20)
  expect_null(my.w$Wave)
  expect_null(my.w$Ampl)

  # Check if 'my.w' is of class "analyze.wavelet"
  expect_s3_class(my.w, "analyze.wavelet")

  # Check that certain values are not NULL
  expect_false(is.null(my.w$Power))

  # Check that my.w file is created in the save directory
  expected_filepath <- file.path(tempdir(), "data/1_Wavelets/data_wavelet.rds")
  expect_true(file.exists(expected_filepath))

  # Check that .png file is created in the save directory
  expected_filepath <- file.path(tempdir(), "data/2_Wavelet_Figures/data_wavelet_spectrum_no.p.png")
  expect_true(file.exists(expected_filepath))
})

test_that("wavelets leave out Wave and Ampl unless full_wavelet = TRUE, with the same statistics", {
  skip_on_cran()
  archive_days <- readRDS(system.file("extdata", "data/archive_days.rds", package = "FishDiveR"))
  folder <- file.path(tempdir(), "full_wavelet")
  unlink(folder, recursive = TRUE)
  make <- function(tag, full) {
    suppressMessages(utils::capture.output(w <- create_wavelet(
      archive_days, tag, lower_period_mins = 60, upper_period_hours = 24, full_wavelet = full,
      output = TRUE, output_folder = folder, plot_wavelet = FALSE, interactive_mode = FALSE
    )))
    w
  }
  slim <- make("slim", FALSE)
  full <- make("full", TRUE)
  saved_slim <- readRDS(file.path(folder, "slim", "1_Wavelets", "slim_wavelet.rds"))
  saved_full <- readRDS(file.path(folder, "full", "1_Wavelets", "full_wavelet.rds"))
  expect_null(saved_slim$Wave)
  expect_null(saved_slim$Ampl)
  expect_false(is.null(saved_full$Wave))
  expect_equal(saved_full$Ampl, sqrt(saved_full$Power))
  expect_lt(
    file.size(file.path(folder, "slim", "1_Wavelets", "slim_wavelet.rds")),
    object.size(full) * 0.7
  )

  stats <- function(w, tag) suppressMessages(create_wavelet_stats(w, tag, output = FALSE))
  expect_equal(stats(saved_slim, "x"), stats(saved_full, "x"))
})

test_that("save_wavelet = FALSE keeps only what is made from the wavelet", {
  archive_days <- readRDS(system.file("extdata", "data/archive_days.rds", package = "FishDiveR"))
  folder <- file.path(tempdir(), "save_wavelet")
  unlink(folder, recursive = TRUE)
  make <- function(save) {
    suppressMessages(utils::capture.output(w <- create_wavelet(
      archive_days, "tag", lower_period_mins = 360, upper_period_hours = 24, suboctaves = 3,
      save_wavelet = save, output = TRUE, output_folder = folder, plot_wavelet = TRUE, interactive_mode = FALSE
    )))
    w
  }
  wavelet_file <- file.path(folder, "tag", "1_Wavelets", "tag_wavelet.rds")
  meta_file <- file.path(folder, "tag", "1_Wavelets", "wavelet_meta.rds")

  make(TRUE)
  expect_true(file.exists(wavelet_file))
  expect_true(readRDS(meta_file)$saved)

  # The earlier saved wavelet is removed, as it would no longer match
  w <- make(FALSE)
  expect_s3_class(w, "analyze.wavelet")
  expect_false(file.exists(wavelet_file))
  expect_false(readRDS(meta_file)$saved)
  expect_true(file.exists(file.path(folder, "tag", "2_Wavelet_Figures", "tag_wavelet_spectrum_no.p.png")))

  # Its statistics are made from the returned wavelet
  suppressMessages(create_wavelet_stats(w, "tag", output = TRUE, output_folder = folder))
  expect_true(file.exists(file.path(folder, "tag", "3_Stats", "tag_waveStats.csv")))

  expect_error(
    suppressMessages(create_wavelet(
      archive_days, "tag", load_existing_wavelet = TRUE, output_folder = folder, plot_wavelet = FALSE,
      interactive_mode = FALSE
    )),
    "wavelet wasn't kept"
  )
})
