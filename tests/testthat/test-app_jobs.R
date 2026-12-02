test_that("run_job_units() runs each unit with only its arguments", {
  outside <- 10
  units <- list(
    job_unit("a", function(x) {
      job_detail("halfway", fraction = 0.5)
      message("adding")
      x + 1
    }, args = list(x = 1)),
    # Only its arguments are visible, not where it was written
    job_unit("b", function() outside),
    # FishDiveR's internal functions are
    job_unit("c", function() format_duration(90))
  )
  progress <- list()
  results <- list()
  n <- run_job_units(
    units,
    on_progress = function(i, label, detail, fraction) progress[[length(progress) + 1]] <<- list(i = i, label = label, detail = detail, fraction = fraction),
    on_result = function(i, res) results[[i]] <<- res
  )

  expect_equal(n, 3)
  expect_true(results[[1]]$ok)
  expect_equal(results[[1]]$value, 2)
  expect_equal(results[[1]]$log, "adding")
  expect_equal(results[[1]]$label, "a")
  expect_true(results[[1]]$seconds >= 0)
  expect_false(results[[2]]$ok)
  expect_match(results[[2]]$log, "outside")
  expect_equal(results[[3]]$value, "1.5 min")
  expect_equal(progress[[2]], list(i = 1, label = "a", detail = "halfway", fraction = 0.5))
  expect_null(getOption("FishDiveR.job_detail"))
})

test_that("run_job_units() stops before the next unit when asked", {
  ran <- character()
  units <- lapply(c("a", "b", "c"), function(l) job_unit(l, function() NULL))
  n <- run_job_units(
    units,
    on_progress = function(i, label, detail, fraction) NULL,
    on_result = function(i, res) ran <<- c(ran, res$label),
    stop_requested = function() length(ran) >= 2
  )
  expect_equal(n, 2)
  expect_equal(ran, c("a", "b"))
})

test_that("job helpers describe progress and results", {
  expect_equal(job_unit_text(2, 5, "237522", "tag"), "Tag 2 of 5: 237522")
  expect_equal(job_unit_text(1, 1, "k = 4", "tag"), "k = 4")
  expect_equal(
    job_result_lines(list(label = "x", ok = TRUE, log = "note", seconds = 120), time = TRUE),
    c("== x: done (2 min)", "note", "")
  )
  expect_equal(job_result_lines(list(label = "x", ok = FALSE, log = character())), c("== x: FAILED", ""))
  expect_equal(job_status_lines(list(1), "done", c("a", "b")), character())
  expect_equal(job_status_lines(list(1), "stopped", c("a", "b", "c")), c("Stopped. Not run: b, c.", ""))
  expect_equal(
    job_status_lines(list(1), "stopped", c("a", "b", "c"), partial = "b")[1],
    "Stopped part way through b. Run it again before using its results. Not run: c."
  )
  expect_match(job_status_lines(list(), "failed", "a", "out of memory")[1], "ended unexpectedly")
})

test_that("Outside a running app, jobs run here", {
  skip_if_not_installed("shiny")
  state <- shiny::reactiveValues(job = NULL)
  got <- NULL
  shiny::withReactiveDomain(shiny::MockShinySession$new(), shiny::isolate(start_job(
    state, "Test", list(job_unit("a", function() 1)),
    on_done = function(results, status, note) got <<- list(results = results, status = status)
  )))
  expect_equal(got$status, "done")
  expect_equal(got$results[[1]]$value, 1)
  expect_null(shiny::isolate(state$job))
})

# Wait for a background job to end, passing on its results
wait_for_job <- function(job, timeout = 120) {
  waited <- 0
  while (poll_job(job)) {
    Sys.sleep(0.2)
    waited <- waited + 0.2
    if (waited > timeout) {
      job$proc$kill()
      stop("Background job timed out")
    }
  }
}

test_that("A background job passes on each unit's result, then ends", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("shiny")

  passed_on <- character()
  done <- NULL
  units <- list(
    job_unit("one", function(x) {
      message("in the background")
      x * 2
    }, args = list(x = 21)),
    job_unit("two", function() Sys.getpid())
  )
  job <- background_job(
    "Test", units,
    on_result = function(res) passed_on <<- c(passed_on, res$label),
    on_done = function(results, status, note) done <<- list(results = results, status = status, note = note)
  )
  wait_for_job(job)

  expect_equal(passed_on, c("one", "two"))
  expect_equal(done$status, "done")
  expect_equal(done$note, character())
  expect_equal(done$results[[1]]$value, 42)
  expect_equal(done$results[[1]]$log, "in the background")
  # The second unit ran in another R process
  expect_false(done$results[[2]]$value == Sys.getpid())
  expect_false(dir.exists(job$dir))
})

test_that("A background job can stop after a unit, or at once", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("shiny")

  slow <- function() {
    Sys.sleep(1)
    "slept"
  }
  units <- lapply(c("a", "b", "c"), function(l) job_unit(l, slow))

  # Stop after the unit it is on
  done <- NULL
  job <- background_job("Test", units, function(res) NULL, function(results, status, note) done <<- list(results = results, status = status, note = note))
  while (is.null(read_job_file(file.path(job$dir, "progress.rds")))) Sys.sleep(0.1)
  job$stopping <- TRUE
  file.create(file.path(job$dir, "stop"))
  wait_for_job(job)
  expect_equal(done$status, "stopped")
  expect_equal(length(done$results), 1)
  expect_equal(done$note[1], "Stopped. Not run: b, c.")

  # Stop at once
  done <- NULL
  job <- background_job("Test", units, function(res) NULL, function(results, status, note) done <<- list(results = results, status = status, note = note))
  job$killed <- TRUE
  job$proc$kill()
  wait_for_job(job)
  expect_equal(done$status, "stopped")
  expect_equal(length(done$results), 0)
  expect_match(done$note[1], "^Stopped part way through a\\. .* Not run: b, c\\.$")
})

test_that("A background process that dies is reported as failed", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("shiny")

  done <- NULL
  units <- list(job_unit("crash", function() {
    cat("about to quit\n")
    quit(save = "no", status = 1)
  }))
  job <- background_job("Test", units, function(res) NULL, function(results, status, note) done <<- list(status = status, note = note))
  wait_for_job(job)
  expect_equal(done$status, "failed")
  expect_match(done$note[1], "ended unexpectedly")
  expect_true("about to quit" %in% done$note)
})
