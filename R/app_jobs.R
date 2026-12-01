# Long-running app steps (run_app) as jobs in a separate R process, so the
# app stays usable while they run.
#
# A job is a list of units, usually one per tag. Each unit is a function and
# its arguments. The function is run with the FishDiveR namespace as its
# environment, so it may use any FishDiveR function, but nothing else from
# where it was written: everything else it needs must be an argument.
#
# With callr installed, a job runs in a new R process (callr::r_bg). The
# process records its progress and each unit's result in a temporary folder,
# which the app reads every half second. Without callr, or outside a running
# app (as in tests), the units run here, as before, under a progress bar.

#' One unit of a job
#'
#' @param label Shown in the progress panel, e.g. the tag ID.
#' @param fun Function run for the unit. Its result is kept as `value`.
#' @param args Named list of arguments for `fun`.
#' @param detail Optional note under the label.
#' @noRd
job_unit <- function(label, fun, args = list(), detail = NULL) {
  list(label = label, fun = fun, args = args, detail = detail)
}

#' Update the note under a unit's label while it runs
#'
#' Called inside a unit's function, e.g. between the stages of the PCA.
#' Does nothing outside a job.
#' @param fraction Optional fraction of the unit done, from 0 to 1, for the
#'   progress bar.
#' @noRd
job_detail <- function(detail, fraction = NULL) {
  report <- getOption("FishDiveR.job_detail")
  if (is.function(report)) report(detail, fraction)
  invisible(NULL)
}

#' Run a job's units in this R process
#'
#' Used both in the background process and here when no background process is
#' available. Before each unit, stops if `stop_requested()` is TRUE.
#'
#' @param on_progress function(i, label, detail, fraction), called as each
#'   unit starts and when job_detail() is called.
#' @param on_result function(i, result), called as each unit finishes. The
#'   result is a list from run_logged() with `label` and `seconds` added.
#' @returns The number of units run.
#' @noRd
run_job_units <- function(units, on_progress, on_result, stop_requested = function() FALSE) {
  ns <- environment(run_job_units)
  done <- 0
  for (i in seq_along(units)) {
    if (isTRUE(stop_requested())) break
    unit <- units[[i]]
    on_progress(i, unit$label, unit$detail, NULL)
    old <- options(FishDiveR.job_detail = function(detail, fraction) on_progress(i, unit$label, detail, fraction))

    fun <- unit$fun
    environment(fun) <- ns
    started <- Sys.time()
    res <- run_logged(do.call(fun, unit$args))
    res$label <- unit$label
    res$seconds <- as.numeric(difftime(Sys.time(), started, units = "secs"))

    options(old)
    on_result(i, res)
    done <- i
    rm(res)
    gc()
  }
  done
}

#' Whether jobs can run in a separate R process
#' @noRd
job_background_available <- function() {
  isTRUE(getOption("FishDiveR.background", TRUE)) && shiny::isRunning() &&
    requireNamespace("callr", quietly = TRUE)
}

#' The source folder if FishDiveR was loaded with pkgload::load_all()
#'
#' The background process then loads the same source, not an installed copy.
#' @noRd
job_dev_path <- function() {
  if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("FishDiveR")) {
    getNamespaceInfo("FishDiveR", "path")
  } else {
    NULL
  }
}

#' Write a small file whole, so a reader never sees half of it
#' @noRd
write_job_file <- function(object, file) {
  tmp <- paste0(file, ".tmp")
  saveRDS(object, tmp, compress = FALSE)
  if (!file.rename(tmp, file)) unlink(tmp)
  invisible(NULL)
}

#' Read a job file, or NULL if it is missing or being written
#' @noRd
read_job_file <- function(file) {
  if (!file.exists(file)) return(NULL)
  tryCatch(readRDS(file), error = function(e) NULL, warning = function(w) NULL)
}

#' Entry point of the background process
#'
#' Its environment is replaced by the global one before it is sent, so it
#' only uses what it is given. Units' functions are sent without their
#' environments, and given the FishDiveR namespace once it has loaded.
#' @noRd
job_process_main <- function(units, dir, dev_path) {
  options(rgl.useNULL = TRUE, warn = 1)
  if (is.null(dev_path)) {
    loadNamespace("FishDiveR")
  } else {
    suppressMessages(pkgload::load_all(dev_path, quiet = TRUE, helpers = FALSE, attach_testthat = FALSE))
  }
  ns <- asNamespace("FishDiveR")
  ns$run_job_units(
    units,
    on_progress = function(i, label, detail, fraction) {
      ns$write_job_file(list(i = i, label = label, detail = detail, fraction = fraction), file.path(dir, "progress.rds"))
    },
    on_result = function(i, res) ns$write_job_file(res, file.path(dir, paste0("result_", i, ".rds"))),
    stop_requested = function() file.exists(file.path(dir, "stop"))
  )
  invisible(NULL)
}

#' Whether a job is running, saying so if it is
#'
#' Called before starting a step, so nothing changes while another runs.
#' @noRd
job_running <- function(state) {
  running <- shiny::isolate(state$job)
  if (is.null(running)) return(FALSE)
  shiny::showNotification(
    paste0(running$title, " is still running. Wait for it to finish, or stop it, first."),
    type = "error", duration = 8
  )
  TRUE
}

#' Start a job
#'
#' Only one job runs at a time. In the app, the job panel (job_server) shows
#' its progress and has the Stop button.
#'
#' @param state The app's shared state.
#' @param title What the job does, e.g. "Wavelet analysis".
#' @param units List of job_unit()s.
#' @param on_result function(result), called here as each unit finishes, in
#'   order. Inputs read inside it are not watched.
#' @param on_done function(results, status, note), called here when the job
#'   ends, with every finished unit's result, status "done", "stopped" or
#'   "failed", and lines for the step's log on any units not run
#'   (job_status_lines()).
#' @param unit_name Name for a unit in the panel, e.g. "tag".
#' @param then Optional function(), called once the job has ended with every
#'   unit run and no stop asked for, when the next job can start: the next
#'   step of Run all (run_all_server()).
#' @returns TRUE if the job started (or ran here), FALSE if another job is
#'   still running.
#' @noRd
start_job <- function(state, title, units, on_result = NULL, on_done = NULL, unit_name = NULL, then = NULL) {
  on_result <- if (is.null(on_result)) function(res) NULL else on_result
  on_done <- if (is.null(on_done)) function(results, status, note) NULL else on_done

  if (job_running(state) || length(units) == 0) return(FALSE)

  if (job_background_available()) {
    job <- tryCatch(background_job(title, units, on_result, on_done, unit_name), error = function(e) e)
    if (!inherits(job, "error")) {
      job$then <- then
      state$job <- job
      return(TRUE)
    }
    shiny::showNotification(
      paste("Could not start a background R process, so running here:", conditionMessage(job)),
      type = "warning", duration = 8
    )
  }
  run_job_here(title, units, on_result, on_done, unit_name)
  if (is.function(then)) shiny::isolate(then())
  TRUE
}

#' Start a job's background process
#'
#' @returns The job: an environment that poll_job() updates.
#' @noRd
background_job <- function(title, units, on_result, on_done, unit_name = NULL) {
  dir <- tempfile("FishDiveR_job_")
  dir.create(dir)
  # Send the functions without their environments (see job_process_main)
  sent <- lapply(units, function(u) {
    environment(u$fun) <- globalenv()
    u
  })
  main <- job_process_main
  environment(main) <- globalenv()

  proc <- tryCatch(
    callr::r_bg(
      main,
      args = list(units = sent, dir = dir, dev_path = job_dev_path()),
      stdout = file.path(dir, "output.txt"), stderr = "2>&1",
      supervise = TRUE
    ),
    error = function(e) {
      unlink(dir, recursive = TRUE)
      stop(e)
    }
  )

  job <- new.env()
  job$title <- title
  job$unit_name <- unit_name
  job$labels <- vapply(units, function(u) u$label, character(1))
  job$proc <- proc
  job$dir <- dir
  job$started <- Sys.time()
  job$progress <- list(i = 1, label = job$labels[1], detail = units[[1]]$detail)
  job$results <- list()
  job$stopping <- FALSE
  job$killed <- FALSE
  job$on_result <- on_result
  job$on_done <- on_done
  job
}

#' Run a job's units here, under a progress bar
#' @noRd
run_job_here <- function(title, units, on_result, on_done, unit_name) {
  results <- list()
  shiny::withProgress(message = title, value = 0, {
    run_job_units(
      units,
      on_progress = function(i, label, detail, fraction) {
        shiny::setProgress(
          value = (i - 1 + if (is.null(fraction)) 0 else fraction) / length(units),
          detail = paste0(job_unit_text(i, length(units), label, unit_name), if (!is.null(detail)) paste0(". ", detail))
        )
      },
      on_result = function(i, res) {
        results[[i]] <<- res
        shiny::isolate(on_result(res))
      }
    )
    shiny::setProgress(1)
  })
  shiny::isolate(on_done(results, "done", character()))
  invisible(results)
}

#' "Tag 2 of 5: 237522", or just the label for a job of one unit
#' @noRd
job_unit_text <- function(i, n, label, unit_name = NULL) {
  if (n == 1) return(label)
  paste0(if (is.null(unit_name)) "Step" else tools::toTitleCase(unit_name), " ", i, " of ", n, ": ", label)
}

#' Check a running job: pass on finished units, and finish it once its
#' process has ended
#'
#' @returns TRUE while the job is still running.
#' @noRd
poll_job <- function(job) {
  alive <- job$proc$is_alive()

  progress <- read_job_file(file.path(job$dir, "progress.rds"))
  if (!is.null(progress)) job$progress <- progress

  # Pass on each finished unit, in order
  repeat {
    i <- length(job$results) + 1
    if (i > length(job$labels)) break
    res <- read_job_file(file.path(job$dir, paste0("result_", i, ".rds")))
    if (is.null(res)) break
    job$results[[i]] <- res
    run_job_callback(job, function() job$on_result(res))
  }

  if (alive) return(TRUE)

  done <- length(job$results)
  status <- if (done == length(job$labels)) "done" else if (job$killed || job$stopping) "stopped" else "failed"
  if (status == "failed") {
    # The process ended part way through: show what it printed
    output <- tryCatch(readLines(file.path(job$dir, "output.txt"), warn = FALSE), error = function(e) character())
    job$failure <- utils::tail(output[nzchar(output)], 15)
  }
  job$status <- status
  partial <- if (job$killed && done < length(job$labels)) job$labels[done + 1] else NULL
  note <- job_status_lines(job$results, status, job$labels, job$failure, partial)
  run_job_callback(job, function() job$on_done(job$results, status, note))

  # Windows may hold the process's files for a moment after it ends
  job$proc$wait(2000)
  for (attempt in 1:10) {
    unlink(job$dir, recursive = TRUE)
    if (!dir.exists(job$dir)) break
    Sys.sleep(0.1)
  }
  FALSE
}

#' Run a module's callback without letting an error stop the app
#' @noRd
run_job_callback <- function(job, callback) {
  tryCatch(
    shiny::isolate(callback()),
    error = function(e) {
      message("FishDiveR: ", job$title, ": ", conditionMessage(e))
      shiny::showNotification(paste0(job$title, ": ", conditionMessage(e)), type = "error", duration = 10)
    }
  )
}

#' A finished unit's lines for a step's log
#'
#' "== 237522: done (2.5 min)", then its messages and a blank line.
#' @param done Status for a unit that worked.
#' @param time Whether to show how long it took.
#' @noRd
job_result_lines <- function(res, done = "done", time = FALSE) {
  c(
    paste0(
      "== ", res$label, ": ", if (res$ok) done else "FAILED",
      if (time) paste0(" (", format_duration(res$seconds), ")")
    ),
    res$log,
    ""
  )
}

#' Lines for a step's log when a job did not finish
#'
#' Says which units did not run, and why. Empty for a finished job.
#'
#' @param partial The unit that was stopped part way through, if any.
#' @noRd
job_status_lines <- function(results, status, labels = NULL, failure = NULL, partial = NULL) {
  if (status == "done") return(character())
  not_run <- if (is.null(labels)) character() else labels[seq_along(labels) > length(results)]
  not_run <- setdiff(not_run, partial)
  c(
    if (status == "stopped") {
      paste0(
        if (is.null(partial)) "Stopped." else paste0("Stopped part way through ", partial, ". Run it again before using its results."),
        if (length(not_run) > 0) paste0(" Not run: ", paste(not_run, collapse = ", "), ".")
      )
    } else {
      c(
        paste0(
          "The background R process ended unexpectedly, perhaps out of memory.",
          if (length(not_run) > 0) paste0(" Not run: ", paste(not_run, collapse = ", "), ".")
        ),
        if (length(failure) > 0) c("Its last output:", failure)
      )
    },
    ""
  )
}

#' Panel showing the running job, with its Stop button
#' @noRd
job_panel_ui <- function() {
  shiny::uiOutput("job_panel")
}

#' Watch the running job and show its progress
#'
#' The Stop button first asks the job to stop after the unit it is on. If it
#' is on its last unit, or Stop is clicked again, it offers to stop at once,
#' which ends the background process: files the unit was writing may then be
#' incomplete, so that unit should be run again.
#' @noRd
job_server <- function(input, output, session, state) {
  # The panel's frame (with the Stop button) is only redrawn when the title
  # or stopping change, so the button isn't replaced under the mouse; the
  # progress inside it is redrawn on each check
  frame <- shiny::reactiveVal(NULL)
  progress <- shiny::reactiveVal(NULL)

  shiny::observe({
    job <- state$job
    if (is.null(job)) {
      frame(NULL)
      progress(NULL)
      return()
    }
    shiny::invalidateLater(500)
    if (poll_job(job)) {
      frame(list(title = job$title, stopping = job$stopping, run_all = shiny::isolate(state$run_all)))
      progress(list(
        text = job_unit_text(job$progress$i, length(job$labels), job$progress$label, job$unit_name),
        detail = job$progress$detail,
        fraction = (job$progress$i - 1 + if (is.null(job$progress$fraction)) 0 else job$progress$fraction) / length(job$labels),
        elapsed = format_duration(as.numeric(difftime(Sys.time(), job$started, units = "secs")))
      ))
    } else {
      state$job <- NULL
      shiny::showNotification(
        paste0(job$title, switch(job$status, done = ": finished.", stopped = ": stopped.", failed = ": failed. See the step's log.")),
        type = if (job$status == "done") "message" else "warning", duration = if (job$status == "done") 5 else 10
      )
      # Start the next step of Run all, unless this one was stopped
      if (job$status == "done" && !job$stopping && is.function(job$then)) {
        run_job_callback(job, job$then)
      } else {
        state$run_all <- NULL
      }
    }
  })

  output$job_panel <- shiny::renderUI({
    f <- frame()
    if (is.null(f)) return(NULL)
    shiny::div(
      class = "fd-job card shadow",
      shiny::div(
        class = "card-body",
        if (!is.null(f$run_all)) {
          shiny::div(class = "small text-muted", paste0("Run steps 2 to 4: on step ", f$run_all$step))
        },
        shiny::div(
          class = "d-flex justify-content-between align-items-baseline",
          shiny::strong(f$title),
          shiny::span(class = "text-muted small", shiny::textOutput("job_elapsed", inline = TRUE))
        ),
        shiny::uiOutput("job_progress"),
        shiny::div(
          class = "d-flex justify-content-between align-items-center",
          shiny::span(
            class = "small text-muted",
            if (f$stopping && !is.null(f$run_all)) {
              "Stopping after this one, then not going on."
            } else if (f$stopping) {
              "Stopping after this one."
            } else {
              "You can use the other steps meanwhile."
            }
          ),
          shiny::actionButton("job_stop", if (f$stopping) "Stop now" else "Stop", class = "btn-sm btn-outline-danger")
        )
      )
    )
  })

  output$job_elapsed <- shiny::renderText({
    p <- progress()
    if (is.null(p)) "" else p$elapsed
  })

  output$job_progress <- shiny::renderUI({
    p <- progress()
    if (is.null(p)) return(NULL)
    shiny::tagList(
      shiny::div(class = "small", p$text),
      if (!is.null(p$detail)) shiny::div(class = "small text-muted", p$detail),
      shiny::div(
        class = "progress my-2", style = "height: 6px;",
        shiny::div(class = "progress-bar", style = paste0("width: ", max(3, round(100 * p$fraction)), "%;"))
      )
    )
  })

  shiny::observeEvent(input$job_stop, {
    job <- state$job
    if (is.null(job)) return()
    # On a job's last unit, stopping after it only stops Run all going on
    last <- job$progress$i >= length(job$labels) && !is.function(job$then)
    if (!job$stopping && !last) {
      job$stopping <- TRUE
      file.create(file.path(job$dir, "stop"))
      return()
    }
    shiny::showModal(shiny::modalDialog(
      title = "Stop now?",
      shiny::p(paste0(
        "This ends ", tolower(job$title), " part way through ", job$progress$label, ". ",
        "Files it was writing may be left incomplete, so run it again before using its results."
      )),
      footer = shiny::tagList(
        shiny::modalButton("Keep running"),
        shiny::actionButton("job_kill", "Stop now", class = "btn-danger")
      )
    ))
  })

  shiny::observeEvent(input$job_kill, {
    shiny::removeModal()
    job <- state$job
    if (is.null(job)) return()
    job$killed <- TRUE
    job$proc$kill()
  })

  # Don't leave a process running once the app is closed
  session$onSessionEnded(function() {
    job <- shiny::isolate(state$job)
    if (!is.null(job) && job$proc$is_alive()) job$proc$kill()
  })
}

#' Run all: import, wavelets and daily statistics for every tag not done yet
#'
#' Each step runs as its own job, with that step's current settings, and the
#' next starts when it has finished. Stopping a step, or a problem with a
#' step's settings, ends Run all.
#'
#' @param steps Named list of functions(then), one per step, in order. Each
#'   starts its step for the tags not done yet, calling then() when it has
#'   finished (at once if there is nothing to do), and returns FALSE if the
#'   step could not start.
#' @noRd
run_all_server <- function(input, state, steps) {
  run_step <- function(i) {
    if (i > length(steps)) {
      state$run_all <- NULL
      shiny::showNotification(
        "Run steps 2 to 4 has finished. Check each step's log, then go on to step 5, PCA.",
        type = "message", duration = NULL
      )
      return()
    }
    # The app's step number: import is step 2
    state$run_all <- list(step = i + 1)
    started <- tryCatch(steps[[i]](then = function() run_step(i + 1)), error = function(e) {
      shiny::showNotification(paste0("Run steps 2 to 4: ", conditionMessage(e)), type = "error", duration = 10)
      FALSE
    })
    if (!isTRUE(started)) {
      state$run_all <- NULL
      shiny::showNotification(
        paste0("Run steps 2 to 4 stopped at step ", i + 1, ", ", names(steps)[i], ". Check its settings, then run again."),
        type = "warning", duration = 10
      )
    }
  }

  shiny::observeEvent(input[["project-run_all"]], {
    if (job_running(state)) return()
    if (is.null(state$project) || nrow(state$tags) == 0) {
      shiny::showNotification("Open a project folder and add tags first.", type = "error")
      return()
    }
    run_step(1)
  })
}
