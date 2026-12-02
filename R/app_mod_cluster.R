# App step 6: choose the number of clusters and cluster the days with k-means.

#' Select input of the PCA or clustering results in a project
#' @noRd
results_source_input <- function(id, label) {
  shiny::selectInput(id, label, choices = NULL, width = "100%")
}

#' Keep a results source select input up to date
#' @noRd
update_source_input <- function(session, id, sources, current) {
  shiny::updateSelectInput(
    session, id,
    choices = sources,
    selected = if (isTRUE(current %in% sources)) current else unname(sources[1])
  )
}

#' Cluster colours, as used by k_clustering() and the cluster plots
#' @noRd
cluster_colours <- function(k, palette = "default") {
  unname(cluster_palette(k, palette))
}

#' Whether the 3D cluster view can be shown: it needs the optional 'rgl' package
#' @noRd
has_rgl <- function() requireNamespace("rgl", quietly = TRUE)

#' Days per cluster for each tag, as a wide table
#' @noRd
cluster_day_counts <- function(kmeans_result) {
  # Every cluster, as days classified with a saved model may have none in some
  counts <- table(Tag = kmeans_result$tag_ID, Cluster = factor(kmeans_result$cluster, levels = seq_len(n_clusters(kmeans_result))))
  wide <- as.data.frame.matrix(counts)
  names(wide) <- paste("Cluster", names(wide))
  wide <- cbind(`Tag ID` = rownames(wide), wide, Total = rowSums(counts))
  rownames(wide) <- NULL
  wide
}

#' @noRd
mod_cluster_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, xl = c(5, 7)),
    bslib::card(
      bslib::card_header("K-means clustering"),
      shiny::p(
        "Groups the days into clusters of similar vertical movement behaviour, using the principal components",
        "and daily depth statistics from the previous steps."
      ),
      results_source_input(ns("source"), "PCA results to cluster"),
      shiny::uiOutput(ns("data_note")),
      shiny::checkboxInput(
        ns("standardise"),
        shiny::tagList("Standardise the variables ", help_tip("Scales the principal components and depth statistics to the same range before clustering. Recommended.")),
        value = TRUE
      ),
      shiny::numericInput(
        ns("seed"),
        shiny::tagList("Random seed ", help_tip("K-means starts from random cluster centres. A fixed seed gives the same clusters every time you run it with the same settings.")),
        value = 123, min = 0, step = 1, width = "200px"
      ),
      shiny::h6("1. Choose the number of clusters", class = "mt-2"),
      bslib::layout_column_wrap(
        width = "180px",
        fill = FALSE,
        shiny::numericInput(ns("max_k"), "Largest number to try", value = 10, min = 2, step = 1),
        shiny::checkboxInput(
          ns("calc_gap"),
          shiny::tagList("Gap statistic ", help_tip("Adds a third measure for choosing k. It is slow, as it re-runs k-means on 100 simulated data sets.")),
          value = FALSE
        )
      ),
      shiny::div(shiny::actionButton(ns("plot_k"), "Plot elbow and silhouette", class = "btn-primary")),
      shiny::plotOutput(ns("k_plot"), height = "260px", fill = FALSE),
      shiny::p(
        class = "text-muted small",
        "Choose a number near the 'elbow', where more clusters stop reducing the within-cluster sum of squares by much,",
        "and where the silhouette width is high. The red line marks the number of clusters below."
      ),
      shiny::h6("2. Cluster the days"),
      bslib::layout_column_wrap(
        width = "180px",
        fill = FALSE,
        shiny::numericInput(ns("k"), "Number of clusters (k)", value = 4, min = 2, step = 1),
        shiny::numericInput(
          ns("nstart"),
          shiny::tagList("Random starts ", help_tip("K-means is run this many times from different random centres and the best result kept. 50 or more is recommended.")),
          value = 50, min = 1, step = 1
        )
      ),
      if (has_rgl() && requireNamespace("geometry", quietly = TRUE)) {
        shiny::checkboxInput(ns("polygon"), "Shade each cluster in the 3D view", value = TRUE)
      },
      shiny::selectInput(
        ns("palette"),
        shiny::tagList(
          "Cluster colours ",
          help_tip(paste(
            "Colour-blind friendly uses the Okabe-Ito colours, which people with the common types of colour",
            "blindness can tell apart, for up to 8 clusters, and the viridis colours for more. Used in every plot of",
            "the clusters, here and in step 7."
          ))
        ),
        choices = c("FishDiveR colours" = "default", "Colour-blind friendly" = "colourblind")
      ),
      shiny::div(shiny::actionButton(ns("run_kmeans"), "Run k-means", class = "btn-primary")),
      shiny::h6("Log", class = "mt-3"),
      shiny::verbatimTextOutput(ns("log"))
    ),
    bslib::navset_card_underline(
      title = "Clusters",
      bslib::nav_panel(
        "3D view",
        shiny::uiOutput(ns("scene_note")),
        # Fixed height, so the widget doesn't stretch to fill the card
        if (has_rgl()) {
          shiny::div(style = "height: 500px;", rgl::rglwidgetOutput(ns("cluster_3d"), width = "100%", height = "500px"))
        } else {
          shiny::tagList(
            shiny::p(
              class = "text-muted small",
              "Install the 'rgl' package for a 3D view you can rotate: install.packages(\"rgl\"). ",
              "Until then, the days are shown on the first two principal components."
            ),
            shiny::plotOutput(ns("cluster_2d"), height = "500px")
          )
        },
        shiny::uiOutput(ns("cluster_legend"))
      ),
      bslib::nav_panel(
        "Cluster variables",
        shiny::uiOutput(ns("variables_note")),
        shiny::imageOutput(ns("variables_image"), height = "auto", fill = FALSE)
      ),
      bslib::nav_panel(
        "Days per cluster",
        shiny::uiOutput(ns("days_note")),
        DT::DTOutput(ns("days_table"), fill = FALSE)
      ),
      bslib::nav_panel(
        "Stability",
        shiny::p(
          class = "small",
          "Runs k-means again on random subsets of the days and matches each run's clusters to those found",
          "(by the highest total F1 score), to see how often each cluster is found again."
        ),
        bslib::layout_column_wrap(
          width = "160px",
          fill = FALSE,
          shiny::numericInput(
            ns("n_resamples"),
            shiny::tagList("Resamples ", help_tip("How many random subsets to cluster. 100 or more gives steady results.")),
            value = 100, min = 10, step = 10
          ),
          shiny::numericInput(
            ns("fraction"),
            shiny::tagList("Days in each (%) ", help_tip("The percentage of the days in each subset, chosen at random.")),
            value = 80, min = 10, max = 95, step = 5
          )
        ),
        shiny::div(shiny::actionButton(ns("run_stability"), "Check stability", class = "btn-primary")),
        shiny::uiOutput(ns("stability_note")),
        DT::DTOutput(ns("stability_table"), fill = FALSE),
        shiny::plotOutput(ns("stability_plot"), height = "350px")
      ),
      bslib::nav_panel(
        "Classify new tags",
        shiny::p(
          class = "small",
          "Puts the days of tags into the clusters of a saved model, without clustering again, so new tags get the",
          "same behaviour classes. Each k-means run saves its model as cluster_model_k=<k>.rds in its 5_k-means",
          "folder. A model can also come from another project, or be shared with a paper."
        ),
        shiny::p(
          class = "small text-muted",
          "The tags need their wavelet and daily statistics (steps 2 to 4), made with the same wavelet periods as the",
          "model's tags, and ideally the same sampling (or thinning) interval, day definition, gap filling, surface",
          "threshold and day and night. Settings that differ are reported in the log."
        ),
        path_input(ns("model_file"), "Cluster model file (.rds)"),
        shiny::uiOutput(ns("model_note")),
        shiny::uiOutput(ns("classify_tags_ui")),
        shiny::div(shiny::actionButton(ns("run_classify"), "Classify", class = "btn-primary")),
        shiny::uiOutput(ns("classify_note")),
        DT::DTOutput(ns("classify_table"), fill = FALSE)
      )
    )
  )
}

#' @noRd
mod_cluster_server <- function(id, state) {
  shiny::moduleServer(id, function(input, output, session) {
    cluster_log <- shiny::reactiveVal(character())
    k_plot <- shiny::reactiveVal(NULL)
    # The 3D view (an rgl widget), "2d" for the 2D view, or NULL before k-means
    scene <- shiny::reactiveVal(NULL)

    sources <- shiny::reactive({
      state$refresh
      shiny::req(state$project)
      kmeans_sources(state$project, state$tags$tag_ID)
    })

    shiny::observe({
      update_source_input(session, "source", sources(), shiny::isolate(input$source))
    })

    kmeans_data <- shiny::reactive({
      state$refresh
      shiny::req(input$source)
      file <- file.path(input$source, "5_k-means", "combined_stats.rds")
      shiny::req(file.exists(file))
      readRDS(file)
    })

    # The latest k-means result saved for this source
    saved_kmeans <- shiny::reactive({
      state$refresh
      shiny::req(input$source)
      file <- file.path(input$source, "5_k-means", "kmeans_result.rds")
      if (file.exists(file)) readRDS(file) else NULL
    })

    output$data_note <- shiny::renderUI({
      if (length(sources()) == 0) {
        return(shiny::p(class = "text-muted", "Run the PCA in step 5 first."))
      }
      data <- kmeans_data()
      n_pcs <- length(grep("^PC[0-9]+$", names(data)))
      n_vars <- sum(vapply(data, is.numeric, logical(1)))
      shiny::p(class = "text-muted small", paste0(
        nrow(data), " ", day_word("window" %in% names(data)), " from ", length(unique(data$tag_ID)), " tag(s): ", n_pcs, " principal components and ",
        n_vars - n_pcs, " depth statistics."
      ))
    })

    output$log <- shiny::renderText({
      log <- cluster_log()
      if (length(log) == 0) "No clustering run yet this session." else paste(log, collapse = "\n")
    })

    # The random seed, or NULL for none. Set in each job, as it may run in
    # another R process
    seed <- function() {
      if (isTRUE(input$seed >= 0)) round(input$seed) else NULL
    }

    # The result of a job of one unit, or a failure if it was stopped
    only_result <- function(results) {
      if (length(results) == 1) results[[1]] else list(ok = FALSE, log = character())
    }

    ## 1. Elbow and silhouette plots
    shiny::observeEvent(input$plot_k, {
      if (job_running(state)) return()
      data <- kmeans_data()
      if (!isTRUE(input$max_k >= 2)) {
        shiny::showNotification("Enter a largest number of clusters of 2 or more.", type = "error")
        return()
      }
      unit <- job_unit(
        "Elbow and silhouette plots",
        function(seed, ...) {
          if (!is.null(seed)) set.seed(seed)
          select_k(...)
        },
        args = list(
          seed = seed(),
          data, standardise = isTRUE(input$standardise), Max.k = round(input$max_k),
          v_line = if (isTRUE(input$k >= 1)) round(input$k) else NULL,
          calc_gap = isTRUE(input$calc_gap), plot_gap = isTRUE(input$calc_gap),
          output = TRUE, output_folder = state$project, verbose = TRUE
        )
      )
      start_job(
        state, "Trying numbers of clusters", list(unit),
        on_done = function(results, status, note) {
          res <- only_result(results)
          cluster_log(c(paste0("== Choosing k: ", if (res$ok) "done" else "FAILED"), res$log, note))
          if (res$ok) k_plot(res$value)
        }
      )
    })

    output$k_plot <- shiny::renderPlot(
      {
        shiny::req(k_plot())
        k_plot()
      },
      res = 96
    )

    ## 2. K-means
    shiny::observeEvent(input$run_kmeans, {
      if (job_running(state)) return()
      data <- kmeans_data()
      k <- round(input$k)
      if (!isTRUE(k >= 2 && k < nrow(data))) {
        shiny::showNotification(paste0("Choose between 2 and ", nrow(data) - 1, " clusters."), type = "error")
        return()
      }
      unit <- job_unit(
        paste("k =", k),
        function(seed, data, pc_file, ...) {
          if (!is.null(seed)) set.seed(seed)
          args <- list(...)
          # K-means, then save it as a model for classifying new tags
          cluster <- function() {
            km <- do.call(k_clustering, c(list(data), args))
            save_app_cluster_model(pc_file, data, km, args$output_folder)
          }
          if (!has_rgl()) {
            cluster()
            return(if (all(c("PC1", "PC2") %in% names(data))) "2d" else NULL)
          }
          # Draw the 3D plot off screen, then show it in the app
          rgl::open3d(useNULL = TRUE)
          tryCatch(
            {
              cluster()
              # Replace rgl's legend, drawn as a large background image, with
              # one under the 3D view. Make the widget here: it holds any
              # images itself, while a scene refers to files in this R
              # process's temporary folder, deleted once a job ends
              if (all(c("PC1", "PC2", "PC3") %in% names(data))) {
                rgl::bg3d(color = "white")
                rgl::rglwidget(rgl::scene3d())
              }
            },
            finally = rgl::close3d()
          )
        },
        args = list(
          seed = seed(), data = data, pc_file = file.path(input$source, "4_PCA", "pc_results.rds"),
          standardise = isTRUE(input$standardise), k = k, nstart = round(input$nstart),
          polygon = isTRUE(input$polygon), output = TRUE, output_folder = state$project, verbose = TRUE,
          palette = state$palette
        )
      )
      start_job(
        state, "Clustering days", list(unit),
        on_done = function(results, status, note) {
          res <- only_result(results)
          cluster_log(c(paste0("== K-means with k = ", k, ": ", if (res$ok) "done" else "FAILED"), res$log, note))
          if (res$ok) scene(res$value)
          state$refresh <- state$refresh + 1
        }
      )
    })

    ## Colours, shared with the results step
    shiny::observe({
      if (!is.null(input$palette)) state$palette <- input$palette
    })

    ## 3. Stability of the clusters
    saved_stability <- shiny::reactive({
      km <- saved_kmeans()
      shiny::req(km)
      file <- file.path(input$source, "5_k-means", paste0("cluster_stability_k=", length(unique(km$cluster)), ".rds"))
      if (file.exists(file)) readRDS(file) else NULL
    })

    shiny::observeEvent(input$run_stability, {
      if (job_running(state)) return()
      km <- saved_kmeans()
      data <- kmeans_data()
      if (is.null(km) || length(km$cluster) != nrow(data)) {
        shiny::showNotification("Run k-means on these PCA results first.", type = "error")
        return()
      }
      if (!isTRUE(input$n_resamples >= 1) || !isTRUE(input$fraction > 0 && input$fraction < 100)) {
        shiny::showNotification("Enter 1 or more resamples, and between 1 and 99% of the days.", type = "error")
        return()
      }
      standardise <- if (is.null(km$settings)) isTRUE(input$standardise) else isTRUE(km$settings$standardise)
      nstart <- if (is.null(km$settings)) round(input$nstart) else km$settings$nstart
      unit <- job_unit(
        paste(round(input$n_resamples), "resamples"),
        function(seed, ...) {
          if (!is.null(seed)) set.seed(seed)
          cluster_stability(...)
          invisible(NULL)
        },
        args = list(
          seed = seed(),
          data, k = length(unique(km$cluster)), kmeans_result = km, standardise = standardise, nstart = nstart,
          n_resamples = round(input$n_resamples), fraction = input$fraction / 100,
          output = TRUE, output_folder = state$project, palette = state$palette, verbose = TRUE
        )
      )
      start_job(
        state, "Checking cluster stability", list(unit),
        on_done = function(results, status, note) {
          res <- only_result(results)
          cluster_log(c(paste0("== Cluster stability: ", if (res$ok) "done" else "FAILED"), res$log, note))
          state$refresh <- state$refresh + 1
        }
      )
    })

    output$stability_note <- shiny::renderUI({
      st <- if (is.null(saved_kmeans())) NULL else saved_stability()
      if (is.null(st)) {
        return(shiny::p(class = "text-muted mt-2", "Run k-means, then check the stability of its clusters."))
      }
      shiny::p(
        class = "small mt-2",
        paste0(
          "Over ", st$settings$n_resamples, " resamples of ", round(100 * st$settings$fraction), "% of the days: mean accuracy ",
          round(st$overall[["accuracy"]], 2), ", adjusted Rand index ", round(st$overall[["adjusted_rand"]], 2), ". ",
          "Mean Jaccard similarity (Hennig 2007): below 0.5 the cluster has dissolved; 0.6 to 0.75 a pattern with uncertain days; ",
          "above 0.75 stable; above 0.85 highly stable."
        )
      )
    })

    output$stability_table <- DT::renderDT({
      st <- saved_stability()
      shiny::req(st)
      tab <- st$clusters
      tab[c("f1_mean", "f1_sd", "jaccard_mean", "jaccard_sd")] <- lapply(tab[c("f1_mean", "f1_sd", "jaccard_mean", "jaccard_sd")], round, 3)
      names(tab) <- c("Cluster", "Days", "F1 (mean)", "F1 (SD)", "Jaccard (mean)", "Jaccard (SD)", "Stability")
      DT::datatable(tab, rownames = FALSE, selection = "none", options = list(dom = "t", pageLength = 100))
    })

    output$stability_plot <- shiny::renderPlot(
      {
        st <- saved_stability()
        shiny::req(st)
        plot_stability(st, state$palette)
      },
      res = 96
    )

    ## Results
    output$scene_note <- shiny::renderUI({
      if (is.null(scene())) {
        shiny::p(class = "text-muted", "Run k-means to see each day plotted on the first three principal components, coloured by cluster. Drag to rotate, scroll to zoom.")
      }
    })

    if (has_rgl()) {
      output$cluster_3d <- rgl::renderRglwidget({
        shiny::req(scene(), !identical(scene(), "2d"))
        scene()
      })
    }

    # Without rgl: the days on the first two principal components
    output$cluster_2d <- shiny::renderPlot(
      {
        shiny::req(scene())
        km <- saved_kmeans()
        data <- kmeans_data()
        shiny::req(km, all(c("PC1", "PC2") %in% names(data)), length(km$cluster) == nrow(data))
        k <- length(unique(km$cluster))
        plot_data <- data.frame(PC1 = data$PC1, PC2 = data$PC2, cluster = factor(km$cluster, levels = seq_len(k)))
        ggplot2::ggplot(plot_data, ggplot2::aes(PC1, PC2, colour = cluster)) +
          ggplot2::geom_point(size = 2, alpha = 0.8) +
          ggplot2::scale_colour_manual(values = cluster_colours(k, state$palette), guide = "none") +
          ggplot2::theme_bw()
      },
      res = 96
    )

    output$cluster_legend <- shiny::renderUI({
      shiny::req(scene())
      km <- saved_kmeans()
      shiny::req(km)
      k <- length(unique(km$cluster))
      shiny::div(
        class = "d-flex flex-wrap gap-3 justify-content-center small",
        lapply(seq_len(k), function(i) {
          shiny::span(
            shiny::span(style = paste0("display:inline-block;width:12px;height:12px;margin-right:4px;background:", cluster_colours(k, state$palette)[i], ";")),
            paste("Cluster", i)
          )
        })
      )
    })

    variables_file <- shiny::reactive({
      km <- saved_kmeans()
      shiny::req(km)
      k <- length(unique(km$cluster))
      file.path(input$source, "5_k-means", paste0("cluster_variables_k=", k, "_colour.png"))
    })

    output$variables_note <- shiny::renderUI({
      if (is.null(saved_kmeans())) {
        shiny::p(class = "text-muted", "Run k-means to see the mean standardised value of each variable in each cluster.")
      }
    })

    output$variables_image <- shiny::renderImage(
      {
        file <- variables_file()
        shiny::req(file.exists(file))
        list(src = file, contentType = "image/png", width = "100%", alt = "Mean standardised value of each variable by cluster")
      },
      deleteFile = FALSE
    )

    output$days_note <- shiny::renderUI({
      if (is.null(saved_kmeans())) {
        shiny::p(class = "text-muted", "Run k-means to see how many days of each tag are in each cluster.")
      }
    })

    output$days_table <- DT::renderDT({
      km <- saved_kmeans()
      shiny::req(km)
      DT::datatable(cluster_day_counts(km), rownames = FALSE, selection = "none", fillContainer = FALSE, options = list(dom = "t", pageLength = 1000))
    })

    ## 4. Classify new tags with a saved model
    browse <- browse_server(input, session)

    shiny::observeEvent(input$model_file_browse, {
      typed <- trimws(if (is.null(input$model_file)) "" else input$model_file)
      start_dir <- if (nzchar(typed) && file.exists(typed)) dirname(typed) else if (!is.null(input$source)) file.path(input$source, "5_k-means") else state$project
      browse("file", "Choose a cluster model (cluster_model_k=...rds)", start_dir, function(path) {
        shiny::updateTextInput(session, "model_file", value = path)
      })
    })

    # The chosen model, or an error message
    model <- shiny::reactive({
      path <- trimws(if (is.null(input$model_file)) "" else input$model_file)
      if (!nzchar(path)) return(NULL)
      if (!file.exists(path)) return("No file there.")
      m <- tryCatch(readRDS(path), error = function(e) NULL)
      if (!inherits(m, "FishDiveR_model")) return("This isn't a cluster model saved by FishDiveR (cluster_model_k=...rds).")
      m
    })

    output$model_note <- shiny::renderUI({
      m <- model()
      if (is.null(m)) {
        return(shiny::p(class = "text-muted small", "Choose a model file, e.g. one saved by k-means in this or another project."))
      }
      if (is.character(m)) return(shiny::p(class = "text-danger small", m))
      shiny::p(class = "small", model_summary_text(m))
    })

    # Tags with wavelet and depth statistics
    classifiable_tags <- shiny::reactive({
      state$refresh
      shiny::req(state$project)
      tags <- state$tags$tag_ID
      has_stats <- vapply(tags, function(tag) {
        all(file.exists(file.path(state$project, tag, "3_Stats", paste0(tag, c("_waveStats.csv", "_depthStats.csv")))))
      }, logical(1))
      tags[has_stats]
    })

    output$classify_tags_ui <- shiny::renderUI({
      tags <- classifiable_tags()
      if (length(tags) == 0) {
        return(shiny::p(class = "text-muted small", "No tags have their wavelet and daily statistics yet: run steps 2 to 4 first."))
      }
      chosen <- shiny::isolate(input$classify_tags)
      shiny::checkboxGroupInput(session$ns("classify_tags"), "Tags to classify", choices = tags, selected = if (is.null(chosen)) tags else chosen, inline = TRUE)
    })

    shiny::observeEvent(input$run_classify, {
      if (job_running(state)) return()
      m <- model()
      if (!inherits(m, "FishDiveR_model")) {
        shiny::showNotification("Choose a cluster model file first.", type = "error")
        return()
      }
      tags <- intersect(input$classify_tags, classifiable_tags())
      if (length(tags) == 0) {
        shiny::showNotification("Choose the tags to classify.", type = "error")
        return()
      }
      unit <- job_unit(
        paste("Classifying", length(tags), if (length(tags) == 1) "tag" else "tags"),
        function(...) {
          classify_days(...)
          invisible(NULL)
        },
        args = list(
          model = trimws(input$model_file), tag_vector = tags, data_folder = state$project,
          output = TRUE, output_folder = state$project, verbose = TRUE
        )
      )
      start_job(
        state, "Classifying days", list(unit),
        on_done = function(results, status, note) {
          res <- only_result(results)
          cluster_log(c(paste0("== Classifying with a saved model: ", if (res$ok) "done" else "FAILED"), res$log, note))
          if (!res$ok) shiny::showNotification("Classifying failed: see the log.", type = "error", duration = 10)
          state$refresh <- state$refresh + 1
        }
      )
    })

    saved_classified <- shiny::reactive({
      state$refresh
      shiny::req(state$project)
      file <- file.path(state$project, "Classified", "5_k-means", "kmeans_result.rds")
      if (file.exists(file)) readRDS(file) else NULL
    })

    output$classify_note <- shiny::renderUI({
      cl <- saved_classified()
      if (is.null(cl)) return(NULL)
      d <- cl$days
      m <- cl$settings$model
      shiny::p(
        class = "small mt-3",
        paste0(
          "Last classification: ", nrow(d), " ", day_word(!is.null(d$window)), " of ", and_list(unique(d$tag_ID)), " into the ", cl$settings$k,
          " clusters of a model of ", and_list(m$tags), ". ", sum(d$unusual), " ", if (sum(d$unusual) == 1) "day is" else "days are",
          " unusual: farther from their cluster's centre than any day of the model, so possibly a behaviour it hasn't seen. ",
          "See the results, plots and methods text in step 7, under 'Classified with a saved model'."
        )
      )
    })

    output$classify_table <- DT::renderDT({
      cl <- saved_classified()
      shiny::req(cl)
      tab <- cluster_day_counts(cl)
      tab$Unusual <- vapply(tab$`Tag ID`, function(tag) sum(cl$days$unusual[cl$days$tag_ID == tag]), numeric(1))
      DT::datatable(tab, rownames = FALSE, selection = "none", fillContainer = FALSE, options = list(dom = "t", pageLength = 1000))
    })
  })
}

#' Save the cluster model of a k-means run in the app, if its PCA is saved
#' @noRd
save_app_cluster_model <- function(pc_file, data, kmeans_result, project) {
  if (!file.exists(pc_file)) return(invisible(NULL))
  tryCatch(
    cluster_model(readRDS(pc_file), data, kmeans_result, data_folder = project, output = TRUE, output_folder = project, verbose = TRUE),
    error = function(e) message("The cluster model wasn't saved: ", conditionMessage(e))
  )
  invisible(NULL)
}

#' One-paragraph description of a cluster model, for the app
#' @noRd
model_summary_text <- function(m) {
  paste0(
    m$k, " clusters of ", m$days, " ", day_word(isTRUE(m$windowed)), " from ", if (length(m$tags) == 1) "tag " else "tags ", and_list(m$tags), "; ",
    length(m$pca$variables), " wavelet statistics in ", ncol(m$pca$loadings), " principal components (",
    round(m$pca$variance, 1), "% of the variance) and ", length(m$kmeans$depth_variables), " depth statistics",
    if (!is.null(m$wavelet$LP)) paste0("; wavelet periods ", m$wavelet$LP, " min to ", m$wavelet$UP, " h with ", m$wavelet$SO, " suboctaves"),
    ". Made with FishDiveR ", m$version, " on ", format(m$created), "."
  )
}
