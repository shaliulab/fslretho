#' Circadian rhythm analysis: periodograms and spectrograms (zeitgebr)

ALGORITHMS <- list(
  Periodogram = list(
    `Chi-square` = zeitgebr::chi_sq_periodogram,
    `Autocorrelation` = zeitgebr::ac_periodogram,
    `Lomb-Scargle` = zeitgebr::ls_periodogram
  ),
  Spectrogram = list(
    `Continuous wavelet transform` = function(...) cwt_spectrogram_per_window(...)
  )
)

#' zeitgebr::cwt_spectrogram with its summary per window applied (3.17.4)
#'
#' The power of the wavelet transform is computed at every sample (every 15 min with spectrogram_standard), and the times are
#' floored to windows of summary_time_window (30 min). zeitgebr means to summarise each window, period by period (mean of the power,
#' sum of the ridge), but the line that does it is not assigned (`out[, .(power = mean(power), ridge = sum(ridge)), by = "t,period"]`
#' without `out <-`), so its result had the samples of each window: 2 rows per fly, t and period. Here the summary is kept: one row
#' per t and period, then the ridge as in zeitgebr (at each t, the period with the most ridge points, not the shortest).
#' @noRd
cwt_spectrogram_per_window <- function(x, period_range = c(behavr::hours(1), behavr::hours(32)), sampling_rate = 1 / behavr::mins(1),
                                       resolution = 1 / 64, summary_time_window = behavr::mins(30)) {
  period <- power <- ridge <- period_at_ridge <- NULL
  upper_period <- ceiling(log2(period_range[2] * sampling_rate))
  lower_period <- floor(log2(period_range[1] * sampling_rate))
  dd <- data.table::data.table(x = x)
  wt <- WaveletComp::analyze.wavelet(dd, "x", loess.span = 0, dj = resolution, dt = 1,
                                     lowerPeriod = 2^lower_period, upperPeriod = 2^upper_period,
                                     make.pval = FALSE, verbose = FALSE, n.sim = 1)
  m <- cbind(expand.grid(wt$axis.2, wt$axis.1 / sampling_rate), as.vector(wt$Power), as.integer(as.vector(wt$Ridge)))
  out <- data.table::as.data.table(m)
  data.table::setnames(out, c("period", "t", "power", "ridge"))
  out[, t := floor(t / summary_time_window) * summary_time_window]
  out[, period := 2^period / sampling_rate]
  out <- out[, list(power = mean(power), ridge = sum(ridge)), by = c("t", "period")]
  ridge_period_dt <- out[, list(period_at_ridge = if (max(ridge) > 0) period[which.max(ridge)] else NA_real_), by = "t"]
  out <- ridge_period_dt[out, on = "t"]
  out[, ridge := ridge > 0 & !is.na(period_at_ridge) & period_at_ridge == period]
  out[, period_at_ridge := NULL]
  out[, ridge := ifelse(period == min(period), FALSE, ridge)]
  data.table::setcolorder(out, c("t", "period", "power", "ridge"))
  out[]
}

#' Default plot of each analysis in esquisse
#' @noRd
RHYTHM_PLOTS <- list(
  Periodogram = list(
    hardcoded_dragula = list(mapping = list(xvar = "period", yvar = "signif_power"), geom = "pop_etho"),
    hardcoded_geom = "pop_etho",
    x_unit = c(period = "hours")
  ),
  Spectrogram = list(
    hardcoded_dragula = list(mapping = list(xvar = "t", yvar = "period"), geom = "tile_etho"),
    hardcoded_geom = "tile_etho",
    x_unit = c(t = "hours"),
    y_unit = c(period = "hours"),
    z_aes = "power"
  )
)

compute_rhythm <- function(type, data, var, algorithm, period_range, alpha = NULL) {
  FUN <- ALGORITHMS[[type]][[algorithm]]
  period_range <- behavr::hours(period_range)
  if (type == "Periodogram") {
    d <- zeitgebr::periodogram_standard(var = var, data = data, period_range = period_range, alpha = alpha, FUN = FUN)
    d[, signif_power := power - signif_threshold]
    zeitgebr::find_peaks(d)
  } else {
    zeitgebr::spectrogram_standard(var = var, data = data, period_range = period_range, FUN = FUN)
  }
}

rhythmAnalysisUI <- function(id, type) {
  ns <- NS(id)
  tagList(
    tags$h2(type),
    fluidRow(
      column(3, uiOutput(ns("y_ui"))),
      column(3, selectInput(ns("algorithm"), label = paste(type, "algorithm"), choices = names(ALGORITHMS[[type]]))),
      column(3, sliderInput(ns("period_range"), label = "Period range (hours)", min = 1, max = 48, value = c(16, 32), step = 1)),
      column(2, if (type == "Periodogram") sliderInput(ns("alpha"), label = "Significance level (alpha)", min = 0.001, max = 0.05, step = 0.001, value = 0.01)),
      column(1, div(
        class = "fsl-rhythm-buttons",
        actionButton(ns("button"), label = "Run", class = "btn-primary"),
        # enabled while the run is going on (see the server)
        actionButton(ns("stop"), label = "Stop", icon = icon("stop"), class = "btn-danger", disabled = "disabled",
                     title = paste("Stop the", tolower(type), "that is being computed"))
      ))
    ),
    esquisseModuleUI(ns("esquisse"))
  )
}

#' @return dataset with the result, as filtered in the plot
#' @noRd
rhythmAnalysisServer <- function(id, input_rv, type) {
  moduleServer(
    id,
    function(input, output, session) {

      result <- dataset_rv()

      output$y_ui <- renderUI({
        data <- req(input_rv$data)
        numeric <- setdiff(names(data)[sapply(data, is.numeric)], c("t", "day", "n_inactive", "n_active"))
        selectInput(session$ns("y"), label = "Signal", choices = numeric, selected = if ("asleep" %in% numeric) "asleep")
      })

      # the run going on: a function that stops it (see in_process), NULL if none. The run has its own R process, which
      # is killed by Stop or when the session ends (in_process): it never keeps a worker shared by all users
      running <- reactiveVal(NULL)
      observeEvent(!is.null(running()), {
        session$sendCustomMessage("fsl-disable", list(id = session$ns("stop"), disabled = is.null(running())))
      })

      observeEvent(input$button, {
        data <- req(input_rv$data)
        req(input$y)
        if (!is.null(running())) {
          showNotification(sprintf("The %s is still being computed: stop it first, or wait.", tolower(type)), type = "warning")
          return()
        }
        name <- input_rv$name
        # a run stopped never calls on_done or on_failed (in_process): only one run at a time
        stopper <- in_background(
          "compute_rhythm",
          list(type = type, data = data, var = input$y, algorithm = input$algorithm,
               period_range = input$period_range, alpha = input$alpha),
          context = paste("computing the", tolower(type)), cancellable = TRUE,
          on_done = function(d) {
            running(NULL)
            set_dataset(result, d, name)
          },
          on_failed = function() running(NULL)
        )
        # NULL without async (the run is already over)
        if (is.function(stopper)) running(stopper)
      })

      observeEvent(input$stop, {
        stopper <- running()
        running(NULL)
        if (is.null(stopper) || !stopper()) {
          showNotification(sprintf("Nothing to stop: no %s is being computed.", tolower(type)), type = "message")
          return()
        }
        # the result of the previous run, if any, stays: nothing of the run stopped is shown
        showNotification(sprintf("%s stopped. The result shown, if any, is that of the previous run.", type),
                         type = "warning", duration = 10, id = session$ns("stopped"))
      })

      do.call(esquisseModuleServer, c(list(id = "esquisse", input_rv = result, data_name = tolower(type)), RHYTHM_PLOTS[[type]]))
    }
  )
}

periodAnalysisUI <- function(id) {
  ns <- NS(id)
  wellPanel(
    rhythmAnalysisUI(ns("periodogram"), "Periodogram"),
    rhythmAnalysisUI(ns("spectrogram"), "Spectrogram")
  )
}

periodAnalysisServer <- function(id, input_rv) {
  moduleServer(
    id,
    function(input, output, session) {
      list(
        periodogram = rhythmAnalysisServer("periodogram", input_rv, "Periodogram"),
        spectrogram = rhythmAnalysisServer("spectrogram", input_rv, "Spectrogram")
      )
    }
  )
}
