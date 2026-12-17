#' Server function of FSLRetho
#'
#' Datasets flow between modules as reactiveValues with slots data, name and time (see dataset_rv).
#' @noRd
server <- function(input, output, session) {

  track_usage()
  welcomePageServer("welcome", session)
  aboutServer("about")

  # the user signed in (NULL if nobody is: the app works without an account)
  user <- accountServer("account")
  logsServer("logs", user)
  output$account_name <- renderUI(if (!is.null(user())) tags$span(icon("user"), user()))

  ## Load ----
  scoring <- scoringParamsServer("scoring")
  load <- loadDataServer("loadData", reload = reactive(input$reload), params = scoring, parent_session = session, user = user)
  # the last dataset loaded, either from the database or from a saved session
  loaded_data <- sessionsServer("sessions", load$dataset, user = user, restore_selection = load$restore_selection,
                                use_session = load$use_session)

  output$dataset_name <- renderText(dataset_title(loaded_data$name, loaded_data$data))
  # the Raw tab opens the snapshot closest to the time clicked
  snapshot_request <- reactiveVal(NULL)
  snapshotViewerServer("snapshotViewer", loaded_data, snapshot_request)

  ## Bin ----
  sleep_data <- binDataServer("sleepBin", loaded_data)
  interactions_data <- binDataServer("interactionsBin", loaded_data, summary_time_window = 30, summary_FUN = "mean")
  bout_data <- binDataServer("boutBin", loaded_data, preproc_FUN = compute_bouts)

  ## Plot ----
  premadePlotsServer("premadePlots", sleep_data, interactions_data)
  raw_data <- rawPlotsServer("rawPlots", sleep_data, interactions_data, snapshot_request, session, loaded_data = loaded_data)

  sleep_plot <- esquisseModuleServer(
    "sleepPlot", sleep_data, x_unit = c(t = "hours"), data_name = "sleep-plot",
    hardcoded_dragula = list(mapping = list(xvar = "t", yvar = "asleep"), geom = "pop_etho"),
    # asleep (the fraction of each bin asleep) shown as minutes asleep per bin, and the units of the distances, frames
    # and midline crosses (see sleep_y_axis)
    y_rescale = function() {
      sleep_y_axis(input[["sleepPlot-esquisse-dragvars"]]$target$yvar[1], input[["sleepBin-summary_time_window"]],
                   input[["sleepBin-summary_FUN"]])
    }
  )
  bout_plot <- esquisseModuleServer(
    "boutPlot", bout_data, x_unit = c(t = "hours"), data_name = "bout-plot",
    hardcoded_dragula = list(mapping = list(xvar = "t", yvar = "duration"), geom = "pop_etho"),
    # bout duration in seconds, or in minutes when the values plotted reach the 1000s
    y_rescale = function(data) {
      list(var = "duration", divisor = if (duration_in_minutes(data)) 60 else 1,
           label = if (duration_in_minutes(data)) "Bout duration (min)" else "Bout duration (s)")
    }
  )

  # one value per fly, from the data shown in the plots above
  # Y axis of the first plot of each tab
  sleep_y <- reactive(input[["sleepPlot-esquisse-dragvars"]]$target$yvar[1])
  bout_y <- reactive(input[["boutPlot-esquisse-dragvars"]]$target$yvar[1])
  sleep_summary <- flySummaryServer("sleepSummary", sleep_plot, loaded_data, tab = "sleep",
                                    vars = c("asleep", "p_wake", "p_doze", "activity", "moving", "interactions", "max_velocity",
                                             "sum_distance", "max_distance", "n_points", "midline_crosses"),
                                    plot_y = sleep_y, full_rv = sleep_data)
  sleep_days <- sleepByDayServer("sleepDays", sleep_plot, loaded_data)
  sleep_latency_rv <- sleepLatencyServer("sleepLatency", sleep_plot, loaded_data, tab = "sleep")
  bouts_listed <- boutsShownServer("boutsShown", bout_plot, bout_data)
  bout_summary <- flySummaryServer("boutSummary", bout_plot, loaded_data, vars = "duration", plot_y = bout_y, bouts_rv = bouts_listed,
                                   tab = "bout")
  bout_durations <- boutDurationsServer("boutDurations", bout_summary, bout_plot, loaded_data)

  ## Period ----
  # the period analysis uses the sleep data with the filters of the sleep plot
  sleep_filtered <- esquisseReplayServer("replay", sleep_data, sleep_plot)
  rhythm <- periodAnalysisServer("periodAnalysis", sleep_filtered)

  ## Export ----
  downloadsServer(
    "downloads",
    datasets = list(
      `sleep-binned` = sleep_plot,
      `sleep-binned-average` = sleep_plot,
      `sleep-scored` = loaded_data,
      `raw-data` = raw_data,
      `bouts` = bout_plot,
      `bouts-one-per-row` = bouts_listed,
      `sleep-summary` = sleep_days,
      `sleep-summary-flies` = sleep_summary,
      `bouts-summary` = bout_durations,
      `sleep-latency` = sleep_latency_rv,
      `periodogram` = rhythm$periodogram,
      `spectrogram` = rhythm$spectrogram
    ),
    loaded = loaded_data,
    plot_y = list(`sleep-binned` = sleep_y, `sleep-binned-average` = sleep_y, `bouts` = bout_y),
    summary_fun = list(
      `sleep-binned` = reactive(input[["sleepBin-summary_FUN"]]),
      `sleep-binned-average` = reactive(input[["sleepBin-summary_FUN"]]),
      `bouts` = reactive(input[["boutBin-summary_FUN"]])
    ),
    plot_target = list(`sleep-binned-average` = reactive(input[["sleepPlot-esquisse-dragvars"]]$target)),
    parent_session = session
  )

  reproducibilityModuleServer(
    "reproducibility", loaded_data,
    params = reactive(list(
      monitor = if (is_dam_dataset(req(loaded_data$data))) "dam" else "ethoscope",
      result_dir = if (is_dam_dataset(loaded_data$data)) load$result_dir_dam() else load$result_dir(),
      scoring = scoring(),
      # the flies selected in the Load tab (NULL: all of them, or a saved session)
      ids = {
        selected <- load$selected_ids()
        if (!is.null(selected) && setequal(selected, as.character(behavr::meta(loaded_data$data)$id))) selected
      },
      # as aligned when it was loaded (or saved, if it is a session)
      sd_nights = sd_nights_kept(loaded_data$data),
      # the time window it was loaded with (NULL: all the data)
      window = data_time_window(loaded_data$data),
      summary_time_window = input[["sleepBin-summary_time_window"]],
      summary_FUN = input[["sleepBin-summary_FUN"]]
    ))
  )
}
