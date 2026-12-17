#' Raw tab: the tracking data of a single fly, at full resolution, next to its sleep trace
#'
#' The raw data is loaded again from the .db file (it is not kept in memory) and annotated with whether the SD was
#' running. Only the hours to plot are read (3.18.1): the time range of the tab, inside the time window the dataset was
#' loaded with (see time_window.R), both in hours since ZT0 after the alignment on the SD if any. They are turned into
#' seconds since the recording started and given to scopr (min_time, max_time), which puts them in the SQL query.
#' @param time_range c(from, to), hours since ZT0: the time range of the tab
#' @param window the time window of the loaded dataset (see data_time_window; NULL: the whole recording)
#' @noRd
load_raw_fly <- function(meta, time_range, downsample, window = NULL) {
  meta <- data.table::copy(meta)
  range <- raw_time_range(time_range, window)
  if (is.null(range)) stop("the time range is outside the time window of the loaded data (", time_window_label(window), ")")
  # the raw data has the original times: they are aligned on the SD, as the loaded dataset, at the end
  shift <- sd_shift_seconds(meta)
  sd_columns <- intersect(c("start_sd", "end_sd"), names(meta))
  for (col in sd_columns) data.table::set(meta, j = col, value = meta[[col]] + shift)
  # file_info was simplified to a path when the data was loaded
  meta$file_info <- lapply(meta$file_info, function(x) list(path = x, file = basename(x)))
  # only the rows from ZT range[1] to range[2] are read from the .db file: no margin, the raw data is not scored
  meta <- add_time_window_limits(meta, time_window(range[1], range[2]), margin = 0, shift_days = shift / SECONDS_PER_DAY)
  d <- scopr::load_ethoscope(meta, cache = fslretho_conf()$scopr$folders$cache$path, reference_hour = NA, map_arg = TIME_WINDOW_MAP_ARG)
  if (is.null(d) || nrow(d) == 0) stop("there is no tracking data for this fly in the selected time range")
  # [from, to), as the time window of the Load tab
  d <- d[t - shift >= range[1] * 3600 & t - shift < range[2] * 3600]
  if (nrow(d) == 0) stop("this fly has no data in the selected time range")

  # annotate every raw data point: the time window must be very small
  sd_annot <- data.table::as.data.table(sd_inprogress_annotation(d, time_window_length = 0.1))
  d <- data.table::as.data.table(behavr::rejoin(d))
  # list columns (file_info) are not needed and break complete.cases; nor are the limits given to scopr
  d[, names(d)[sapply(d, is.list)] := NULL]
  d[, intersect(unlist(TIME_WINDOW_MAP_ARG), names(d)) := NULL]
  data.table::setkey(d, id, t)
  data.table::setkey(sd_annot, id, t)
  d <- sd_annot[, .(t, sd_on)][d, on = "t", roll = TRUE]
  d <- d[stats::complete.cases(d)]
  for (col in c("t", intersect(sd_columns, names(d)))) data.table::set(d, j = col, value = d[[col]] - shift)
  d[seq(1, nrow(d), by = downsample)]
}

#' The hours the Raw tab reads: its time range, inside the time window of the loaded dataset
#' @param time_range c(from, to), hours since ZT0
#' @param window see time_window (NULL or NA ends: no limit)
#' @return c(from, to), or NULL if they do not overlap
#' @noRd
raw_time_range <- function(time_range, window = NULL) {
  from <- as.numeric(time_range[1])
  to <- as.numeric(time_range[2])
  if (!is_full_window(window)) {
    if (!is.na(window[["from"]])) from <- max(from, window[["from"]])
    if (!is.na(window[["to"]])) to <- min(to, window[["to"]])
  }
  if (to <= from) NULL else c(from, to)
}

#' The bounds of the time range slider of the Raw tab: the time window of the loaded dataset (an open end: 7 days after
#' its start), or 0-7 days without one
#' @noRd
raw_slider_bounds <- function(window = NULL) {
  from <- if (is_full_window(window) || is.na(window[["from"]])) 0 else window[["from"]]
  to <- if (is_full_window(window) || is.na(window[["to"]])) from + 7 * 24 else window[["to"]]
  c(from, to)
}

raw_plot <- function(data, y, x_limits, geom = ggplot2::geom_point()) {
  ggplot2::ggplot(data, ggplot2::aes(x = t, y = .data[[y]])) +
    geom +
    ggetho::scale_x_hours(limits = x_limits) +
    ggetho::stat_ld_annotations(height = 1, alpha = 0.2, color = NA) +
    ggplot2::facet_wrap("id") +
    ggprism::theme_prism(base_size = 20)
}

rawPlotsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      column(3, uiOutput(ns("animal_id_ui"))),
      column(4,
             sliderInput(ns("time_range"), label = "Time range (hours since ZT0)", min = 0, max = 7 * 24, step = 1, value = c(0, 7 * 24), width = "100%"),
             # the time window of the loaded dataset, if any: the slider stays inside it
             uiOutput(ns("window_note"))),
      column(2, numericInput(ns("downsample"), label = "Keep 1 point every", value = 100, min = 1, max = 1000, step = 1)),
      # ticked when a fly whose recording has an SD schedule is chosen
      column(2, checkboxInput(ns("sd_only"), "SD only", value = FALSE)),
      column(1, actionButton(ns("button"), "Plot", class = "btn-primary"))
    ),
    fluidRow(
      column(3, checkboxInput(ns("hover_snapshot"), "Show the snapshot when hovering the plots", value = FALSE)),
      column(5, conditionalPanel(
        "input.hover_snapshot", ns = ns,
        radioButtons(ns("hover_view"), label = NULL, inline = TRUE,
                     choices = c("Whole snapshot" = "whole", "Only the ROI of the fly" = "roi"))
      ))
    ),
    helpText("Click on any plot to open the snapshot taken closest to that time, in the snapshot viewer."),
    uiOutput(ns("hover_info")),
    # shown next to the mouse (see my_javascript.js)
    uiOutput(ns("snapshot_tip"), class = "fsl-snapshot-tip"),
    lapply(RAW_PLOTS, function(p) {
      div(class = "fsl-clickable fsl-snapshot-hover", plotOutput(
        ns(p), click = ns(paste0(p, "_click")),
        hover = hoverOpts(ns(paste0(p, "_hover")), delay = 100, delayType = "throttle"), height = "300px"
      ))
    })
  )
}

RAW_PLOTS <- c("plot_x", "plot_y", "plot_sleep", "plot_interactions")

#' @param snapshot_request reactiveVal read by the snapshot viewer (see snapshotViewerServer)
#' @param loaded_data the dataset loaded (see sessionsServer), with its time window: the binned sleep_data has none
#' @return dataset with the raw data of the plotted fly
#' @noRd
rawPlotsServer <- function(id, sleep_data, interactions_data, snapshot_request = reactiveVal(NULL), parent_session = NULL,
                           loaded_data = sleep_data) {
  moduleServer(
    id,
    function(input, output, session) {

      output_rv <- dataset_rv()
      fly_meta <- reactiveVal(NULL)

      # click on a plot: show the closest snapshot
      for (p in RAW_PLOTS) local({
        click <- paste0(p, "_click")
        observeEvent(input[[click]], {
          meta <- req(fly_meta())
          snapshot_request(list(
            dbfile = as.character(unlist(meta$file_info))[1], t = input[[click]]$x,
            reference_hour = meta$reference_hour[1], shift = sd_shift_seconds(meta)[1], at = Sys.time()
          ))
          if (!is.null(parent_session)) shinydashboard::updateTabItems(parent_session, "tabs", "snapshot")
        })
      })

      # the position of the mouse in the plot it is over (NULL outside the plots)
      hovered <- reactive({
        hover <- NULL
        for (p in RAW_PLOTS) if (!is.null(input[[paste0(p, "_hover")]])) hover <- input[[paste0(p, "_hover")]]
        hover
      })

      output$hover_info <- renderUI({
        hover <- hovered()
        if (is.null(hover) || is.null(fly_meta())) return(tags$p(HTML("&nbsp;")))
        tags$p(tags$b(sprintf("ZT %.2f h", hover$x / 3600)), "- click to open the closest snapshot")
      })

      # Snapshot next to the mouse: the snapshots of the recording of the plotted fly, read once per fly
      hover_index <- reactive({
        meta <- req(fly_meta())
        dbfile <- as.character(unlist(meta$file_info))[1]
        safely(context = "listing the snapshots", {
          rois <- read_roi_map(dbfile)
          list(
            dbfile = dbfile, shots = list_snapshots(dbfile),
            offset = snapshot_offset(dbfile, meta$reference_hour[1], sd_shift_seconds(meta)[1]),
            roi = rois[roi_value == meta$region_id[1]]
          )
        })
      })
      # the snapshot closest to the mouse: changes only when another snapshot is closer, so that
      # the picture is not sent again at every move of the mouse
      hover_shot <- reactiveVal(NULL)
      observeEvent(fly_meta(), hover_shot(NULL))
      observe({
        req(isTRUE(input$hover_snapshot))
        hover <- req(hovered())
        index <- req(hover_index())
        req(nrow(index$shots) > 0)
        shot <- nearest_snapshot(index$shots, hover$x, index$offset)
        if (!identical(shot$id, isolate(hover_shot())$id)) hover_shot(shot)
      })

      output$snapshot_tip <- renderUI({
        req(isTRUE(input$hover_snapshot))
        index <- req(hover_index())
        if (nrow(index$shots) == 0) return(div(class = "fsl-snapshot-tip-caption", "This recording has no snapshots"))
        shot <- req(hover_shot())
        img <- safely(context = "reading the snapshot", read_snapshot(index$dbfile, shot$id))
        req(img)
        zt <- shot$t / 1000 + index$offset
        snapshot_preview(
          img, roi = index$roi, crop = identical(input$hover_view, "roi"),
          width = if (identical(input$hover_view, "roi")) 400 else 320,
          caption = sprintf("Snapshot at ZT %.2f h (%s GMT)", zt / 3600, format(shot$datetime, "%Y-%m-%d %H:%M"))
        )
      })
      outputOptions(output, "snapshot_tip", suspendWhenHidden = FALSE)

      # "SD only" is ticked by default only if the recording of the chosen fly has an SD schedule
      observeEvent(input$animal_id, {
        data <- req(sleep_data$data)
        if (is_dam_dataset(data)) return()
        meta <- behavr::meta(data)
        dbfile <- as.character(unlist(meta[id == input$animal_id]$file_info))[1]
        if (is.na(dbfile)) return()
        has_sd <- tryCatch(length(recording_stimulation(dbfile)$date_range) >= 2, error = function(e) FALSE)
        updateCheckboxInput(session, "sd_only", value = has_sd)
      })

      # the time window of the loaded dataset (3.18.0; NULL: the whole recording): the time range is chosen inside it,
      # and only its hours are read from the .db file
      loaded_window <- reactive({
        data <- loaded_data$data
        if (is.null(data) || is_dam_dataset(data)) NULL else data_time_window(data)
      })
      observeEvent(loaded_window(), ignoreNULL = FALSE, {
        bounds <- raw_slider_bounds(loaded_window())
        current <- isolate(input$time_range)
        value <- if (is.null(current)) bounds else c(max(current[1], bounds[1]), min(current[2], bounds[2]))
        if (value[2] <= value[1]) value <- bounds
        label <- if (is.null(loaded_window())) "Time range (hours since ZT0)" else "Time range (hours since ZT0, inside the time window)"
        updateSliderInput(session, "time_range", label = label, min = bounds[1], max = bounds[2], value = value)
      })
      output$window_note <- renderUI({
        w <- loaded_window()
        if (is.null(w)) return(NULL)
        helpText(sprintf("The data was loaded with the time window %s: the slider goes from ZT %s to ZT %s h, and only these hours are read.",
                         time_window_label(w), format(raw_slider_bounds(w)[1], drop0trailing = TRUE),
                         format(raw_slider_bounds(w)[2], drop0trailing = TRUE)))
      })

      output$animal_id_ui <- renderUI({
        selectizeInput(session$ns("animal_id"), label = "Fly", choices = as.character(behavr::meta(req(sleep_data$data))$id))
      })

      observeEvent(input$button, {
        if (is_dam_dataset(req(sleep_data$data))) {
          showNotification("The Raw tab shows ethoscope tracking data. DAM monitors only record beam crosses: see their activity in the Sleep analysis tab.", type = "warning", duration = 10)
          return()
        }
        meta <- behavr::meta(req(sleep_data$data))
        meta <- meta[id == req(input$animal_id)]
        if (nrow(meta) == 0) {
          showNotification("This fly is not in the loaded dataset anymore. Pick another one.", type = "warning")
          return()
        }
        sd_only <- input$sd_only
        name <- sleep_data$name
        fly_meta(meta)
        in_background(
          "load_raw_fly", list(meta = meta, time_range = input$time_range, downsample = max(1, input$downsample),
                               window = loaded_window()),
          context = "loading the raw data", cancellable = TRUE,
          on_done = function(d) {
            if (sd_only) {
              d <- d[sd_on == TRUE]
              if (nrow(d) == 0) {
                showNotification("This fly has no data during SD. Untick 'SD only' to see all the data.", type = "warning")
                return()
              }
            }
            set_dataset(output_rv, d, name)
          }
        )
      })

      x_limits <- reactive({
        t <- req(output_rv$data)$t
        c(floor(min(t) / 3600), ceiling(max(t) / 3600)) * 3600
      })

      # binned data of the plotted fly, in the plotted time range
      fly_binned <- function(rv) {
        fly <- as.character(req(output_rv$data)$id[1])
        limits <- x_limits()
        d <- data.table::as.data.table(behavr::rejoin(req(rv$data)))
        d[as.character(id) == fly & t >= limits[1] & t <= limits[2]]
      }

      output$plot_x <- renderPlot(raw_plot(output_rv$data, "x", x_limits()))
      output$plot_y <- renderPlot(raw_plot(output_rv$data, "y", x_limits()))
      output$plot_sleep <- renderPlot(raw_plot(fly_binned(sleep_data), "asleep", x_limits(), ggetho::geom_pop_etho()))
      output$plot_interactions <- renderPlot(raw_plot(fly_binned(interactions_data), "interactions", x_limits(), ggetho::geom_pop_etho()))

      output_rv
    }
  )
}
