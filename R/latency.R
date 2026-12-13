#' Sleep latency: how long after lights off (ZT12) each fly takes to fall asleep

#' Kinds of latency offered
#' @noRd
LATENCY_KINDS <- c(
  "To the first sleep bout (standard)" = "first",
  "To the longest sleep bout" = "longest"
)

#' Y axis label of a latency
#' @noRd
latency_label <- function(kind) {
  if (identical(kind, "longest")) "Latency to the longest sleep bout (min)" else "Sleep latency (min)"
}

#' Sleep bouts of every fly: runs of consecutive windows asleep
#'
#' A gap in the data (e.g. windows removed by Curate) ends a bout.
#' @param data scored data (one row per window), with id, t (seconds since ZT0) and asleep
#' @return list with bouts (id, start, duration in seconds) and range (id, first, last, window:
#' the first and last window recorded and the window length)
#' @noRd
sleep_bouts <- function(data) {
  d <- data.table::as.data.table(data)
  d <- d[, .(id = as.character(id), t, asleep = as.logical(asleep), interval = if ("interval" %in% names(d)) interval else "default")]
  # sessions saved before version 3.5.0 may have the windows of the SD twice (interval): one row per fly and window
  d <- unique(d[!is.na(asleep)], by = c("id", "t"))
  data.table::setorderv(d, c("id", "t"))
  # the SD can be scored with its own window length
  d[, window := window_lengths(d)]
  d[is.na(window), window := 60]
  range <- d[, .(first = min(t), last = max(t), window = window[1]), by = id]
  d[, run := cumsum(c(TRUE, asleep[-1] != asleep[-.N] | diff(t) > 1.5 * window[-.N])), by = id]
  bouts <- d[asleep == TRUE, .(start = t[1], duration = t[.N] - t[1] + window[.N]), by = .(id, run)]
  list(bouts = bouts[, run := NULL], range = range)
}

#' Sleep latency of every fly, averaged over the ZT12 transitions in its data
#'
#' For every lights off (ZT12, ZT36, ...) recorded for a fly, the time from lights off to the start of
#' the first sleep bout (kind = "first") or of the longest sleep bout (kind = "longest") that starts
#' in that night (ZT12-24). A bout already running at lights off does not count. Nights without
#' a bout starting in them are skipped.
#' @param data scored data (one row per window), with id, t (seconds since ZT0) and asleep
#' @param meta metadata of the flies, added to the result
#' @param kind one of LATENCY_KINDS
#' @param shown optional data.table with id and t (start of each bin), e.g. the data of the sleep plot,
#' with its filters: only its flies, and the nights overlapping its bins, are used
#' @param bin length of the bins of `shown`, in seconds
#' @return data.table with the metadata, value (latency in minutes) and nights (number of nights averaged), with the
#' attribute nights_used (id and zt12, the lights off of each night averaged); NULL if no fly has a latency
#' @noRd
sleep_latency <- function(data, meta, kind = "first", shown = NULL, bin = 0) {
  b <- sleep_bouts(data)
  r <- b$range
  r <- r[last >= first]
  # every lights off between the first and the last window of each fly
  # (lights off counts as recorded if the first window is at most one window after it)
  nights <- r[, {
    lo <- ceiling((first - window - 43200) / 86400)
    hi <- floor((last - 43200) / 86400)
    .(zt12 = if (lo <= hi) 43200 + 86400 * seq(lo, hi) else numeric(0))
  }, by = id]
  if (!is.null(shown)) {
    shown <- data.table::as.data.table(shown)[, .(id = as.character(id), t)]
    nights <- nights[id %in% shown$id]
    nights <- nights[, .(keep = any(shown$t[shown$id == id] >= zt12 - bin & shown$t[shown$id == id] < zt12 + 43200)),
                     by = .(id, zt12)][keep == TRUE, .(id, zt12)]
  }
  if (nrow(nights) == 0 || nrow(b$bouts) == 0) return(NULL)

  in_night <- b$bouts[nights, on = "id", allow.cartesian = TRUE, nomatch = NULL]
  in_night <- in_night[start >= zt12 & start < zt12 + 43200]
  if (nrow(in_night) == 0) return(NULL)
  per_night <- in_night[, .(latency = if (identical(kind, "longest")) start[which.max(duration)] - zt12 else min(start) - zt12),
                        by = .(id, zt12)]
  out <- per_night[, .(value = mean(latency) / 60, nights = .N), by = id]

  meta <- data.table::as.data.table(meta)
  meta <- meta[, !sapply(meta, is.list), with = FALSE]
  meta[, id := as.character(id)]
  out <- meta[out, on = "id"]
  out[, id := factor(id, levels = intersect(sorted_flies(meta), id))]
  out <- out[order(id)]
  data.table::setattr(out, "nights_used", per_night[, .(id, zt12)])
  out
}

#' Box plot of one value per fly, by group
#' @param s data.table with value and the column `x`
#' @param x column of s on the X axis; NULL puts all the flies in one box
#' @param ylab label of the Y axis
#' @noRd
group_boxplot <- function(s, x, ylab) {
  s <- data.table::copy(s)[!is.na(value)]
  s[, group__ := if (is.null(x)) factor(sprintf("All flies (%d)", .N)) else factor(as.character(get(x)))]
  # geom_sina cannot spread a group with one fly, or with all its values the same ("binwidth must be positive"), and then
  # draws no point at all: those groups get plain points, spread sideways
  s[, flat__ := data.table::uniqueN(value) < 2, by = group__]
  gg <- ggplot2::ggplot(s, ggplot2::aes(x = group__, y = value)) +
    ggplot2::geom_boxplot(outlier.shape = NA, width = 0.5, fill = NA)
  if (any(!s$flat__)) {
    # narrow and scaled by width: with few flies per group, the default spread puts points off their group
    gg <- gg + ggforce::geom_sina(ggplot2::aes(colour = group__), data = s[flat__ == FALSE], size = 2.5, alpha = 0.8,
                                  show.legend = FALSE, maxwidth = 0.4, scale = "width", seed = 1)
  }
  if (any(s$flat__)) {
    gg <- gg + ggplot2::geom_point(ggplot2::aes(colour = group__), data = s[flat__ == TRUE], size = 2.5, alpha = 0.8,
                                   show.legend = FALSE, position = ggplot2::position_jitter(width = 0.15, height = 0, seed = 1))
  }
  gg +
    ggplot2::labs(x = if (is.null(x)) NULL else x, y = ylab) +
    ggprism::theme_prism(base_size = 16)
}

sleepLatencyUI <- function(id) {
  ns <- NS(id)
  shinydashboard::box(
    width = NULL, title = "Sleep latency",
    fluidRow(
      column(4, uiOutput(ns("group_ui"))),
      column(
        5,
        tags$details(
          class = "fsl-foldable",
          tags$summary("Latency"),
          radioButtons(ns("kind"), NULL, choices = LATENCY_KINDS, selected = "first")
        )
      )
    ),
    plotOutput(ns("plot"), height = "450px"),
    plot_data_link(ns("plot"), ns("plot_data")),
    plot_data_link(ns("plot"), ns("plot_summary"), "Download group summary (CSV)"),
    window_output(ns("window")),
    helpText(
      "One point per fly: the time from lights off (ZT12) to the start of the first (or the longest) sleep bout of the night, ",
      "averaged over the nights recorded. A bout already running at lights off does not count; nights without sleep are skipped. ",
      "Uses the flies and days shown in the plot above (with its filters). Hover a point to see which fly it is."
    )
  )
}

#' @param plot_rv dataset shown in the sleep plot (filtered binned data): its flies and days are used
#' @param scored_rv the loaded dataset (scored, one row per window), for the bouts and the metadata
#' @param tab name of the tab, see flySummaryServer
#' @return dataset with the latency of every fly
#' @noRd
sleepLatencyServer <- function(id, plot_rv, scored_rv, tab = id) {
  moduleServer(
    id,
    function(input, output, session) {

      output_rv <- dataset_rv()

      output$group_ui <- renderUI({
        meta <- behavr::meta(req(scored_rv$data))
        choices <- setdiff(names(meta)[!sapply(meta, is.list)], c("id", "file_info"))
        selectInput(session$ns("group"), "X axis", choices = c("(none: all flies)" = "", choices),
                    selected = intersect(c("genotype", "condition", "treatment", "sex"), choices)[1], width = "100%")
      })

      latency <- reactive({
        req(scored_rv$data, plot_rv$data, input$kind)
        shown <- plot_rv$data
        bin <- stats::median(diff(sort(unique(shown$t))))
        if (!is.finite(bin) || bin <= 0) bin <- 0
        safely(context = "computing the sleep latency",
               sleep_latency(scored_rv$data, behavr::meta(scored_rv$data), input$kind, shown, bin))
      })

      observeEvent(latency(), {
        s <- data.table::copy(latency())
        data.table::setattr(s, "value_label", latency_label(input$kind))
        set_dataset(output_rv, s, plot_rv$name)
      })

      output$plot <- renderPlot({
        s <- latency()
        validate(need(!is.null(s) && nrow(s) > 0, "No sleep latency: the data shown has no lights off (ZT12) followed by sleep."))
        x <- if (isTruthy(input$group) && input$group %in% names(s)) input$group else NULL
        gg <- group_boxplot(s, x, latency_label(input$kind))
        send_fly_layout(session, "plot", tab, "point", fly_points(gg, s, x),
                        fly_tips(s, latency_label(input$kind), if (is.null(x)) character(0) else x,
                                 extra = function(fly) list(c("Nights averaged", as.character(fly$nights)))))
        gg
      })

      # right-click > Download data (CSV), see plot_data
      output$plot_data <- downloadHandler(
        filename = function() plot_data_filename("sleep-latency", input$kind),
        content = function(file) {
          s <- req(latency())
          x <- if (isTruthy(input$group) && input$group %in% names(s)) input$group else NULL
          data.table::fwrite(fly_values_shown(s, paste0("latency_", input$kind), x, NULL, latency_label(input$kind),
                                              plot_rv$code_filters), file)
        }
      )
      # the link is hidden: its href must be set anyway
      outputOptions(output, "plot_data", suspendWhenHidden = FALSE)
      output$plot_summary <- downloadHandler(
        filename = function() plot_data_filename("sleep-latency-group-summary", input$kind),
        content = function(file) {
          s <- req(latency())
          x <- if (isTruthy(input$group) && input$group %in% names(s)) input$group else NULL
          data.table::fwrite(group_summary_shown(s, paste0("latency_", input$kind), x, latency_label(input$kind)), file)
        }
      )
      outputOptions(output, "plot_summary", suspendWhenHidden = FALSE)

      output$window <- renderText({
        req(plot_rv$data)
        s <- latency()
        safely(context = "describing the data of the values",
               window_latency_text(attr(s, "nights_used"), s, plot_rv$code_filters, sd_nights_kept(scored_rv$data)))
      })

      output_rv
    }
  )
}
