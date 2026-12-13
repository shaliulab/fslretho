#' One value per fly, shown as bars below the Sleep and Bout plots

#' Periods the per-fly values can be computed over
#' @noRd
SUMMARY_PERIODS <- c(
  "Whole period shown (total)" = "total",
  "Average per day" = "per_day",
  "Light phase (ZT 0-12), per day" = "L",
  "Dark phase (ZT 12-24), per day" = "D"
)

#' Sort the flies by date, machine (or DAM monitor file) and region
#' @return the ids, in order
#' @noRd
sorted_flies <- function(meta) {
  meta <- data.table::as.data.table(meta)
  date <- if ("datetime" %in% names(meta)) as.character(meta$datetime)
          else if ("start_datetime" %in% names(meta)) as.character(meta$start_datetime)
          else if ("date" %in% names(meta)) as.character(meta$date) else ""
  machine <- if ("machine_name" %in% names(meta)) as.character(meta$machine_name)
             else if ("file_info" %in% names(meta)) basename(as.character(unlist(meta$file_info))) else ""
  region <- if ("region_id" %in% names(meta)) as.integer(meta$region_id) else 0L
  # a missing column is one value for every fly
  n <- nrow(meta)
  as.character(meta$id[order(rep_len(date, n), rep_len(machine, n), rep_len(region, n))])
}

#' Label of the value plotted, e.g. "Sleep per day (min)"
#' @noRd
summary_label <- function(var, period) {
  # the variables with their own summary in the bins (see BIN_OWN_SUMMARY): the mean of the bins of the fly
  name <- switch(var, asleep = "Sleep", duration = "Bout duration", p_wake = "P(Wake)", p_doze = "P(Doze)",
                 sum_distance = "Distance moved per bin (ROI widths)",
                 max_distance = "Largest step between frames in a bin (ROI widths)",
                 n_points = "Frames per bin", midline_crosses = "Midline crosses per bin", var)
  if (var == "asleep") {
    paste0(name, switch(period, total = "", per_day = " per day", L = " in the light phase, per day", D = " in the dark phase, per day"), " (min)")
  } else {
    paste0(name, if (var == "duration") " (min)", switch(period, total = "", per_day = "", L = ", light phase", D = ", dark phase"))
  }
}

#' Length of the bins of a binned dataset, from the start of each bin (seconds)
#' @noRd
bin_spacing <- function(t) {
  bin <- stats::median(diff(sort(unique(t))))
  if (!is.finite(bin) || bin <= 0) 60 else bin
}

#' Add the metadata to a table with one row per fly, and sort it (see sorted_flies)
#' @noRd
add_fly_metadata <- function(out, meta) {
  meta <- data.table::as.data.table(meta)
  meta <- meta[, !sapply(meta, is.list), with = FALSE]
  out <- meta[out, on = "id"]
  out[, id := factor(as.character(id), levels = intersect(sorted_flies(meta), as.character(id)))]
  out[order(id)]
}

#' Columns of the plot whose filters choose the times of the data (and so the days of data of each fly)
#'
#' The other filters (phase, values such as asleep, metadata) choose bins or flies but never shrink the days of data
#' that the sleep per day is divided by (see summarise_flies). interval (default / SD scoring) is a span of times.
#' @noRd
TIME_FILTER_COLUMNS <- c("t", "t (hours)", "day", "interval")

#' The filters of esquisse (code_filters) on the times of the data only (see TIME_FILTER_COLUMNS)
#' @return list of conditions (calls)
#' @noRd
time_conditions <- function(code) {
  out <- list()
  while (is.call(code) && identical(code[[1]], as.name("%>%"))) {
    condition <- code[[3]][[2]]
    vars <- all.vars(condition)
    if (length(vars) && all(vars %in% TIME_FILTER_COLUMNS)) out <- c(list(condition), out)
    code <- code[[2]]
  }
  out
}

#' Does a phase filter of the plot leave out every bin of this phase (e.g. Over = D with phase L only)?
#' @noRd
phase_filtered_out <- function(code, phase) {
  while (is.call(code) && identical(code[[1]], as.name("%>%"))) {
    condition <- code[[3]][[2]]
    if (identical(all.vars(condition), "phase")) {
      kept <- tryCatch(eval(condition, list(phase = phase), baseenv()), error = function(e) TRUE)
      if (!isTRUE(kept)) return(TRUE)
    }
    code <- code[[2]]
  }
  FALSE
}

#' Hours of data of each fly within the time and day filters of the plot, in total and in the light and dark phases
#'
#' The denominator of the sleep per day (see summarise_flies): the phase, value and metadata filters do not change it.
#' @param full binned data before the filters of the plot (one row per fly and bin, t in seconds since ZT0)
#' @param code filters of esquisse (code_filters)
#' @param var variable: the bins where it is missing are not data
#' @param bin length of the bins (seconds)
#' @param ids flies
#' @return data.table with id, hours, hours_L, hours_D
#' @noRd
span_hours <- function(full, code, var, bin, ids) {
  f <- data.table::as.data.table(full)
  f <- f[as.character(id) %in% ids & !is.na(get(var))]
  cols <- intersect(c("interval", "day"), names(f))
  f <- f[, c("id", "t", cols), with = FALSE]
  f[, id := as.character(id)]
  if (!"day" %in% cols) f[, day := as.integer(floor(t / 86400) + 1)]
  f[["t (hours)"]] <- f$t / 3600
  for (condition in time_conditions(code)) {
    if (!all(all.vars(condition) %in% names(f))) next
    f <- f[eval(condition, f, baseenv()) %in% TRUE]
  }
  f[, .(hours = .N * bin / 3600, hours_L = sum((t %% 86400) < 43200) * bin / 3600,
        hours_D = sum((t %% 86400) >= 43200) * bin / 3600), by = id]
}

#' Value of a variable for every fly over a period (for the duration of the bouts, see summarise_bouts)
#'
#' For the minutes of sleep, the numerator is the sleep in the bins kept by all the filters of the plot (times, days,
#' phases, values, metadata) and, in the selected phase; per day (or per light / dark phase), it is divided by the days
#' (or light / dark phases) of data of the fly within the time and day filters only: its hours of data there / 24 (or /
#' 12). Phase and value filters never shrink that denominator. A fly whose recording ends early has fewer hours. When
#' a phase filter leaves out the phase of Over (e.g. D with only L kept), the value is missing (NA), not 0.
#' @param data binned data (one row per fly and bin, t in seconds since ZT0), as filtered in the plot above
#' @param meta metadata of the flies, added to the result
#' @param var variable: for asleep, the minutes of sleep; otherwise the mean of the variable
#' @param period one of SUMMARY_PERIODS
#' @param full the binned data before the filters of the plot, for the denominator of the sleep per day; NULL: the
#' data of the plot (as before version 3.13.2)
#' @param code filters of the plot (code_filters), to apply its time and day filters to full
#' @return data.table with the metadata, value, hours (the hours of data the value is divided by, for the sleep per day;
#' otherwise the hours of the bins used) and hours_shown (the hours of the bins used). Its attribute empty_phase is TRUE
#' when a phase filter leaves out the phase of Over
#' @noRd
summarise_flies <- function(data, meta, var, period = "total", full = NULL, code = NULL) {
  # var can be a promise of a reactive with req(): evaluated here, its silent error reaches shiny as such (inside
  # data.table it became an error without message, logged at every load before 3.16.0)
  force(var)
  d <- data.table::as.data.table(data)
  d <- d[!is.na(get(var))]
  if (nrow(d) == 0) return(NULL)
  bin <- bin_spacing(d$t)
  ids <- unique(as.character(d$id))
  in_phase <- function(t) ((t %% 86400) < 43200) == (period == "L")
  per_day <- var == "asleep" && period != "total"
  empty_phase <- period %in% c("L", "D") && phase_filtered_out(code, period)
  if (period %in% c("L", "D")) d <- d[in_phase(t)]

  out <- d[, .(
    hours_shown = .N * bin / 3600,
    value = if (var == "asleep") sum(get(var)) * bin / 60
            else mean(get(var))
  ), by = .(id = as.character(id))]
  if (nrow(out) == 0) out <- data.table::data.table(id = character(0), hours_shown = numeric(0), value = numeric(0))

  if (per_day) {
    # minutes of sleep per day: divide by the (light / dark) days of data of each fly within the time and day filters
    span <- if (!is.null(full) && all(ids %in% as.character(full$id))) span_hours(full, code, var, bin, ids)
    if (is.null(span)) {
      span <- out[, .(id, hours = hours_shown)]
    } else {
      span <- span[, .(id, hours = switch(period, per_day = hours, L = hours_L, D = hours_D))]
      # flies with data in the span but no bin of the phase kept (e.g. a value filter): no sleep there
      out <- out[span[hours > 0, .(id)], on = "id"]
      out[is.na(hours_shown), `:=`(hours_shown = 0, value = 0)]
    }
    out <- span[out, on = "id"]
    out[, value := value / (hours / if (period == "per_day") 24 else 12)]
  } else {
    out[, hours := hours_shown]
  }
  if (empty_phase) {
    # every bin of that phase is filtered out: no value, rather than 0
    out <- data.table::data.table(id = ids, hours = NA_real_, hours_shown = 0, value = NA_real_)
  }
  data.table::setcolorder(out, c("id", "hours", "hours_shown", "value"))
  out <- add_fly_metadata(out, meta)
  data.table::setattr(out, "empty_phase", empty_phase)
  out
}

#' Minutes of sleep of every fly in each day, in its light and its dark phase
#'
#' It splits the total of the bar plot (summarise_flies with asleep and the period total): the sum over the days of a fly
#' is that total. As in it, the minutes of a bin are its fraction of time asleep times the length of the bin. The minutes of a bin
#' across ZT12 or ZT24 (e.g. bins of 25 min) are shared according to the windows asleep on each side.
#' @param data binned data (one row per fly and bin, t in seconds since ZT0), as filtered in the plot
#' @param scored scored data (one row per window)
#' @return data.table with id, day (1 for ZT 0-24, 2 for ZT 24-48..., as in add_day_phase), sleep_min_L (ZT 0-12 of that
#' day), sleep_min_D (ZT 12-24) and sleep_min, their sum. A phase without data is NA. data_min_L and data_min_D are the
#' minutes of the windows scored in each phase (720 if it is complete, 0 without data), in the bins of data. NULL if there is no data.
#' @noRd
sleep_by_day <- function(data, scored) {
  half <- 43200
  d <- data.table::as.data.table(data)
  if (!"asleep" %in% names(d)) return(NULL)
  d <- d[!is.na(asleep), .(id = as.character(id), t, asleep = as.numeric(asleep))]
  if (nrow(d) == 0) return(NULL)
  bin <- bin_spacing(d$t)
  d[, minutes := asleep * bin / 60]
  d[, across := floor(t / half) != ceiling((t + bin) / half) - 1]

  # the windows in the bins
  s <- data.table::as.data.table(scored)
  s <- s[, .(id = as.character(id), t, asleep = as.logical(asleep), interval = if ("interval" %in% names(s)) interval else "default")]
  s[, window := window_lengths(s)]
  s[, `:=`(time = t, t = floor(t / bin) * bin)]
  s <- s[unique(d[, .(id, t)]), on = c("id", "t"), nomatch = NULL][!is.na(asleep)]
  s <- s[, .(asleep = sum(asleep * window), data = sum(window)), by = .(id, t, half_day = floor(time / half))]
  data_min <- s[, .(data = sum(data) / 60), by = .(id, half_day)]

  # share of each half day in the bins across ZT12 or ZT24
  shares <- s[d[across == TRUE, .(id, t, minutes)], on = c("id", "t"), nomatch = NULL, allow.cartesian = TRUE]
  shares[, share := if (sum(asleep) > 0) asleep / sum(asleep) else 1 / .N, by = .(id, t)]
  out <- rbind(d[across == FALSE, .(id, half_day = floor(t / half), minutes)], shares[, .(id, half_day, minutes = minutes * share)])
  out <- out[, .(minutes = sum(minutes)), by = .(id, half_day)]
  out <- data_min[out, on = c("id", "half_day")]
  # as in add_day_phase
  out[, `:=`(day = as.integer(floor(half_day / 2) + 1), phase = ifelse(half_day %% 2 == 0, "L", "D"))]
  out <- out[, .(
    sleep_min_L = minutes[phase == "L"][1], sleep_min_D = minutes[phase == "D"][1], sleep_min = sum(minutes),
    data_min_L = sum(data[phase == "L"], na.rm = TRUE), data_min_D = sum(data[phase == "D"], na.rm = TRUE)
  ), by = .(id, day)]
  out[order(id, day)]
}

#' Minutes of sleep of every fly in each day, for the Sleep summary download
#' @param plot_rv dataset shown in the sleep plot (filtered binned data)
#' @param scored_rv the loaded dataset (scored, one row per window)
#' @return dataset, see sleep_by_day
#' @noRd
sleepByDayServer <- function(id, plot_rv, scored_rv) {
  moduleServer(
    id,
    function(input, output, session) {
      output_rv <- dataset_rv()
      observeEvent(plot_rv$data, {
        safely(context = "summarising the sleep of each day", {
          set_dataset(output_rv, sleep_by_day(plot_rv$data, req(scored_rv$data)), plot_rv$name)
        })
      })
      output_rv
    }
  )
}

#' Flies that pass the filters of a plot, whether or not they have data in it
#'
#' A fly without sleep bouts has no rows in the bout plot: only the filters on the metadata tell if it is left out.
#' @param meta metadata of the flies
#' @param code filters of esquisse (code_filters), e.g. data %>% filter(genotype %in% "wt") %>% filter(day >= 2); NULL if none
#' @return character, the ids
#' @noRd
flies_passing_filters <- function(meta, code = NULL) {
  m <- data.table::copy(data.table::as.data.table(meta))
  m <- coerce_columns(m[, !sapply(m, is.list), with = FALSE])
  keep <- rep(TRUE, nrow(m))
  while (is.call(code) && identical(code[[1]], as.name("%>%"))) {
    condition <- code[[3]][[2]]
    if (all(all.vars(condition) %in% names(m))) keep <- keep & eval(condition, m, baseenv()) %in% TRUE
    code <- code[[2]]
  }
  as.character(m$id[keep])
}

#' Duration of the sleep bouts of every fly over a period, in minutes
#'
#' The only place where they are computed: for the bar plot, the plot of the groups and the Sleep bouts summary download.
#' Every bout weighs the same, so they do not depend on the bins, and the three values come from the same bouts.
#' @param bouts the bouts shown, one row per bout (see bouts_shown): id, t (start of the bout) and duration, in seconds
#' @param meta metadata of the flies, added to the result
#' @param period one of SUMMARY_PERIODS. A bout belongs to the phase in which it starts
#' @return data.table with the metadata, n_bouts, value (the mean), longest_bout and shortest_bout. Flies without bouts have no row
#' @noRd
summarise_bouts <- function(bouts, meta, period = "total") {
  b <- data.table::as.data.table(bouts)[, .(id = as.character(id), t, duration)]
  if (period %in% c("L", "D")) b <- b[((t %% 86400) < 43200) == (period == "L")]
  add_fly_metadata(b[, .(
    n_bouts = .N, value = mean(duration) / 60,
    # not max and min, which warn if there are no bouts
    longest_bout = duration[which.max(duration)] / 60, shortest_bout = duration[which.min(duration)] / 60
  ), by = id], meta)
}

#' Table of the Sleep bouts summary download
#' @param summary see summarise_bouts
#' @param meta metadata of the flies
#' @param ids flies in the result: those without sleep bouts have empty values
#' @return data.table with id, mean, max and min
#' @noRd
bout_durations_by_fly <- function(summary, meta, ids) {
  s <- data.table::as.data.table(summary)[, .(id = as.character(id), mean = value, max = longest_bout, min = shortest_bout)]
  s[data.table::data.table(id = intersect(sorted_flies(meta), union(ids, s$id))), on = "id"]
}

#' Mean, maximum and minimum duration of the sleep bouts, for the Sleep bouts summary download
#' @param summary_rv values of the bar plot of the Bout analysis tab (flySummaryServer)
#' @param plot_rv dataset shown in the bout plot, with its filters
#' @param meta_rv the loaded dataset, for the metadata
#' @return dataset, see bout_durations_by_fly
#' @noRd
boutDurationsServer <- function(id, summary_rv, plot_rv, meta_rv) {
  moduleServer(
    id,
    function(input, output, session) {
      output_rv <- dataset_rv()
      observeEvent(c(summary_rv$time, plot_rv$time), {
        req(summary_rv$data, meta_rv$data)
        safely(context = "summarising the sleep bouts", {
          meta <- behavr::meta(meta_rv$data)
          set_dataset(output_rv, bout_durations_by_fly(summary_rv$data, meta, flies_passing_filters(meta, plot_rv$code_filters)), summary_rv$name)
        })
      })
      output_rv
    }
  )
}

#' @param note text added below the bar plot
#' @noRd
flySummaryUI <- function(id, note = NULL) {
  ns <- NS(id)
  tagList(shinydashboard::box(
    width = NULL, title = "One value per fly",
    fluidRow(
      column(3, uiOutput(ns("var_ui"))),
      column(4, selectInput(ns("period"), "Over", choices = SUMMARY_PERIODS, width = "100%")),
      column(3, uiOutput(ns("fill_ui")))
    ),
    plotOutput(ns("plot"), height = "400px"),
    plot_data_link(ns("plot"), ns("plot_data")),
    window_output(ns("window")),
    helpText("Computed on the data shown in the plot above (with its filters). Flies are sorted by date, machine and ROI: hover a bar to see which fly it is (it is outlined in the other plots of the tab too).", note)
  ),
  shinydashboard::box(
    width = NULL, title = "Groups",
    fluidRow(column(4, uiOutput(ns("group_ui")))),
    plotOutput(ns("groups"), height = "450px"),
    plot_data_link(ns("groups"), ns("groups_data")),
    plot_data_link(ns("groups"), ns("groups_summary"), "Download group summary (CSV)"),
    window_output(ns("groups_window")),
    helpText("One point per fly: the variable on the Y axis of the first plot, over the period chosen above, grouped by the variable on the X axis. Hover a point to see which fly it is.")
  ))
}

#' @param plot_rv dataset shown in the plot above (filtered binned data)
#' @param meta_rv the loaded dataset, for the metadata
#' @param vars variables offered; the first one is selected
#' @param plot_y reactive, the variable on the Y axis of the plot above (for the group plot)
#' @param bouts_rv the bouts shown in the plot, one row per bout (boutsShownServer), for the variable duration
#' @param tab name of the tab: a fly hovered is outlined in all its plots of one value per fly (see fly_hover.R)
#' @param full_rv the binned data before the filters of the plot (the data of the plot), for the days of data that the
#' sleep per day is divided by (see summarise_flies); NULL: the data shown
#' @return dataset with the per-fly values
#' @noRd
flySummaryServer <- function(id, plot_rv, meta_rv, vars, plot_y = reactive(NULL), bouts_rv = NULL, tab = id, full_rv = NULL) {
  moduleServer(
    id,
    function(input, output, session) {

      output_rv <- dataset_rv()

      output$var_ui <- renderUI({
        available <- intersect(vars, names(req(plot_rv$data)))
        selectInput(session$ns("var"), "Variable", choices = available, selected = available[1], width = "100%")
      })

      output$fill_ui <- renderUI({
        meta <- behavr::meta(req(meta_rv$data))
        choices <- setdiff(names(meta)[!sapply(meta, is.list)], c("id", "file_info"))
        selectInput(session$ns("fill"), "Colour by", choices = c("(none)" = "", choices),
                    selected = intersect(c("genotype", "condition", "treatment"), choices)[1], width = "100%")
      })

      uses_bouts <- function(var) !is.null(bouts_rv) && var == "duration"
      # both plots and the downloads take their values from here
      fly_values <- function(var) {
        meta <- behavr::meta(meta_rv$data)
        if (uses_bouts(var)) summarise_bouts(req(bouts_rv$data), meta, input$period)
        else summarise_flies(plot_rv$data, meta, var, input$period, full = if (!is.null(full_rv)) full_rv$data,
                             code = plot_rv$code_filters)
      }
      summary <- reactive({
        req(plot_rv$data, meta_rv$data, input$var, input$period)
        safely(context = "summarising the flies", fly_values(input$var))
      })

      observeEvent(summary(), {
        s <- data.table::copy(summary())
        data.table::setattr(s, "value_label", summary_label(input$var, input$period))
        set_dataset(output_rv, s, plot_rv$name)
      })

      output$plot <- renderPlot({
        s <- req(summary())
        fill <- if (isTruthy(input$fill) && input$fill %in% names(s)) input$fill else NULL
        gg <- ggplot2::ggplot(s, ggplot2::aes(x = id, y = value)) +
          (if (is.null(fill)) ggplot2::geom_col(fill = "#3c8dbc", width = 0.85)
           else ggplot2::geom_col(ggplot2::aes(fill = factor(.data[[fill]])), width = 0.85)) +
          ggplot2::labs(x = sprintf("Flies (%d), sorted by date, machine and ROI", nrow(s)),
                        y = summary_label(input$var, input$period), fill = fill) +
          ggprism::theme_prism(base_size = 16) +
          ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank(),
                         panel.grid.major.x = ggplot2::element_blank())
        send_fly_layout(session, "plot", tab, "bar", fly_bars(s),
                        fly_tips(s, summary_label(input$var, input$period), fill, extra = extra_tip))
        gg
      })

      # more about each fly in the tooltips: the data or the bouts behind its value
      extra_tip <- function(fly) {
        if ("n_bouts" %in% names(fly)) list(c("Sleep bouts", as.character(fly$n_bouts)))
        else if ("hours" %in% names(fly)) {
          shown <- if ("hours_shown" %in% names(fly) && !isTRUE(all.equal(fly$hours_shown, fly$hours))) {
            list(c("Hours in the bins shown", format(round(fly$hours_shown, 1))))
          }
          c(list(c("Hours of data", if (is.na(fly$hours)) "NA" else format(round(fly$hours, 1)))), shown)
        }
      }

      # which data the values come from (see fly_hover.R)
      window_text <- function(var, s) {
        code <- plot_rv$code_filters
        sd_nights <- sd_nights_kept(meta_rv$data)
        if (uses_bouts(var)) window_bouts_text(req(bouts_rv$data), input$period, s, code, sd_nights)
        else window_flies_text(plot_rv$data, var, input$period, s, code, sd_nights)
      }
      output$window <- renderText({
        s <- req(summary())
        safely(context = "describing the data of the values", window_text(input$var, s))
      })
      output$groups_window <- renderText({
        s <- req(group_values())
        safely(context = "describing the data of the values", window_text(group_var(), s))
      })

      meta_columns <- reactive({
        meta <- behavr::meta(req(meta_rv$data))
        setdiff(names(meta)[!sapply(meta, is.list)], c("id", "file_info"))
      })

      output$group_ui <- renderUI({
        choices <- meta_columns()
        selectInput(session$ns("group"), "X axis", choices = choices,
                    selected = intersect(c("genotype", "condition", "treatment", "sex"), choices)[1], width = "100%")
      })

      # per-fly values of the variable plotted in the first panel
      group_var <- reactive({
        y <- plot_y()
        if (is.null(y) || !y %in% names(req(plot_rv$data)) || !is.numeric(plot_rv$data[[y]])) y <- req(input$var)
        y
      })
      group_values <- reactive({
        req(plot_rv$data, meta_rv$data, input$period)
        safely(context = "summarising the flies", fly_values(group_var()))
      })

      output$groups <- renderPlot({
        s <- req(group_values())
        x <- req(input$group)
        req(x %in% names(s))
        label <- summary_label(group_var(), input$period)
        gg <- group_boxplot(s, x, label)
        send_fly_layout(session, "groups", tab, "point", fly_points(gg, s, x), fly_tips(s, label, x, extra = extra_tip))
        gg
      })

      # right-click > Download data (CSV), see plot_data
      output$plot_data <- downloadHandler(
        filename = function() plot_data_filename(paste0(tab, "-per-fly"), input$var),
        content = function(file) {
          s <- req(summary())
          fill <- if (isTruthy(input$fill) && input$fill %in% names(s)) input$fill else NULL
          data.table::fwrite(fly_values_shown(s, input$var, NA, fill, summary_label(input$var, input$period),
                                              plot_rv$code_filters), file)
        }
      )
      # the link is hidden: its href must be set anyway
      outputOptions(output, "plot_data", suspendWhenHidden = FALSE)
      output$groups_data <- downloadHandler(
        filename = function() plot_data_filename(paste0(tab, "-groups"), group_var()),
        content = function(file) {
          s <- req(group_values())
          data.table::fwrite(fly_values_shown(s, group_var(), req(input$group), NULL,
                                              summary_label(group_var(), input$period), plot_rv$code_filters), file)
        }
      )
      # the link is hidden: its href must be set anyway
      outputOptions(output, "groups_data", suspendWhenHidden = FALSE)
      output$groups_summary <- downloadHandler(
        filename = function() plot_data_filename(paste0(tab, "-group-summary"), group_var()),
        content = function(file) {
          s <- req(group_values())
          data.table::fwrite(group_summary_shown(s, group_var(), req(input$group), summary_label(group_var(), input$period)), file)
        }
      )
      outputOptions(output, "groups_summary", suspendWhenHidden = FALSE)

      output_rv
    }
  )
}
