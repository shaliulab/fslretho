#' Right-click a plot to download its data (since 3.16.0)
#'
#' A plot with a download of its data has a hidden link next to it (plot_data_link) whose data-plot attribute is the id of
#' the plot. my_javascript.js opens a small menu "Download data (CSV)" on a right-click of that plot, which clicks the
#' link; shift + right-click (or right-click on the menu itself) gives the menu of the browser. The file has what the
#' plot shows, one row per point or group (see esquisse_shown_data and fly_values_shown).
#' @name plot_data
#' @noRd
NULL

#' The hidden download link of a plot (see plot_data)
#' @param plot_id full id of the plot output (with its namespace)
#' @param link_id full id of the download output
#' @noRd
plot_data_link <- function(plot_id, link_id) {
  tags$a(id = link_id, class = "shiny-download-link fsl-plot-data-link", href = "", target = "_blank", download = NA,
         `data-plot` = plot_id, `aria-hidden` = "true", tabindex = "-1", style = "display: none;")
}

#' File name of the data of a plot: the plot, the variable and the date, e.g. sleep-analysis_asleep_2026-12-11.csv
#' @noRd
plot_data_filename <- function(plot, y = NULL) {
  parts <- c(plot, if (!is.null(y) && length(y) == 1 && nzchar(y)) y, format(Sys.Date(), "%Y-%m-%d"))
  paste0(paste(gsub("[^A-Za-z0-9_.-]+", "-", parts), collapse = "_"), ".csv")
}

#' Columns of the data used by the filters of esquisse (code_filters)
#' @noRd
filter_columns <- function(code, data) {
  if (is.null(code) || !is.language(code)) return(character(0))
  setdiff(intersect(all.vars(code), names(data)), "data")
}

#' Values of a column in a group: the value, or the values kept (sorted, separated by ";") if there are several
#' @noRd
kept_values <- function(x) {
  v <- sort(unique(as.character(x[!is.na(x)])))
  if (length(v) == 0) NA_character_ else paste(v, collapse = ";")
}

#' What an esquisse plot (the first plot of the Sleep or Bout tab) shows, one row per point or group
#'
#' With t on the X axis (pop_etho, line...), the values of the flies are averaged in each bin, as the plot does: one row
#' per group (the metadata columns used as colour, fill, group, facet...) and bin, with t in hours (as plotted) and
#' in seconds, the mean of the Y variable (in the unit plotted, see y_axis), its sd, sem and the number of flies. Otherwise
#' (e.g. a boxplot by genotype) one row per row of the data plotted, with the columns used. The columns of the active
#' filters are added (their values kept, in each group).
#' @param data the data plotted (filtered by esquisse)
#' @param target the variables of the plot (dragvars of esquisse: xvar, yvar, fill...)
#' @param y_axis NULL or the rescaling of Y (list(var, factor, divisor, label), see sleep_y_axis)
#' @param code the filters (code_filters of esquisse)
#' @return data.table
#' @noRd
esquisse_shown_data <- function(data, target, y_axis = NULL, code = NULL) {
  d <- data.table::as.data.table(data)
  x <- as.character(unlist(target$xvar))[1]
  y <- as.character(unlist(target$yvar))[1]
  groups <- plot_groups(target, d)
  filters <- setdiff(filter_columns(code, d), c(groups, x, y))
  scale <- 1
  unit <- NA_character_
  if (!is.null(y_axis) && identical(y_axis$var, y)) {
    if (is.numeric(y_axis$factor)) scale <- scale * y_axis$factor
    if (is.numeric(y_axis$divisor)) scale <- scale / y_axis$divisor
    unit <- y_axis$label %||% NA_character_
  }
  if (!is.na(x) && x == "t" && !is.na(y) && y %in% names(d) && (is.numeric(d[[y]]) || is.logical(d[[y]]))) {
    d[, fsl_y := as.numeric(get(y)) * scale]
    out <- d[, c(
      list(n_flies = data.table::uniqueN(id[!is.na(fsl_y)]),
           mean = if (any(!is.na(fsl_y))) mean(fsl_y, na.rm = TRUE) else NA_real_,
           sd = if (sum(!is.na(fsl_y)) > 1) stats::sd(fsl_y, na.rm = TRUE) else NA_real_),
      lapply(stats::setNames(filters, filters), function(col) kept_values(get(col)))
    ), by = c(groups, "t")]
    out[, sem := sd / sqrt(n_flies)]
    out[, `:=`(t_seconds = t, t = t / 3600, t_unit = "hours")]
    data.table::setnames(out, c("mean", "sd", "sem"), paste0(y, c("_mean", "_sd", "_sem")))
    out[, y_unit := unit]
    first <- c(groups, "t", "t_unit", "t_seconds", paste0(y, c("_mean", "_sd", "_sem")), "n_flies", "y_unit")
    data.table::setcolorder(out, c(first, setdiff(names(out), first)))
    data.table::setorderv(out, c(groups, "t"))
    if (all(is.na(out$y_unit))) out[, y_unit := NULL]
    return(out[])
  }
  cols <- unique(c("id", groups, stats::na.omit(c(x, y)), filters))
  out <- d[, intersect(cols, names(d)), with = FALSE]
  if ("t" %in% names(out)) out[, `:=`(t_seconds = t, t = t / 3600, t_unit = "hours")]
  if (!is.na(y) && y %in% names(out) && scale != 1 && is.numeric(out[[y]])) data.table::set(out, j = y, value = out[[y]] * scale)
  out[]
}

#' What a plot with one value per fly shows (One value per fly, Groups, Sleep latency): one row per fly with the metadata
#' columns used (X axis, colours, filters), the value (named after the variable), its label (with the unit and period)
#' and the data behind it (hours, bouts or nights); with groups on the X axis, the n, mean, sd and sem of the group
#' @param s the values (see summarise_flies, summarise_bouts, sleep_latency), one row per fly, column value
#' @param value_name name of the value column in the file
#' @param group column on the X axis, NULL: one group of all flies; NA: no groups (the bar plot)
#' @param fill column of the colours, or NULL
#' @param label label of the value (Y axis)
#' @param code the filters of the plot above (code_filters), for their columns
#' @noRd
fly_values_shown <- function(s, value_name, group = NA, fill = NULL, label = NULL, code = NULL) {
  d <- data.table::as.data.table(s)
  grouped <- is.null(group) || !is.na(group)
  if (grouped && is.null(group)) {
    d[, all_flies := sprintf("All flies (%d)", sum(!is.na(value)))]
    group <- "all_flies"
  }
  if (!grouped) group <- NULL
  if (grouped) d <- d[!is.na(value)]
  filters <- filter_columns(code, d)
  keep <- unique(c("id", group, fill, filters, "value", intersect(c("hours", "hours_shown", "n_bouts", "nights"), names(d))))
  out <- d[, intersect(keep, names(d)), with = FALSE]
  out[, id := as.character(id)]
  if (!is.null(label)) out[, value_label := label]
  if (grouped && group %in% names(out)) {
    out[, `:=`(group_n = sum(!is.na(value)), group_mean = mean(value, na.rm = TRUE),
               group_sd = if (sum(!is.na(value)) > 1) stats::sd(value, na.rm = TRUE) else NA_real_), by = group]
    out[, group_sem := group_sd / sqrt(group_n)]
    data.table::setorderv(out, group)
  }
  data.table::setnames(out, "value", value_name)
  out[]
}
