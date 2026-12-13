#' Columns of the plots that are categories: identifiers, and the day (whole numbers: day 1 is ZT 0-24, see
#' add_day_phase), so that their filter is a list of the values present (e.g. days 1, 2 and 4) and not a slider
#' @noRd
CATEGORY_COLUMNS <- c("region_id", "datetime", "fly_count", "day")

#' Other columns of whole numbers, also filtered with a list of the values present (since 3.14.0): the minutes used for
#' P(Wake) and P(Doze) in each bin (see transition_probabilities) and the SD alignment of each fly (see
#' align_sd_nights). The columns of the metadata with whole numbers only (e.g. reference_hour) are listed too. Unlike
#' CATEGORY_COLUMNS, they are numbers again in the data that leaves the plot (see restore_columns), so the summaries
#' and the downloads use them as before.
#' @noRd
WHOLE_NUMBER_COLUMNS <- c("n_inactive", "n_active", "sd_shift_days", "sd_nights_kept")

#' Counts plotted as numbers (since 3.15.0): never a list, as a list would make them categories in the plot (a boxplot
#' of t by midline_crosses). They are doubles in the plot, so that datamods gives them a slider in steps of 1, and
#' integers again in the data that leaves the plot (see restore_columns).
#' @noRd
COUNT_COLUMNS <- c("n_points", "midline_crosses")

#' Most values a list filter can have: datamods leaves out the filter of a category with 50 values or more (its
#' drop_id(), for identifiers). A column of whole numbers with more values (e.g. n_inactive with bins of 50 min or more)
#' keeps a slider, in steps of 1 (see coerce_columns).
#' @noRd
LIST_MAX_VALUES <- 49

#' The columns to filter with a list because they hold whole numbers only (see WHOLE_NUMBER_COLUMNS)
#'
#' A column with any decimal value (e.g. start_sd and end_sd, in seconds with decimals) keeps its slider.
#' @param data data.table
#' @param meta_columns names of the columns of the metadata
#' @return named character: the type of each column ("integer" or "double"), named by column
#' @noRd
whole_number_types <- function(data, meta_columns = character(0)) {
  cols <- setdiff(intersect(c(WHOLE_NUMBER_COLUMNS, COUNT_COLUMNS, meta_columns), names(data)), c(CATEGORY_COLUMNS, "id", "t"))
  whole <- vapply(cols, function(col) {
    x <- data[[col]]
    if (!class(x)[1] %in% c("integer", "numeric")) return(FALSE)
    x <- x[!is.na(x)]
    length(x) > 0 && all(is.finite(x)) && all(x == round(x))
  }, logical(1))
  cols <- cols[whole]
  vapply(cols, function(col) typeof(data[[col]]), character(1))
}

#' Treat identifiers and the day as categories in the plots
#'
#' The levels are the values in increasing order (numeric for numbers, e.g. day 0, 1, 2, ..., 10), and missing values
#' stay missing.
#' @param whole columns of whole numbers to treat as categories too (see whole_number_types), if they have up to
#' LIST_MAX_VALUES values. With more, they stay numbers, as doubles: datamods gives them a slider in steps of 1 (an
#' integer column gets decimal steps, as its hasDecimals() takes every integer for a decimal number).
#' @noRd
coerce_columns <- function(data, whole = character(0)) {
  for (col in intersect(c(CATEGORY_COLUMNS, whole), names(data))) {
    x <- data[[col]]
    if (is.factor(x)) next
    if (col %in% COUNT_COLUMNS) {
      if (is.integer(x)) data.table::set(data, j = col, value = as.double(x))
      next
    }
    levels <- sort(unique(x[!is.na(x)]))
    if (col %in% CATEGORY_COLUMNS || length(levels) <= LIST_MAX_VALUES) {
      data.table::set(data, j = col, value = factor(x, levels = levels))
    } else if (is.integer(x)) {
      data.table::set(data, j = col, value = as.double(x))
    }
  }
  # esquisse's filters cannot handle Inf (e.g. max_velocity when two frames share a timestamp)
  for (col in names(data)[sapply(data, is.double)]) {
    bad <- which(is.infinite(data[[col]]))
    if (length(bad) > 0) data.table::set(data, i = bad, j = col, value = NA_real_)
  }
  data
}

#' The columns of whole numbers made categories for the plots (see coerce_columns), numbers again
#'
#' The levels were made with as.character(), which gives back the same numbers.
#' @param types the type of each column, named by column (see whole_number_types)
#' @noRd
restore_columns <- function(data, types) {
  if (is.null(data) || length(types) == 0) return(data)
  cols <- names(types)[names(types) %in% names(data)]
  changed <- vapply(cols, function(col) is.factor(data[[col]]) || typeof(data[[col]]) != types[[col]], logical(1))
  cols <- cols[changed]
  if (length(cols) == 0) return(data)
  data <- data.table::copy(data.table::as.data.table(data))
  for (col in cols) {
    x <- data[[col]]
    value <- if (is.factor(x)) as.numeric(levels(x))[as.integer(x)] else as.numeric(x)
    data.table::set(data, j = col, value = if (types[[col]] == "integer") as.integer(value) else value)
  }
  data
}

#' Plot a dataset with esquisse
#' @param ... passed to esquisse::esquisse_server (e.g. the default plot, y_rescale)
#' @param data_name start of the name of the file with the data of the plot (right-click, see plot_data)
#' @return dataset with the data as filtered in esquisse
#' @noRd
esquisseModuleServer <- function(id, input_rv, ..., data_name = id) {
  moduleServer(
    id,
    function(input, output, session) {

      esquisse_rv <- dataset_rv()
      # columns of whole numbers listed in the filters (see whole_number_types)
      whole <- reactiveVal(character(0))

      observeEvent(input_rv$time, {
        data <- req(input_rv$data)
        meta_columns <- character(0)
        if (inherits(data, "behavr")) {
          meta_columns <- names(behavr::meta(data))
          data <- behavr::rejoin(data)
        }
        data <- data.table::as.data.table(data)
        types <- whole_number_types(data, meta_columns)
        whole(types)
        set_dataset(esquisse_rv, coerce_columns(data, names(types)), input_rv$name)
      })

      output_rv <- esquisse::esquisse_server(
        "esquisse",
        default_aes = c("fill", "color", "size", "group", "facet", "facet_row", "facet_col", "linetype"),
        data_rv = esquisse_rv,
        data_modal = FALSE,
        ...
      )

      # what the plot shows, with the columns of whole numbers as numbers again (see restore_columns): the summaries,
      # the period analysis and the downloads get the same data as before 3.14.0
      result <- dataset_rv()
      observeEvent(output_rv$data, {
        result$data <- restore_columns(output_rv$data, whole())
        result$code_filters <- output_rv$code_filters
      }, priority = 10)
      observeEvent(output_rv$time, {
        output_rv$name <- input_rv$name
        result$name <- input_rv$name
        result$code_filters <- output_rv$code_filters
        result$time <- output_rv$time
      }, ignoreInit = TRUE, priority = 10)

      # right-click > Download data (CSV): what the plot shows (see esquisse_shown_data)
      y_rescale <- list(...)$y_rescale
      z_aes <- list(...)$z_aes
      shown_data <- function() {
        data <- req(output_rv$data)
        target <- req(input[["esquisse-dragvars"]]$target)
        y_axis <- NULL
        if (is.function(y_rescale)) {
          y_axis <- tryCatch(if (length(formals(y_rescale)) > 0) y_rescale(data) else y_rescale(), error = function(e) NULL)
        }
        esquisse_shown_data(data, target, y_axis, output_rv$code_filters, z = z_aes)
      }
      output$plot_data <- downloadHandler(
        filename = function() plot_data_filename(data_name, input[["esquisse-dragvars"]]$target$yvar[1]),
        content = function(file) data.table::fwrite(shown_data(), file)
      )
      # the link is hidden: its href must be set anyway
      outputOptions(output, "plot_data", suspendWhenHidden = FALSE)

      result
    }
  )
}

esquisseModuleUI <- function(id) {
  ns <- NS(id)
  tagList(
    esquisse::esquisse_ui(
      ns("esquisse"),
      header = FALSE,
      container = esquisse::esquisseContainer(fixed = FALSE, height = "700px"),
      controls = c("labs", "parameters", "appearance", "filters", "code"),
      insert_code = FALSE
    ),
    plot_data_link(ns("esquisse-plooooooot-plot"), ns("plot_data"))
  )
}

#' Is the data of esquisse (filtered) made from this behavr dataset?
#'
#' When a dataset replaces another (a session, a metadata file, the library, a reload), the new data arrives here before
#' esquisse has filtered it: its data is still that of the previous dataset, with other flies and columns.
#' @noRd
filtered_from <- function(b, dt) {
  meta <- behavr::meta(b)
  all(names(meta) %in% names(dt)) && all(unique(as.character(dt$id)) %in% as.character(meta$id))
}

#' Apply the filters made in esquisse to the original (behavr) dataset
#'
#' Until esquisse has the new dataset, the new dataset is passed on without filters; once esquisse has filtered it (the
#' filters that still apply to its columns are kept by esquisse), the filtered dataset replaces it.
#' @noRd
esquisseReplayServer <- function(id, data_rv, esquisse_rv) {
  moduleServer(
    id,
    function(input, output, session) {
      output_rv <- dataset_rv()
      observeEvent(c(data_rv$time, esquisse_rv$time), {
        req(data_rv$data, esquisse_rv$data)
        safely(context = "applying the plot filters", {
          b <- data_rv$data
          dt <- esquisse_rv$data
          set_dataset(output_rv, if (filtered_from(b, dt)) behavr::unjoin(b, dt) else b, data_rv$name)
        })
      }, ignoreInit = TRUE)
      output_rv
    }
  )
}
