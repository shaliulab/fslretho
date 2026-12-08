#' Columns of the plots that are categories: identifiers, and the day (whole numbers: day 1 is ZT 0-24, see
#' add_day_phase), so that their filter is a list of the values present (e.g. days 1, 2 and 4) and not a slider
#' @noRd
CATEGORY_COLUMNS <- c("region_id", "datetime", "fly_count", "day")

#' Treat identifiers and the day as categories in the plots
#'
#' The levels are the values in increasing order (numeric for numbers, e.g. day 0, 1, 2, ..., 10), and missing values
#' stay missing.
#' @noRd
coerce_columns <- function(data) {
  for (col in intersect(CATEGORY_COLUMNS, names(data))) {
    x <- data[[col]]
    if (!is.factor(x)) data.table::set(data, j = col, value = factor(x, levels = sort(unique(x[!is.na(x)]))))
  }
  # esquisse's filters cannot handle Inf (e.g. max_velocity when two frames share a timestamp)
  for (col in names(data)[sapply(data, is.double)]) {
    bad <- which(is.infinite(data[[col]]))
    if (length(bad) > 0) data.table::set(data, i = bad, j = col, value = NA_real_)
  }
  data
}

#' Plot a dataset with esquisse
#' @param ... passed to esquisse::esquisse_server (e.g. the default plot)
#' @return dataset with the data as filtered in esquisse
#' @noRd
esquisseModuleServer <- function(id, input_rv, ...) {
  moduleServer(
    id,
    function(input, output, session) {

      esquisse_rv <- dataset_rv()

      observeEvent(input_rv$time, {
        data <- req(input_rv$data)
        if (inherits(data, "behavr")) data <- behavr::rejoin(data)
        set_dataset(esquisse_rv, coerce_columns(data.table::as.data.table(data)), input_rv$name)
      })

      output_rv <- esquisse::esquisse_server(
        "esquisse",
        default_aes = c("fill", "color", "size", "group", "facet", "facet_row", "facet_col", "linetype"),
        data_rv = esquisse_rv,
        data_modal = FALSE,
        ...
      )

      observeEvent(output_rv$time, {
        output_rv$name <- input_rv$name
      }, ignoreInit = TRUE)

      output_rv
    }
  )
}

esquisseModuleUI <- function(id) {
  ns <- NS(id)
  esquisse::esquisse_ui(
    ns("esquisse"),
    header = FALSE,
    container = esquisse::esquisseContainer(fixed = FALSE, height = "700px"),
    controls = c("labs", "parameters", "appearance", "filters", "code"),
    insert_code = FALSE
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
