#' Metadata library: the metadata sheets kept on the server, one .csv per sheet
#'
#' The sheets (e.g. the tabs of a Google Sheets workbook, downloaded regularly as
#' "<workbook> - <tab>.csv") are combined into one table with one row per fly, which users filter
#' (e.g. every fly of a genotype) to make the metadata of the flies they want to load.
#' Sheets share most of their columns; a column missing from a sheet is empty for its flies.
#'
#' Only signed-in users listed in the configuration (metadata_library$users; "*" for every signed-in
#' user) see the library.
#'
#' A selection (query) is a list with
#' * sheets: the file names of the sheets used
#' * filters: named list, column -> values kept (EMPTY_VALUE for empty cells)
#' * dates: the first and last date (YYYY-MM-DD) of the recordings kept, or NULL for all
#' * name: name given by the user, if saved
#' @noRd
NULL

#' How empty cells are shown and selected in the filters
#' @noRd
EMPTY_VALUE <- "(empty)"
#' Columns offered first as filters
#' @noRd
#' First day of the week in the date pickers (dateInput, dateRangeInput): 1 is Monday (0 would be Sunday)
#' @noRd
WEEK_START <- 1

SUGGESTED_FILTERS <- c("genotype", "sex", "experimenter", "user", "incubator", "light_cycle", "condition", "batch")
#' Columns shown in the preview of the flies selected, besides the columns filtered
#' @noRd
PREVIEW_COLUMNS <- c("sheet", "machine_name", "date", "region_id", "reference_hour", "genotype", "sex")
PREVIEW_ROWS <- 200
#' Days before the last one of the library in the dates shown by default
#' @noRd
DEFAULT_DAYS_BEFORE <- 2

library_conf <- function() {
  conf <- fslretho_conf()$metadata_library
  list(path = conf$path %||% "", users = as.character(unlist(conf$users)))
}

#' Can this user (NULL if not signed in) use the metadata library?
#' @noRd
library_access <- function(user, conf = library_conf()) {
  !is.null(user) && nzchar(conf$path) && dir.exists(conf$path) &&
    (user %in% conf$users || "*" %in% conf$users)
}

#' The sheets of the library
#' @return data.table with file (name), path, workbook, tab, mtime and default (the newest file of each tab,
#' e.g. "metadata4 - DD.csv" rather than an older "metadata3 - DD.csv")
#' @noRd
library_sheets <- function(path) {
  files <- list.files(path, pattern = "\\.csv$", ignore.case = TRUE, full.names = TRUE)
  if (length(files) == 0) {
    return(data.table::data.table(file = character(), path = character(), workbook = character(), tab = character(),
                                  mtime = as.POSIXct(character()), default = logical()))
  }
  name <- tools::file_path_sans_ext(basename(files))
  split <- grepl(" - ", name, fixed = TRUE)
  sheets <- data.table::data.table(
    file = basename(files), path = files,
    workbook = ifelse(split, sub(" - .*$", "", name), ""),
    tab = ifelse(split, sub("^.*? - ", "", name), name),
    mtime = file.mtime(files)
  )
  data.table::setorderv(sheets, c("tab", "mtime"), c(1, -1))
  sheets[, default := !duplicated(tab)]
  sheets[]
}

#' Label of each sheet in the column "sheet" of the library: the tab, or the file name if two files have that tab
#' @noRd
sheet_labels <- function(files) {
  name <- tools::file_path_sans_ext(files)
  tab <- ifelse(grepl(" - ", name, fixed = TRUE), sub("^.*? - ", "", name), name)
  ifelse(tab %in% tab[duplicated(tab)], name, tab)
}

#' Read each sheet of the library
#' @return list with the table of each file, or the error (character) if it cannot be read
#' @noRd
read_sheets <- function(files) {
  lapply(files, function(path) tryCatch(read_metadata(path), error = function(e) conditionMessage(e)))
}

#' Time zone of the lab (KU Leuven): "today" is the date there, whatever the clock of the server
#' @noRd
LAB_TIME_ZONE <- "Europe/Brussels"

#' Today's date in the lab (YYYY-MM-DD)
#' @param now the time (POSIXct, any time zone)
#' @noRd
lab_today <- function(now = Sys.time()) format(now, "%Y-%m-%d", tz = LAB_TIME_ZONE)

#' Dates of the recordings of a library
#' @param flies flies of all its sheets (see read_library: their dates are readable)
#' @param today today's date in the lab (see lab_today)
#' @return list with range (first and last date of the flies), default (the dates shown until the user chooses
#' others: the last day and the two days before it) and last (the latest date that can be chosen: today, or the last
#' day of the flies if it is later, e.g. a date in the future by mistake). All are NULL if there are no flies
#' @noRd
library_dates <- function(flies, today = lab_today()) {
  if (nrow(flies) == 0) return(list(range = NULL, default = NULL, last = NULL))
  range <- range(trimws(flies$date))
  list(range = range, default = c(as.character(as.Date(range[2]) - DEFAULT_DAYS_BEFORE), range[2]),
       last = max(range[2], today))
}

#' Read the sheets of the library into one table of flies with an ethoscope recording
#'
#' Rows without a recording (machine_name empty or NONE, or a date not in YYYY-MM-DD format) are left out.
#' The rows of a fly found in several sheets or rows (same machine_name, date and region_id) are all kept: the Load tab
#' links them and keeps the one whose recording started latest (see resolve_duplicates).
#' @param files paths of the sheets
#' @param tables their content, if already read (see read_sheets)
#' @return list with flies (data.table of character columns, with the column sheet), and the number of rows
#' left out (no_recording), the number of rows of flies described by several rows (duplicated: they are all kept, the
#' Load tab decides which one is linked, see resolve_duplicates; not counting the rows of a fly in several flyhostel
#' experiments, see merge_flyhostel), and unreadable (named character, file -> error)
#' @noRd
read_library <- function(files, tables = read_sheets(files)) {
  labels <- sheet_labels(basename(files))
  failed <- vapply(tables, is.character, logical(1))
  unreadable <- stats::setNames(as.character(unlist(tables[failed])), basename(files)[failed])
  flies <- data.table::rbindlist(lapply(which(!failed), function(i) {
    data.table::copy(tables[[i]])[, sheet := labels[i]]
  }), use.names = TRUE, fill = TRUE)
  result <- list(flies = flies, no_recording = 0L, duplicated = 0L, unreadable = unreadable)
  if (nrow(flies) == 0 || !all(c("machine_name", "date") %in% names(flies))) {
    result$no_recording <- nrow(flies)
    result$flies <- flies[0]
    return(result)
  }
  data.table::setcolorder(flies, "sheet")
  machine <- trimws(flies$machine_name)
  recorded <- !is.na(machine) & nzchar(machine) & toupper(machine) != "NONE" & is_iso_date(trimws(flies$date))
  result$no_recording <- sum(!recorded)
  flies <- flies[recorded]
  # rows of the same fly (same ethoscope, date and ROI) in several sheets or rows are all kept here: which one is
  # linked (the one whose recording started latest, or none if that cannot be decided) is decided by linking them,
  # in the Load tab (3.17.4; before, the first sheet won here)
  same <- colliding_rows(flies)
  same[unlist(flyhostel_groups(flies))] <- FALSE
  result$duplicated <- sum(same)
  result$flies <- flies
  result
}

#' Values of a column as shown in the filters (EMPTY_VALUE for empty cells)
#' @noRd
filter_values <- function(x) {
  x <- trimws(as.character(x))
  x[is.na(x) | !nzchar(x)] <- EMPTY_VALUE
  x
}

#' The flies of the library kept by a selection
#' @param flies flies of the library (see read_library)
#' @param filters named list, column -> values kept; a column not in the library keeps nothing
#' @param dates first and last date, NULL or NA for no limit
#' @noRd
filter_library <- function(flies, filters = list(), dates = NULL) {
  keep <- rep(TRUE, nrow(flies))
  for (col in names(filters)) {
    values <- as.character(unlist(filters[[col]]))
    if (length(values) == 0) next
    keep <- keep & if (col %in% names(flies)) filter_values(flies[[col]]) %in% values else FALSE
  }
  dates <- as.character(unlist(dates))
  if (length(dates) == 2) {
    d <- trimws(flies$date)
    if (!is.na(dates[1]) && nzchar(dates[1])) keep <- keep & d >= dates[1]
    if (!is.na(dates[2]) && nzchar(dates[2])) keep <- keep & d <= dates[2]
  }
  flies[keep]
}

#' A short description of a selection, e.g. "genotype iso31xmz19, sex FEM, 2025-01-01 to 2025-06-30"
#' @noRd
describe_selection <- function(query) {
  parts <- vapply(names(query$filters), function(col) {
    values <- as.character(unlist(query$filters[[col]]))
    if (length(values) > 3) values <- c(values[1:3], sprintf("+%d", length(values) - 3))
    paste(col, paste(values, collapse = " | "))
  }, character(1))
  parts <- parts[lengths(query$filters[names(query$filters)]) > 0]
  dates <- as.character(unlist(query$dates))
  if (length(dates) == 2 && any(!is.na(dates) & nzchar(dates))) {
    parts <- c(parts, sprintf("%s to %s", if (is.na(dates[1])) "..." else dates[1], if (is.na(dates[2])) "..." else dates[2]))
  }
  if (length(parts) == 0) "all flies" else paste(parts, collapse = ", ")
}

#' Name of the dataset loaded from a selection: its name if saved, otherwise its description
#' @noRd
selection_dataset_name <- function(query) {
  name <- if (!is.null(query$name) && nzchar(query$name)) query$name else describe_selection(query)
  paste0("library_", gsub("[^A-Za-z0-9_.-]+", "_", substr(name, 1, 80)), ".csv")
}

#' The flies of a selection as a metadata ready to link
#'
#' Sheets have different columns, so the flies of one sheet have empty cells in the columns of the others,
#' and rows with empty cells are not loaded (see check_metadata). Columns empty for every fly selected are
#' dropped, and the other empty cells get the placeholder NONE, as in the sheets. Empty cells of the
#' columns needed to link (machine_name, date, region_id, reference_hour) are kept, so they are reported.
#' @noRd
selection_metadata <- function(flies) {
  flies <- data.table::copy(flies)
  is_empty <- function(x) is.na(x) | !nzchar(trimws(x))
  needed <- c(REQUIRED_COLUMNS$ethoscope, "region_id")
  empty_columns <- names(flies)[vapply(flies, function(x) all(is_empty(x)), logical(1))]
  drop <- setdiff(empty_columns, needed)
  if (length(drop) > 0) flies[, (drop) := NULL]
  for (col in setdiff(names(flies), needed)) {
    data.table::set(flies, i = which(is_empty(flies[[col]])), j = col, value = "NONE")
  }
  flies
}

#' Write the flies of a selection to a metadata .csv that the Load tab links like an uploaded file
#' @noRd
write_selection <- function(flies, path = tempfile(fileext = ".csv")) {
  data.table::fwrite(selection_metadata(flies), path)
  path
}

# Saved selections ----

clean_name <- function(x) gsub("[^A-Za-z0-9_.-]+", "_", sub("\\.(rds|json)$", "", trimws(x)))

selections_folder <- function(user) user_folder(user, "selections")

list_selections <- function(user) {
  sort(sub("\\.json$", "", list.files(selections_folder(user), pattern = "\\.json$")))
}

save_selection <- function(user, name, query) {
  name <- clean_name(name)
  if (!nzchar(name)) stop("give the selection a name", call. = FALSE)
  query$name <- name
  query$saved <- format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")
  jsonlite::write_json(query, file.path(selections_folder(user), paste0(name, ".json")), auto_unbox = TRUE, pretty = TRUE, null = "null")
  name
}

#' Read a selection saved as JSON, with its fields in the types used by the app
#' @noRd
as_selection <- function(x) {
  list(
    sheets = as.character(unlist(x$sheets)),
    filters = lapply(x$filters %||% list(), function(v) as.character(unlist(v))),
    dates = if (length(unlist(x$dates)) == 2) as.character(unlist(x$dates)) else NULL,
    name = x$name
  )
}

read_selection <- function(user, name) {
  path <- file.path(selections_folder(user), paste0(clean_name(name), ".json"))
  as_selection(jsonlite::read_json(path, simplifyVector = FALSE))
}

# Module ----

libraryUI <- function(id) uiOutput(NS(id, "box"))

#' The metadata library box of the Load tab, for the users who have access to it
#' @param user reactive, the username (NULL if not signed in)
#' @return list with
#' * chosen: reactiveVal, list(path, name, query, load, time) when the user picks the flies of a selection
#'   (load: link and load them right away)
#' * restore: function(query), to show a selection again (e.g. the one of a saved session)
#' * stop: reactive, the clicks of the Stop button of the box (the Load tab stops the linking or loading running)
#' @param busy reactive, TRUE while a linking or loading runs (from wherever it was started): the Stop button of the box
#'   is drawn enabled then. The Load tab enables and disables it afterwards, with its own Stop button
#' @noRd
#' @param load_window reactive, the time window of the Load tab (see time_window), with which these flies are loaded
libraryServer <- function(id, user, busy = reactive(FALSE), load_window = reactive(NULL)) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      chosen <- reactiveVal(NULL)
      access <- reactive(library_access(user()))
      # the selection being edited. The inputs below are drawn from it, and update it
      # dates counts once dates_chosen is TRUE: until then, the default dates are used
      state <- reactiveValues(sheets = NULL, columns = NULL, filters = list(), dates = NULL, dates_chosen = FALSE, name = NULL)
      # bumped to draw the inputs again from the state (e.g. when a saved selection is opened)
      redraw <- reactiveVal(0)
      # read again when asked (the files are updated on the server)
      refresh <- reactiveVal(0)
      selections_refresh <- reactiveVal(0)

      sheets <- reactive({
        req(access())
        refresh()
        library_sheets(library_conf()$path)
      })
      observeEvent(sheets(), {
        if (is.null(state$sheets)) state$sheets <- sheets()[default == TRUE, file]
      })

      # all the sheets are read once, when the library is opened or read again, whichever are selected.
      # Today (the latest date that can be chosen) is taken then too: a session open past midnight moves on to the
      # next day when the sheets are read again or the page is reloaded
      tables <- reactive(read_sheets(sheets()$path))
      all_dates <- reactive(library_dates(read_library(sheets()$path, tables())$flies, lab_today()))
      dates <- reactive(if (state$dates_chosen) state$dates else all_dates()$default)

      library_data <- reactive({
        s <- sheets()
        selected <- s$file %in% state$sheets
        if (!any(selected)) return(list(flies = data.table::data.table(), no_recording = 0, duplicated = 0, unreadable = character(0)))
        read_library(s$path[selected], tables()[selected])
      })
      flies <- reactive(library_data()$flies)

      query <- reactive(list(
        sheets = state$sheets,
        filters = state$filters[intersect(state$columns, names(state$filters))],
        dates = dates(),
        name = state$name
      ))
      selected_flies <- reactive({
        q <- query()
        filter_library(flies(), q$filters, q$dates)
      })

      output$box <- renderUI({
        if (!access()) return(NULL)
        shinydashboard::box(
          width = NULL, title = "My metadata library", status = "primary", solidHeader = TRUE, collapsible = TRUE,
          fluidRow(
            column(
              width = 4,
              uiOutput(ns("sheets_ui")),
              actionLink(ns("refresh"), "Read the sheets again", icon = icon("sync")),
              tags$hr(),
              tags$p(tags$b("Saved selections")),
              uiOutput(ns("saved_ui"))
            ),
            column(
              width = 8,
              uiOutput(ns("filters_ui")),
              uiOutput(ns("summary")),
              div(
                class = "fsl-link-buttons",
                actionButton(ns("use_load"), "Link & load these flies", icon = icon("play"), class = "btn-primary"),
                # as the Stop button of the Load tab, and with it: enabled while a linking or loading runs
                actionButton(ns("stop"), "Stop", icon = icon("stop"), class = "btn-danger",
                             disabled = if (!isTRUE(isolate(busy()))) "disabled",
                             title = "Stop the linking or loading that is running"),
                actionButton(ns("use"), "Use these flies", icon = icon("check"),
                             title = "Use these flies as the metadata above, to Link them and choose which to load"),
                actionButton(ns("save"), "Save selection", icon = icon("save")),
                downloadButton(ns("download"), "Download as .csv")
              ),
              uiOutput(ns("window_note")),
              uiOutput(ns("preview"))
            )
          )
        )
      })

      # the flies are loaded by the Load tab, with its options: its time window is said here (3.18.0)
      output$window_note <- renderUI({
        label <- time_window_label(load_window())
        helpText(icon("clock"), if (is.null(label)) {
          "Time window: all the data (set a window in Time window above, before Link & load, to load only some hours)."
        } else {
          sprintf("Time window: only %s of each fly is loaded (Time window above).", label)
        })
      })

      output$sheets_ui <- renderUI({
        redraw()
        s <- sheets()
        if (nrow(s) == 0) return(helpText(sprintf("There are no .csv files in %s.", library_conf()$path)))
        choices <- stats::setNames(s$file, sprintf("%s (%s%s)", s$tab, ifelse(nzchar(s$workbook), paste0(s$workbook, ", "), ""),
                                                   format(s$mtime, "%Y-%m-%d")))
        div(
          class = "fsl-library-sheets",
          actionButton(ns("all_sheets"), isolate(all_sheets_label()), class = "btn-xs"),
          checkboxGroupInput(ns("sheets"), "Sheets", choices = choices, selected = isolate(state$sheets), width = "100%")
        )
      })
      # the button selects all the sheets or, if they all are, none
      all_selected <- reactive(all(sheets()$file %in% state$sheets))
      all_sheets_label <- reactive(if (all_selected()) "Deselect all" else "Select all")
      observeEvent(all_sheets_label(), updateActionButton(session, "all_sheets", label = all_sheets_label()))
      observeEvent(input$all_sheets, {
        selected <- if (all_selected()) character(0) else sheets()$file
        state$sheets <- selected
        updateCheckboxGroupInput(session, "sheets", selected = selected)
      })
      observeEvent(input$sheets, ignoreNULL = FALSE, ignoreInit = TRUE, {
        state$sheets <- as.character(input$sheets)
      })
      observeEvent(input$refresh, {
        refresh(refresh() + 1)
        showNotification("Sheets read again", type = "message")
      })

      # columns that can be filtered: those with more than one value
      filterable <- reactive({
        f <- flies()
        cols <- setdiff(names(f), c("machine_name", "region_id", "date"))
        cols[vapply(cols, function(col) length(unique(f[[col]])) > 1, logical(1))]
      })

      output$filters_ui <- renderUI({
        redraw()
        cols <- filterable()
        f <- flies()
        if (length(state$sheets) == 0) return(helpText("No sheets selected: select at least one to see its flies."))
        if (nrow(f) == 0) return(helpText("No flies with an ethoscope recording in the sheets selected."))
        columns <- isolate(state$columns)
        if (is.null(columns)) columns <- intersect(c("genotype", "sex"), cols)
        shown <- isolate(dates())
        # the dates of the whole library, so that selecting sheets does not change the dates chosen; up to today,
        # for recordings whose sheet is not up to date yet
        range <- all_dates()$range
        tagList(
          selectizeInput(
            ns("columns"), "Filter by", multiple = TRUE, width = "100%",
            choices = unique(c(intersect(SUGGESTED_FILTERS, cols), sort(cols))), selected = columns,
            options = list(placeholder = "columns to filter by (e.g. genotype)")
          ),
          dateRangeInput(ns("dates"), "Recordings started between", start = shown[1] %||% range[1], end = shown[2] %||% range[2],
                         min = min(range[1], all_dates()$default[1]), max = all_dates()$last, width = "100%",
                         weekstart = WEEK_START),
          uiOutput(ns("values_ui"))
        )
      })
      observeEvent(input$columns, ignoreNULL = FALSE, ignoreInit = TRUE, {
        state$columns <- as.character(input$columns)
      })
      observeEvent(input$dates, {
        d <- as.character(input$dates)
        # the default dates, just drawn
        if (!state$dates_chosen && identical(d, all_dates()$default)) return()
        # the whole range of the library is no limit (flies recorded later are kept)
        range <- all_dates()$range
        if (!is.null(range) && !anyNA(d) && d[1] <= range[1] && d[2] >= range[2]) d <- NULL
        state$dates <- d
        state$dates_chosen <- TRUE
      })

      # one box of values per column filtered, with the number of flies of each value in the sheets selected
      output$values_ui <- renderUI({
        redraw()
        cols <- state$columns
        f <- flies()
        if (length(cols) == 0) return(NULL)
        filters <- isolate(state$filters)
        lapply(intersect(cols, names(f)), function(col) {
          counts <- table(filter_values(f[[col]]))
          values <- sort(unique(c(names(counts), as.character(unlist(filters[[col]])))))
          n <- as.integer(counts[values])
          n[is.na(n)] <- 0L
          selectizeInput(
            ns(paste0("value_", col)), col, multiple = TRUE, width = "100%",
            choices = stats::setNames(values, sprintf("%s (%d)", values, n)), selected = filters[[col]],
            options = list(placeholder = "all values")
          )
        })
      })
      # the values chosen in each box: one observer per column, created the first time it is filtered.
      # ignoreInit: the box is empty (NULL) until drawn, which must not clear the values of a selection opened
      observed <- character(0)
      observe({
        for (col in setdiff(state$columns, observed)) local({
          column <- col
          id <- paste0("value_", column)
          observeEvent(input[[id]], ignoreNULL = FALSE, ignoreInit = TRUE, {
            filters <- isolate(state$filters)
            filters[[column]] <- as.character(input[[id]])
            state$filters <- filters
          })
        })
        observed <<- union(observed, state$columns)
      })

      output$summary <- renderUI({
        d <- library_data()
        s <- selected_flies()
        left_out <- c(
          if (d$no_recording > 0) sprintf("%d row(s) without an ethoscope recording (machine_name or date missing)", d$no_recording)
        )
        flyhostel <- flyhostel_groups(s)
        same <- colliding_rows(s)
        same[unlist(flyhostel)] <- FALSE
        tagList(
          tags$p(
            class = "fsl-library-count",
            tags$b(sprintf("%d of %d flies selected", nrow(s), nrow(flies()))),
            if (nrow(s) > 0) sprintf(" (%d recordings, %d dates)",
                                     nrow(unique(s[, .(machine_name, date)])), length(unique(s$date)))
          ),
          if (length(left_out) > 0) helpText("Left out: ", paste(left_out, collapse = "; "), "."),
          # flies described by several rows (e.g. flies swapped on an ethoscope, registered in two sheets)
          if (any(same)) helpText(
            class = "fsl-duplicates-note",
            sprintf(paste("%d of the rows selected describe the same fly as another row (same ethoscope, date and ROI).",
                          "Link & load keeps the row whose recording started latest, or none of them if that cannot be",
                          "decided (e.g. no time column and one recording): add a time column (HH:MM:SS) to tell them apart."),
                    sum(same))
          ),
          # the same fly in several flyhostel experiments: loaded once (3.17.4)
          if (length(flyhostel) > 0) helpText(
            class = "fsl-flyhostel-note",
            sprintf(paste("%d of the rows selected are %d ethoscope fl%s in several flyhostel experiments (different flyhostel_date):",
                          "Link & load loads each once, with the flyhostel columns joined."),
                    length(unlist(flyhostel)), length(flyhostel), if (length(flyhostel) == 1) "y" else "ies")
          ),
          if (length(d$unreadable) > 0) helpText(class = "fsl-error-text",
                                                 "Could not read: ", paste(sprintf("%s (%s)", names(d$unreadable), d$unreadable), collapse = "; "))
        )
      })

      output$preview <- renderUI({
        s <- selected_flies()
        if (nrow(s) == 0) return(NULL)
        cols <- intersect(unique(c(PREVIEW_COLUMNS, state$columns)), names(s))
        shown <- utils::head(s, PREVIEW_ROWS)
        tagList(
          div(
            class = "fsl-library-preview",
            tags$table(
              class = "table table-striped table-condensed",
              tags$thead(tags$tr(lapply(cols, tags$th))),
              tags$tbody(lapply(seq_len(nrow(shown)), function(i) tags$tr(lapply(cols, function(col) tags$td(shown[[col]][i])))))
            )
          ),
          if (nrow(s) > PREVIEW_ROWS) helpText(sprintf("First %d flies shown.", PREVIEW_ROWS))
        )
      })

      choose <- function(load) {
        s <- selected_flies()
        if (nrow(s) == 0) {
          showNotification("No flies are selected.", type = "warning")
          return()
        }
        q <- query()
        chosen(list(path = write_selection(s), name = selection_dataset_name(q), query = q, load = load, time = Sys.time()))
      }
      observeEvent(input$use, choose(load = FALSE))
      observeEvent(input$use_load, choose(load = TRUE))

      output$download <- downloadHandler(
        filename = function() sub("^library_", "metadata_", selection_dataset_name(query())),
        content = function(file) write_selection(selected_flies(), file)
      )

      # Saved selections, in the folder of the user
      output$saved_ui <- renderUI({
        selections_refresh()
        saved <- list_selections(user())
        if (length(saved) == 0) return(helpText("None yet. Save selection keeps the sheets and filters, to use them again later."))
        tagList(
          selectizeInput(ns("saved"), NULL, choices = saved, selected = isolate(state$name), width = "100%"),
          actionButton(ns("open_saved"), "Open", icon = icon("folder-open")),
          actionButton(ns("delete_saved"), "Delete", icon = icon("trash"))
        )
      })

      observeEvent(input$save, {
        showModal(modalDialog(
          title = "Save selection",
          textInput(ns("save_name"), "Name", value = state$name %||% "", width = "100%"),
          helpText(describe_selection(query())),
          footer = tagList(modalButton("Cancel"), actionButton(ns("save_confirm"), "Save", class = "btn-primary")),
          easyClose = TRUE
        ))
      })
      observeEvent(input$save_confirm, {
        safely(context = "saving the selection", {
          name <- save_selection(user(), input$save_name, query())
          state$name <- name
          removeModal()
          selections_refresh(selections_refresh() + 1)
          showNotification(sprintf("Selection saved as %s", name), type = "message")
        })
      })

      restore <- function(q) {
        q <- as_selection(q)
        known <- isolate(sheets())$file
        missing <- setdiff(q$sheets, known)
        if (length(missing) > 0) {
          showNotification(sprintf("Sheet(s) no longer in the library: %s", paste(missing, collapse = ", ")), type = "warning", duration = NULL)
        }
        state$sheets <- intersect(q$sheets, known)
        state$columns <- names(q$filters)
        state$filters <- q$filters
        state$dates <- q$dates
        state$dates_chosen <- TRUE
        state$name <- q$name
        redraw(isolate(redraw()) + 1)
      }

      observeEvent(input$open_saved, {
        req(input$saved)
        safely(context = "opening the selection", {
          restore(read_selection(user(), input$saved))
          showNotification(sprintf("Selection %s opened", input$saved), type = "message")
        })
      })
      observeEvent(input$delete_saved, {
        req(input$saved)
        safely(context = "deleting the selection", {
          unlink(file.path(selections_folder(user()), paste0(clean_name(input$saved), ".json")))
          if (identical(state$name, input$saved)) state$name <- NULL
          selections_refresh(selections_refresh() + 1)
          showNotification(sprintf("Selection %s deleted", input$saved), type = "message")
        })
      })

      # signing out (or in as somebody else) starts again from the default selection
      observeEvent(user(), ignoreNULL = FALSE, ignoreInit = TRUE, {
        state$sheets <- NULL
        state$columns <- NULL
        state$filters <- list()
        state$dates <- NULL
        state$dates_chosen <- FALSE
        state$name <- NULL
        if (access()) state$sheets <- sheets()[default == TRUE, file]
        redraw(isolate(redraw()) + 1)
      })

      list(chosen = chosen, restore = function(q) if (isolate(access())) restore(q), access = access,
           stop = reactive(input$stop))
    }
  )
}
