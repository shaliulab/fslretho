#' Logs of the app for the admins (since 3.16.0)
#'
#' Admins are the users listed in admins in the configuration; without that list, the users named in
#' metadata_library$users (not "*": being allowed to use the library does not make everyone an admin). An admin sees a
#' Logs button in the top bar: the end of the shiny-server log files (by default the one of the R process of the
#' session), with a filter, the errors only, and the whole file to download. Everything is checked on the server: a
#' user who is not an admin gets no button, and the outputs, the modal and the download give nothing even if the
#' inputs are sent by hand.
#'
#' The errors the app catches are shown to the user with an error id (see safely and plot_failed), written in the log
#' with the error: the admin finds it with the filter. shiny's sanitize.errors stays on for everyone (it is an option of
#' the whole R process, not of a user).
#' @name admin_logs
#' @noRd
NULL

#' The admins of the configuration (see admin_logs)
#' @param conf the configuration (see fslretho_conf)
#' @return character vector of usernames
#' @noRd
admin_users <- function(conf = fslretho_conf()) {
  admins <- conf$admins
  if (is.null(admins)) admins <- conf$metadata_library$users
  admins <- as.character(unlist(admins))
  unique(admins[!is.na(admins) & nzchar(admins) & admins != "*"])
}

#' Is this user (NULL if not signed in) an admin?
#' @noRd
is_admin <- function(user, admins = admin_users()) {
  !is.null(user) && length(user) == 1 && !is.na(user) && nzchar(user) && user %in% admins
}

#' Folder of the log files shown to the admins
#' @noRd
admin_logs_dir <- function(conf = fslretho_conf()) {
  conf$admin_logs$path %||% DEFAULT_ADMIN_LOGS_DIR
}

#' @noRd
DEFAULT_ADMIN_LOGS_DIR <- "/var/log/shiny-server"

#' Most lines shown at once, and largest part of a file read for them
#' @noRd
ADMIN_LOG_MAX_LINES <- 5000
ADMIN_LOG_MAX_BYTES <- 8e6

#' The log files of a folder, newest first
#' @return data.table with name, path, size (bytes) and mtime
#' @noRd
log_files <- function(dir = admin_logs_dir()) {
  paths <- list.files(dir, pattern = "\\.log$", full.names = TRUE)
  info <- file.info(paths)
  out <- data.table::data.table(name = basename(paths), path = paths, size = info$size, mtime = info$mtime)
  out <- out[!is.na(size)]
  out[order(-as.numeric(mtime))]
}

#' The log file of this R process (where shiny-server writes its output), if it is in the folder; NULL otherwise
#' @noRd
current_log_file <- function(dir = admin_logs_dir()) {
  target <- tryCatch(Sys.readlink("/proc/self/fd/2"), error = function(e) "")
  if (length(target) == 1 && nzchar(target) && normalizePath(dirname(target), mustWork = FALSE) ==
      normalizePath(dir, mustWork = FALSE) && file.exists(target)) basename(target) else NULL
}

#' The last lines of a file, reading at most max_bytes from its end
#' @noRd
tail_lines <- function(path, n = 200, max_bytes = ADMIN_LOG_MAX_BYTES) {
  size <- file.size(path)
  if (is.na(size) || size == 0) return(character(0))
  con <- file(path, "rb")
  on.exit(close(con))
  start <- max(0, size - max_bytes)
  seek(con, start)
  raw <- readBin(con, "raw", n = size - start)
  lines <- strsplit(rawToChar(raw[raw != as.raw(0)]), "\n", fixed = TRUE)[[1]]
  # the first line is cut when the file was not read from its start
  if (start > 0 && length(lines) > 0) lines <- lines[-1]
  utils::tail(lines, n)
}

#' The lines that are errors or warnings (and those with an error id of the app)
#' @noRd
ADMIN_LOG_ERROR_PATTERN <- "error|warning|\\[E-[0-9]{6}-[0-9a-f]{4}\\]|execution halted"

#' Lines of a log kept by the filter text (fixed, ignoring case) and, if errors_only, the errors and warnings
#' @noRd
filter_log_lines <- function(lines, text = "", errors_only = FALSE) {
  keep <- rep(TRUE, length(lines))
  if (isTRUE(errors_only)) keep <- keep & grepl(ADMIN_LOG_ERROR_PATTERN, lines, ignore.case = TRUE)
  if (!is.null(text) && nzchar(trimws(text))) keep <- keep & grepl(tolower(trimws(text)), tolower(lines), fixed = TRUE)
  lines[keep]
}

#' The button of the top bar (only for the admins: see logsServer)
#' @noRd
logsUI <- function(id) {
  ns <- NS(id)
  uiOutput(ns("button"), inline = TRUE)
}

#' @param user reactive, the username (NULL if not signed in)
#' @noRd
logsServer <- function(id, user = reactive(NULL)) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      admin <- reactive(is_admin(user()))
      refresh <- reactiveVal(0)

      output$button <- renderUI({
        if (!admin()) return(NULL)
        actionButton(ns("open"), "Logs", icon = icon("file-alt"), class = "fsl-logs-button",
                     title = "Logs of the app (admins only)")
      })

      files <- reactive({
        req(admin())
        refresh()
        log_files()
      })

      observeEvent(input$open, {
        # the button is only shown to admins, but the input can be sent by hand
        if (!admin()) return()
        f <- files()
        current <- current_log_file()
        choices <- if (nrow(f) > 0) stats::setNames(f$name, sprintf("%s (%s, %.1f MB)", f$name, format(f$mtime, "%Y-%m-%d %H:%M"), f$size / 1e6))
        selected <- if (!is.null(current) && current %in% f$name) current else f$name[1]
        showModal(modalDialog(
          title = "Logs of the app", size = "l", easyClose = TRUE,
          div(
            class = "fsl-logs",
            if (nrow(f) == 0) helpText(sprintf("There are no log files in %s.", admin_logs_dir())),
            fluidRow(
              column(6, selectInput(ns("file"), "Log file (the one of your session first)", choices = choices,
                                    selected = selected, width = "100%")),
              column(2, numericInput(ns("lines"), "Last lines", value = 200, min = 10, max = ADMIN_LOG_MAX_LINES, step = 50)),
              column(4, textInput(ns("filter"), "Filter (text or error id)", value = "", width = "100%"))
            ),
            div(
              class = "fsl-logs-controls",
              checkboxInput(ns("errors_only"), "Errors and warnings only", value = FALSE),
              actionButton(ns("refresh"), "Refresh", icon = icon("sync")),
              downloadButton(ns("download"), "Download the whole file")
            ),
            textOutput(ns("summary")),
            verbatimTextOutput(ns("log"))
          ),
          footer = modalButton("Close")
        ))
      })

      observeEvent(input$refresh, refresh(refresh() + 1))

      # the file chosen, only one of the folder (never a path sent by the browser)
      chosen <- reactive({
        req(admin())
        f <- files()
        req(nrow(f) > 0, input$file %in% f$name)
        f[name == input$file]
      })

      shown <- reactive({
        f <- chosen()
        refresh()
        n <- suppressWarnings(as.integer(input$lines))
        if (length(n) != 1 || is.na(n) || n < 1) n <- 200
        n <- min(n, ADMIN_LOG_MAX_LINES)
        lines <- if (isTRUE(input$errors_only) || nzchar(trimws(input$filter %||% ""))) {
          # filter what can be read, then keep the last n
          utils::tail(filter_log_lines(tail_lines(f$path, n = .Machine$integer.max), input$filter, input$errors_only), n)
        } else {
          tail_lines(f$path, n)
        }
        list(file = f, lines = lines, n = n)
      })

      output$summary <- renderText({
        s <- shown()
        sprintf("%s: the last %d line(s)%s, %.1f MB, last written %s.", s$file$name, length(s$lines),
                if (isTRUE(input$errors_only) || nzchar(trimws(input$filter %||% ""))) " kept by the filter" else "",
                s$file$size / 1e6, format(s$file$mtime, "%Y-%m-%d %H:%M:%S"))
      })
      output$log <- renderText({
        s <- shown()
        if (length(s$lines) == 0) "(no lines)" else paste(s$lines, collapse = "\n")
      })

      output$download <- downloadHandler(
        filename = function() if (admin()) isolate(chosen()$name) else "not-allowed.txt",
        content = function(file) {
          if (!admin()) {
            writeLines("Only admins can download the logs.", file)
            return(invisible())
          }
          file.copy(isolate(chosen()$path), file, overwrite = TRUE)
        }
      )
    }
  )
}
