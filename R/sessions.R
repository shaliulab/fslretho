#' Save and reload whole datasets (sessions) as .rds files
#'
#' Shared sessions are in the sessions folder and every user sees them. Users signed in can also keep
#' sessions of their own, in <users folder>/<username>/sessions, that only they see.
#' A session loaded from the metadata library also keeps its selection (see library.R), so it can be
#' loaded again with the flies added to the sheets since.
#' @noRd
sessions_folder <- function() fslretho_conf()$folders$sessions$path

#' Folder of the sessions of a kind: "shared", or "mine" (those of the user)
#' @noRd
sessions_dir <- function(where, user = NULL) {
  if (identical(where, "mine")) {
    if (is.null(user)) stop("sign in to use your own sessions", call. = FALSE)
    return(user_folder(user, "sessions"))
  }
  sessions_folder()
}

list_sessions <- function(dir = sessions_folder()) {
  sessions <- sub("\\.rds$", "", list.files(dir, pattern = "\\.rds$"))
  sessions[order(sessions, decreasing = TRUE)]
}

#' Choices of the session list: the sessions of the user (if signed in), then the shared ones.
#' Values are "<where>/<name>"
#' @noRd
session_choices <- function(user = NULL) {
  group <- function(where, names) stats::setNames(as.character(sprintf("%s/%s", where, names)), names)
  choices <- list(Shared = group("shared", list_sessions(sessions_folder())))
  if (!is.null(user)) {
    choices <- c(list(`My sessions` = group("mine", list_sessions(sessions_dir("mine", user)))), choices)
  }
  choices <- choices[lengths(choices) > 0]
  # a group with a single session would show its value instead of a group
  lapply(choices, as.list)
}

#' The kind and name of a session from its value in the session list
#' @noRd
parse_session_value <- function(value) {
  where <- sub("/.*$", "", value)
  if (!where %in% c("mine", "shared")) stop("unknown session")
  list(where = where, name = clean_name(sub("^[^/]*/", "", value)))
}

sessionsUI <- function(id) {
  ns <- NS(id)
  div(
    class = "fsl-sessions",
    tags$p(tags$b("Save the loaded dataset")),
    textInput(ns("name"), label = NULL, placeholder = "session name", width = "100%"),
    uiOutput(ns("where_ui")),
    actionButton(ns("save"), "Save", icon = icon("save"), class = "btn-block"),
    tags$hr(),
    tags$p(tags$b("Open a saved session")),
    selectizeInput(ns("session"), label = NULL, choices = NULL, width = "100%", options = list(placeholder = "saved sessions")),
    actionButton(ns("load"), "Open", icon = icon("folder-open"), class = "btn-block"),
    uiOutput(ns("delete_ui")),
    uiOutput(ns("help")),
    # Ctrl+S (Cmd+S on Mac) saves the session instead of the web page.
    # If the save dialog is already open, it confirms it
    tags$script(HTML(sprintf(
      "$(document).on('keydown', function(e) {
        if (!(e.ctrlKey || e.metaKey) || e.altKey || (e.key || '').toLowerCase() !== 's') return;
        e.preventDefault();
        var confirm = $('#%s:visible');
        if (confirm.length) { confirm.click(); return; }
        Shiny.setInputValue('%s', Date.now(), {priority: 'event'});
      });",
      ns("shortcut_confirm"), ns("shortcut")
    )))
  )
}

#' @param loaded dataset coming from the Load tab (with the slot query if it comes from the metadata library)
#' @param user reactive, the username (NULL if not signed in)
#' @param restore_selection function(query) showing the selection of the metadata library of a session
#' @param use_session function(session_name, data, name, query) called when a session is opened, so that reload loads
#' its flies (see loadDataServer)
#' @return dataset: the last one loaded, either from the Load tab or from a saved session
#' @noRd
sessionsServer <- function(id, loaded, user = reactive(NULL), restore_selection = function(query) NULL,
                           use_session = function(session_name, data, name, query) NULL) {
  moduleServer(
    id,
    function(input, output, session) {

      ns <- session$ns
      output_rv <- dataset_rv()
      refresh <- reactiveVal(0)

      observeEvent(list(refresh(), user()), ignoreNULL = FALSE, {
        updateSelectizeInput(session, "session", choices = session_choices(user()), selected = character(0))
      })

      observeEvent(loaded$time, {
        set_dataset(output_rv, loaded$data, loaded$name, loaded$query)
      })

      output$where_ui <- renderUI({
        if (is.null(user())) return(NULL)
        radioButtons(ns("where"), NULL, inline = TRUE, choices = c("Only for me" = "mine", "Shared" = "shared"), selected = "mine")
      })
      where <- function() if (is.null(user())) "shared" else input$where %||% "mine"

      output$help <- renderUI({
        if (is.null(user())) {
          helpText("Sessions are shared by all users of this server. Sign in (Account menu) to keep sessions of your own. Ctrl+S saves the session.")
        } else {
          helpText("Your sessions are only seen by you; shared sessions by all users. Ctrl+S saves the session.")
        }
      })

      output$delete_ui <- renderUI({
        if (is.null(user()) || !startsWith(input$session %||% "", "mine/")) return(NULL)
        actionButton(ns("delete"), "Delete", icon = icon("trash"), class = "btn-block")
      })

      # name and place of the last save in this browser session, reused by Ctrl+S.
      # It lives in this Shiny session only, so it is forgotten when the page is
      # reloaded and never shared with other users
      saved_as <- reactiveVal(NULL)
      observeEvent(user(), ignoreInit = TRUE, ignoreNULL = FALSE, saved_as(NULL))

      save_session <- function(name, where) {
        if (is.null(output_rv$data)) {
          showNotification("There is no dataset to save. Load data first.", type = "warning")
          return(invisible(FALSE))
        }
        name <- clean_name(name)
        if (name == "") name <- dataset_basename(output_rv$name)
        safely(context = "saving the session", {
          saveRDS(
            list(data = output_rv$data, name = output_rv$name, query = output_rv$query, user = user(),
                 saved = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC")),
            file.path(sessions_dir(where, user()), paste0(name, ".rds"))
          )
          saved_as(list(name = name, where = where))
          updateTextInput(session, "name", value = name)
          showNotification(sprintf("Session saved as %s (%s)", name, if (where == "mine") "only for you" else "shared"), type = "message")
          refresh(refresh() + 1)
        })
        invisible(TRUE)
      }

      observeEvent(input$save, save_session(input$name, where()))

      # Ctrl+S: save under the name used before, or ask for one the first time
      observeEvent(input$shortcut, {
        if (is.null(output_rv$data)) {
          showNotification("There is no dataset to save. Load data first.", type = "warning")
          return()
        }
        if (!is.null(saved_as())) {
          save_session(saved_as()$name, saved_as()$where)
          return()
        }
        showModal(modalDialog(
          title = "Save session",
          textInput(ns("shortcut_name"), "Session name", value = dataset_basename(output_rv$name), width = "100%"),
          if (!is.null(user())) radioButtons(ns("shortcut_where"), NULL, inline = TRUE,
                                             choices = c("Only for me" = "mine", "Shared" = "shared"), selected = where()),
          # Enter in the text box saves
          tags$script(HTML(sprintf(
            "setTimeout(function() { $('#%1$s').focus().select().on('keydown', function(e) {
               if (e.key === 'Enter') { e.preventDefault(); $('#%2$s').click(); } }); }, 300);",
            ns("shortcut_name"), ns("shortcut_confirm")
          ))),
          footer = tagList(
            modalButton("Cancel"),
            actionButton(ns("shortcut_confirm"), "Save", icon = icon("save"), class = "btn-primary")
          ),
          easyClose = TRUE
        ))
      })

      observeEvent(input$shortcut_confirm, {
        removeModal()
        save_session(input$shortcut_name, if (is.null(user())) "shared" else input$shortcut_where %||% "mine")
      })

      observeEvent(input$load, {
        req(input$session)
        safely(context = "loading the session", {
          s <- parse_session_value(input$session)
          d <- readRDS(file.path(sessions_dir(s$where, user()), paste0(s$name, ".rds")))
          # the Microbehavior and distance annotations were removed in 3.16.2
          d$data <- drop_removed_annotations(d$data)
          dropped <- attr(d$data, "fsl_dropped")
          if (length(dropped) > 0) {
            showNotification(removed_annotations_message(dropped, attr(d$data, "fsl_dropped_annotations")),
                             type = "warning", duration = NULL)
            data.table::setattr(d$data, "fsl_dropped", NULL)
            data.table::setattr(d$data, "fsl_dropped_annotations", NULL)
          }
          d$data <- rename_old_columns(d$data)
          set_dataset(output_rv, d$data, d$name, d$query)
          use_session(s$name, d$data, d$name, d$query)
          if (has_double_sd_scoring(d$data)) {
            showNotification(
              paste("This session was saved by a version before 3.5.0, with different parameters during SD: its data has the SD",
                    "scored twice (default and SD parameters). Load the flies again in the Load tab to keep only the SD scoring."),
              type = "warning", duration = NULL
            )
          }
          if (windows_incomplete(d$data)) {
            showNotification(
              paste("The windows of this session may be incomplete: it seems to be scored with a window length that is not a multiple",
                    "of 10 s by a version that lost or repeated half of the windows then (before 3.15.1). Load the flies again in the Load tab."),
              type = "warning", duration = NULL
            )
          }
          if (!is.null(d$query)) {
            restore_selection(d$query)
            showNotification(
              sprintf("Loaded session %s. Its metadata library selection is back in the Load tab: Link & load these flies there to include flies added to the sheets since.", s$name),
              type = "message", duration = 10
            )
          } else {
            showNotification(sprintf("Loaded session %s", s$name), type = "message")
          }
        })
      })

      observeEvent(input$delete, {
        req(input$session)
        s <- parse_session_value(input$session)
        showModal(modalDialog(
          title = "Delete session",
          sprintf("Delete your session %s? This cannot be undone.", s$name),
          footer = tagList(modalButton("Cancel"), actionButton(ns("delete_confirm"), "Delete", class = "btn-danger")),
          easyClose = TRUE
        ))
      })
      observeEvent(input$delete_confirm, {
        removeModal()
        safely(context = "deleting the session", {
          s <- parse_session_value(input$session)
          if (s$where != "mine") stop("only your own sessions can be deleted")
          unlink(file.path(sessions_dir("mine", user()), paste0(s$name, ".rds")))
          showNotification(sprintf("Session %s deleted", s$name), type = "message")
          refresh(refresh() + 1)
        })
      })

      output_rv
    }
  )
}

# Reload of a session ----
#
# A session keeps the scored data of its flies, with their metadata (the columns of the metadata file or library, plus
# those added by the linking and the loading). The metadata to link the session's flies again is rebuilt from it, so
# sessions saved by any version can be reloaded.

#' The nights to keep before the first SD night that a session was aligned with (see align_sd_nights)
#' @return the number of nights, or NA if it was not aligned (or saved before the alignment existed)
#' @noRd
session_nights <- function(data) {
  n <- if (behavr::is.behavr(data)) sd_nights_kept(data)
  if (is.null(n) || length(n) == 0 || is.na(n)) NA_real_ else as.numeric(n)
}

#' Columns that the linking (scopr, damr) and the loading add to the metadata of the flies
#' @noRd
SESSION_ADDED_COLUMNS <- c("id", "file_info", "machine_id", "datetime", "id_simple", "fly_count", "start_sd", "end_sd",
                           "sd_nights_kept", "sd_shift_days", "sd_scored", "experiment_id", "fsl_row")

#' The metadata of the flies of a session, to link and load them again
#' @param data the behavr table of the session
#' @return list with metadata (data.table, one row per fly, NULL if it cannot be rebuilt) and problem (why not; "" if it can)
#' @noRd
session_metadata <- function(data) {
  fail <- function(problem) list(metadata = NULL, problem = problem)
  if (!behavr::is.behavr(data)) return(fail("the session has no data of flies"))
  meta <- data.table::copy(data.table::as.data.table(behavr::meta(data)))
  if (nrow(meta) == 0) return(fail("the session has no flies"))
  as_text <- function(x) if (inherits(x, "POSIXct")) format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC") else as.character(x)
  path <- if ("file_info" %in% names(meta)) vapply(meta$file_info, function(x) as.character(if (is.list(x)) x$path else x)[1], character(1))
  if (all(c("start_datetime", "stop_datetime") %in% names(meta)) && !"machine_name" %in% names(meta)) {
    # DAM: the file of the monitor, from the path of the data
    if (!"file" %in% names(meta)) {
      if (is.null(path)) return(fail("the session does not say which DAM file each fly comes from"))
      meta[, file := basename(path)]
    }
    for (col in c("start_datetime", "stop_datetime")) data.table::set(meta, j = col, value = as_text(meta[[col]]))
  } else {
    if (!all(c("machine_name", "region_id") %in% names(meta))) {
      return(fail("the session does not have the ethoscope (machine_name) and the ROI (region_id) of its flies"))
    }
    start <- if ("datetime" %in% names(meta)) as.POSIXct(meta$datetime, tz = "UTC")
    if (!"date" %in% names(meta)) {
      if (is.null(start)) return(fail("the session does not have the date of the recordings of its flies"))
      meta[, date := format(start, "%Y-%m-%d", tz = "UTC")]
    }
    # the time the recording started: the same recording is linked, even if another one started later that day
    if (!"time" %in% names(meta) && !is.null(start)) meta[, time := format(start, "%H:%M:%S", tz = "UTC")]
    meta[, date := as_text(date)]
  }
  meta[, intersect(names(meta), SESSION_ADDED_COLUMNS) := NULL]
  # list columns cannot be written to a .csv file
  for (col in names(meta)) if (is.list(meta[[col]])) data.table::set(meta, j = col, value = vapply(meta[[col]], function(x) paste(as.character(unlist(x)), collapse = ";"), character(1)))
  list(metadata = meta, problem = "")
}

#' Columns renamed since a session was saved: their new name, in the data opened (the session file is not changed)
#' @noRd
SESSION_RENAMED_COLUMNS <- c(
  # 3.14.0 -> 3.15.0: a distance, not a velocity
  sum_velocity = "sum_distance"
)

#' The data of a session with the column names of this version (see SESSION_RENAMED_COLUMNS)
#' @noRd
rename_old_columns <- function(data) {
  if (!data.table::is.data.table(data)) return(data)
  old <- intersect(names(SESSION_RENAMED_COLUMNS), names(data))
  old <- old[!SESSION_RENAMED_COLUMNS[old] %in% names(data)]
  if (length(old)) data.table::setnames(data, old, unname(SESSION_RENAMED_COLUMNS[old]))
  data
}
