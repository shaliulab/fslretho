`%||%` <- function(a, b) if (is.null(a)) b else a

#' Empty container used to pass datasets between modules
#'
#' Every module receives and returns a reactiveValues with three slots:
#' * data: a behavr table (or data.table)
#' * name: the name of the dataset (the metadata file it comes from)
#' * time: when it was last updated. Downstream modules listen to changes in time.
#' * query: the metadata library selection the flies come from (see library.R), NULL otherwise
#' @noRd
dataset_rv <- function() {
  shiny::reactiveValues(data = NULL, name = NULL, time = NULL, query = NULL)
}

#' Copy the slots of a dataset into another dataset container
#' @noRd
set_dataset <- function(rv, data, name, query = NULL) {
  rv$data <- data
  rv$name <- name
  rv$query <- query
  rv$time <- Sys.time()
  invisible(rv)
}

#' Name of the dataset shown in the top bar, with the time window and the alignment on the SD, if any (see align_sd_nights)
#' @noRd
dataset_title <- function(name, data) {
  if (is.null(name)) return("No data loaded")
  nights <- if (!is.null(data)) sd_nights_kept(data)
  window <- if (!is.null(data)) time_window_label(data_time_window(data))
  extra <- c(window, if (!is.null(nights)) sprintf("SD after %d normal night%s", as.integer(nights), if (nights == 1) "" else "s"))
  if (length(extra) == 0) name else sprintf("%s (%s)", name, paste(extra, collapse = "; "))
}

#' Run code, and show errors and warnings to the user instead of crashing the session
#'
#' An error inside a Shiny observer disconnects the user (the app turns grey).
#' Wrap the code of observers with this function so the user gets a message instead.
#' @param expr code to run
#' @param context short description of what was being done, shown in the message
#' @param warnings if TRUE, warnings are also shown as notifications
#' @return the value of expr, or NULL if it failed
#' @noRd
safely <- function(expr, context, warnings = FALSE) {
  # where an error is raised, for the log when it has no message (see error_origin)
  stack <- NULL
  withCallingHandlers(
    tryCatch(withCallingHandlers(expr, error = function(e) stack <<- sys.calls()), error = function(e) {
      # req() and validate() stop the observer on purpose: let them through
      if (inherits(e, "shiny.silent.error")) stop(e)
      # an id in the log and in the message, to find the details (e.g. in the Logs panel of the admins)
      id <- error_id()
      if (!nzchar(conditionMessage(e))) {
        # no message to show (since 3.16.0 the user is told anyway): the details go to the log
        message(sprintf("[%s] Error without message while %s: class %s, call %s, raised in: %s", id, context,
                        paste(class(e), collapse = "/"), paste(deparse(conditionCall(e)), collapse = " "),
                        error_origin(stack)))
        shiny::showNotification(
          sprintf("Error while %s (no details were given). Error id %s: an admin can find it in the logs.", context, id),
          type = "error", duration = NULL
        )
        return(NULL)
      }
      message(sprintf("[%s] Error while %s: %s", id, context, conditionMessage(e)))
      shiny::showNotification(
        sprintf("Error while %s: %s (error id %s)", context, conditionMessage(e), id),
        type = "error", duration = NULL
      )
      NULL
    }),
    warning = function(w) {
      if (warnings) shiny::showNotification(conditionMessage(w), type = "warning", duration = 10)
      invokeRestart("muffleWarning")
    }
  )
}

#' A short id for an error, written in the log and shown to the user, e.g. E-094512-3fa2 (time of day, random part)
#' @noRd
error_id <- function() {
  sprintf("E-%s-%s", format(Sys.time(), "%H%M%S"), paste(sample(c(0:9, letters[1:6]), 4, replace = TRUE), collapse = ""))
}

#' The innermost calls of a call stack, for the log: where an error was raised
#' @param stack sys.calls() when the error was raised
#' @noRd
error_origin <- function(stack, n = 8) {
  if (length(stack) == 0) return("unknown")
  calls <- vapply(stack, function(x) paste(deparse(x, nlines = 1, width.cutoff = 100L)[1], collapse = ""), character(1))
  calls <- calls[!grepl("^(withCallingHandlers|tryCatch|tryCatchList|tryCatchOne|doTryCatch|h|.handleSimpleError|stop)\\(", calls)]
  paste(rev(utils::tail(calls, n)), collapse = " <- ")
}

#' Strip the extension from a dataset name so it can be used in a file name
#' @noRd
dataset_basename <- function(name) {
  if (is.null(name) || length(name) == 0 || name == "") return("fslretho")
  tools::file_path_sans_ext(basename(name))
}

#' Report the progress of a background task (see in_background)
#'
#' The task runs in another R process, so it writes its progress to a file that the app reads.
#' @param file progress file given by in_background (NULL: nothing is reported)
#' @noRd
report_progress <- function(file, message, detail = NULL, value = NULL) {
  if (is.null(file)) return(invisible(NULL))
  # one temporary file per process: flies may be loaded by several processes at the same time
  tmp <- paste0(file, ".", Sys.getpid(), ".tmp")
  saveRDS(list(message = message, detail = detail, value = value), tmp)
  file.rename(tmp, file)
  invisible(NULL)
}

#' Run a function of fslretho in a background R process
#'
#' A Shiny app runs in a single R process: while it loads one user's data, every other
#' user would have to wait. Long tasks are therefore run in background workers (future package),
#' and only the user who asked for them waits.
#' @param fun_name name of a function of fslretho; it must not use Shiny (no notifications, progress...)
#' @param args list of arguments
#' @param on_done function called with the result, in the user's session
#' @param context description of the task, e.g. "loading the data", shown while it runs and in error messages
#' @param on_failed function called (without arguments) if the task fails
#' @param progress if TRUE, show a progress bar, updated by the task: it gets a progress_file argument
#' to pass to report_progress
#' @param cancellable run the task in its own R process (callr), which can be stopped: see stop_task. The workers of
#' future are shared by all users and cannot be stopped without breaking them for the next tasks.
#' @return NULL, invisibly. The promise is not returned on purpose: an observer returning a promise
#' makes Shiny hold every message to the user (progress included) until it is resolved.
#' With cancellable (and in the background), a function that stops the task: it returns TRUE if the task was running.
#' @noRd
in_background <- function(fun_name, args, on_done, context, progress = FALSE, on_failed = function() NULL, cancellable = FALSE) {
  label <- paste0(toupper(substr(context, 1, 1)), substring(context, 2), "...")
  fail <- function(e) {
    on_failed()
    message(sprintf("Error while %s: %s", context, conditionMessage(e)))
    shiny::showNotification(sprintf("Error while %s: %s", context, conditionMessage(e)), type = "error", duration = NULL)
  }
  async <- isTRUE(getOption("fslretho.async", TRUE)) && requireNamespace("future", quietly = TRUE)

  if (progress && async) {
    progress_file <- tempfile(fileext = ".rds")
    args$progress_file <- progress_file
    bar <- shiny::Progress$new()
    bar$set(message = label, value = 0)
    # follow the progress reported by the task
    poll <- shiny::observe({
      shiny::invalidateLater(500)
      state <- tryCatch(suppressWarnings(readRDS(progress_file)), error = function(e) NULL)
      # an empty detail must be sent explicitly, otherwise the previous one stays
      if (!is.null(state)) bar$set(message = state$message, detail = state$detail %||% "", value = state$value)
    })
    done <- function() {
      poll$destroy()
      bar$close()
      unlink(progress_file)
    }
  } else {
    note <- shiny::showNotification(label, duration = NULL, type = "message")
    done <- function() shiny::removeNotification(note)
  }

  if (!async) {
    on.exit(done())
    result <- tryCatch(do.call(get(fun_name, envir = asNamespace("fslretho")), args), error = function(e) { fail(e); NULL })
    if (!is.null(result)) on_done(result)
    return(invisible(NULL))
  }

  if (cancellable) return(invisible(in_process(fun_name, args, on_done, fail, done)))

  task <- future::future(
    do.call(get(fun_name, envir = asNamespace("fslretho")), args),
    globals = list(fun_name = fun_name, args = args), packages = "fslretho", seed = TRUE
  )
  p <- promises::then(task, onFulfilled = on_done, onRejected = fail)
  promises::finally(p, done)
  invisible(NULL)
}

#' A new R process for a task (see in_process), started without waiting for it
#'
#' supervise: the process is killed if the app stops. Its output is sent to the log of the app once the task is over.
#' @noRd
new_process <- function() {
  callr::r_session$new(options = callr::r_session_options(supervise = TRUE), wait = FALSE)
}

#' The spare R process: started in advance, with fslretho loaded, so that a task does not wait for that (1-2 s)
#' @noRd
SPARE <- new.env()

#' Load fslretho in the spare process, without blocking the app (later)
#' @noRd
prepare_spare <- function(s) {
  if (!identical(SPARE$process, s) || !s$is_alive()) return(invisible())
  state <- s$get_state()
  if (state == "idle") return(invisible())
  if (s$poll_process(0) == "ready") {
    s$read()
    # the message of the start (starting): load fslretho; the end of the loading (busy): ready
    if (state == "starting") s$call(function() { loadNamespace("fslretho"); NULL }) else return(invisible())
  }
  later::later(function() prepare_spare(s), 0.3)
}

#' Take the spare process for a task, and start the next spare
#' @noRd
take_process <- function() {
  s <- SPARE$process
  SPARE$process <- new_process()
  prepare_spare(SPARE$process)
  if (is.null(s) || !s$is_alive()) s <- new_process()
  s
}

#' Run a function of fslretho in its own R process, which can be stopped (see in_background)
#'
#' The process is followed by polling it every 100 ms; it is stopped (with its own child processes, e.g. those that load
#' the flies in parallel) when the function returned is called, or when the user's session ends. A process runs one task
#' only, and is closed after it: its memory is given back.
#' @param fail called with the error if the function fails
#' @param done called once the task is over, whatever the outcome (also when stopped)
#' @return a function that stops the task: TRUE if it was running, FALSE if it was over
#' @noRd
in_process <- function(fun_name, args, on_done, fail, done) {
  # the result is written uncompressed: callr would compress it, which takes seconds for a large dataset
  result_file <- tempfile(fileext = ".rds")
  # the task uses the configuration of the app (read once by the app; changed in the tests), not its own reading of it
  run <- function(fun_name, args, result_file, conf) {
    ns <- asNamespace("fslretho")
    if (!is.null(conf)) assign("content", conf, envir = environment(get("fslretho_conf", envir = ns)))
    saveRDS(do.call(get(fun_name, envir = ns), args), result_file, compress = FALSE)
    NULL
  }
  conf <- tryCatch(fslretho_conf(), error = function(e) NULL)
  proc <- take_process()
  started <- FALSE
  over <- FALSE
  finish <- function() {
    over <<- TRUE
    poll$destroy()
    done()
  }
  end <- function(error = NULL) {
    finish()
    value <- if (is.null(error)) tryCatch(readRDS(result_file), error = function(e) { error <<- e; NULL })
    unlink(result_file)
    try(proc$close(), silent = TRUE)
    if (is.null(error)) on_done(value) else fail(error)
  }
  poll <- shiny::observe({
    shiny::invalidateLater(100)
    if (over) return()
    if (!proc$is_alive()) return(end(simpleError("its R process ended unexpectedly")))
    if (!started) {
      # the process is starting, or loading fslretho (spare): wait until it is idle
      state <- proc$get_state()
      if (state != "idle") {
        if (proc$poll_process(0) != "ready") return()
        proc$read()
        if (proc$get_state() != "idle") return()
      }
      proc$call(run, list(fun_name = fun_name, args = args, result_file = result_file, conf = conf))
      started <<- TRUE
      return()
    }
    if (proc$poll_process(0) != "ready") return()
    msg <- proc$read()
    for (out in c(msg$stdout, msg$stderr)) if (length(out) && nzchar(out)) message(out)
    # the error of the function, not that of callr
    e <- msg$error
    end(if (!is.null(e)) { if (inherits(e$parent, "condition")) e$parent else e })
  })
  stopper <- function() {
    if (over) return(FALSE)
    finish()
    removed <- stop_process(proc)
    unlink(result_file)
    if (length(removed) > 0) message("Stopped task: removed the files it was writing: ", paste(removed, collapse = ", "))
    TRUE
  }
  session <- shiny::getDefaultReactiveDomain()
  if (!is.null(session)) session$onSessionEnded(function() if (!over) {
    over <<- TRUE
    stop_process(proc)
    unlink(result_file)
  })
  stopper
}

#' Files a process is writing: the regular files open for writing, from /proc (Linux)
#' @noRd
files_written <- function(pid) {
  fds <- list.files(sprintf("/proc/%d/fd", pid), full.names = TRUE)
  info <- file.path(sprintf("/proc/%d/fdinfo", pid), basename(fds))
  out <- character(0)
  for (i in seq_along(fds)) {
    target <- suppressWarnings(Sys.readlink(fds[i]))
    if (is.na(target) || !startsWith(target, "/") || startsWith(target, "/dev/") || startsWith(target, "/proc/")) next
    flags <- tryCatch(trimws(sub("^flags:", "", grep("^flags:", readLines(info[i], warn = FALSE), value = TRUE))),
                      error = function(e) character(0))
    # O_WRONLY (1) or O_RDWR (2): the last octal digit of the flags
    if (length(flags) == 1 && substring(flags, nchar(flags)) %in% c("1", "2")) out <- c(out, target)
  }
  out
}

#' Stop a process and the processes it started, and remove the files they were writing
#'
#' The processes are suspended first, so that the files open at that moment are those cut short by the stop: a .db
#' being downloaded (.part), a file of the cache of scopr being written (it would be read later as if complete), or a
#' snapshot being extracted (ethoscope-imager keeps the images found, so a cut image would be shown from then on).
#' Files closed before are complete and are kept, and so is any other file (e.g. the log of the app).
#' @param proc a callr/processx process
#' @param cache folder of the cache of scopr
#' @param snapshots folder of the snapshots extracted (see snapshot_workspace)
#' @return the files removed
#' @noRd
stop_process <- function(proc, cache = fslretho_conf()$scopr$folders$cache$path,
                         snapshots = fslretho_conf()$folders$snapshots$path) {
  if (!proc$is_alive()) return(character(0))
  tree <- tryCatch({
    h <- proc$as_ps_handle()
    c(list(h), ps::ps_children(h, recursive = TRUE))
  }, error = function(e) list())
  for (p in tree) try(ps::ps_suspend(p), silent = TRUE)
  open <- unique(unlist(lapply(tree, function(p) tryCatch(files_written(ps::ps_pid(p)), error = function(e) character(0)))))
  # the children killed (e.g. those loading flies in parallel) stay as zombies until the container's init process collects
  # them: they use no memory or CPU
  for (p in rev(tree)) try(ps::ps_kill(p), silent = TRUE)
  try(proc$kill(), silent = TRUE)
  cut_short <- endsWith(open, ".part")
  for (folder in list(cache, snapshots)) {
    if (length(folder) == 1 && nzchar(folder) && dir.exists(folder)) {
      cut_short <- cut_short | startsWith(open, paste0(normalizePath(folder), "/"))
    }
  }
  open <- open[cut_short & file.exists(open)]
  open[file.remove(open)]
}
