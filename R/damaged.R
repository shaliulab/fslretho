# Damaged .db files ----
#
# A .db file that cannot be read (0 bytes, malformed, cut short, without the tables of a recording, or that could not
# be downloaded) leaves out only the flies of its recording: the other recordings are linked and loaded as usual.
# The damaged files are listed in one warning, together with the recordings without snapshots (see
# recordings_warning), and in the log of the app.

#' Tables that every recording has, and that scopr reads when loading
#' @noRd
DB_REQUIRED_TABLES <- c("METADATA", "ROI_MAP", "VAR_MAP")

#' What to do about a damaged .db file
#' @noRd
DAMAGED_FIX <- "Copy the recording again from the ethoscope or the remote database, if it has a good copy."

#' Why a .db file cannot be read, or "" if it can be opened and has the tables of a recording
#'
#' The checks are cheap: a malformed file is often only found when its tables are read (see ethoscope_availability).
#' @noRd
db_damage <- function(path) {
  if (!file.exists(path)) return("the file does not exist")
  if (file.access(path, mode = 4) != 0) return("the file cannot be read (no permission)")
  if (isTRUE(file.size(path) == 0)) return("the file has 0 bytes")
  tryCatch({
    con <- RSQLite::dbConnect(RSQLite::SQLite(), path, flags = RSQLite::SQLITE_RO)
    on.exit(RSQLite::dbDisconnect(con))
    absent <- setdiff(DB_REQUIRED_TABLES, RSQLite::dbListTables(con))
    if (length(absent) > 0) {
      return(sprintf("it has no %s table (the recording was probably stopped or copied before it was complete)",
                     paste(absent, collapse = ", ")))
    }
    ""
  }, error = function(e) conditionMessage(e))
}

#' The message shown next to each fly of a damaged .db file
#' @noRd
damaged_message <- function(reason) {
  sprintf("The .db file of this recording cannot be read: %s. Its flies were left out. %s", reason, DAMAGED_FIX)
}

#' Ethoscope name and date of a recording, from the path of its .db file (.../ETHOSCOPE_050/2026-06-22_15-35-14/x.db)
#' @noRd
db_recording <- function(path) {
  list(machine = basename(dirname(dirname(path))), date = substr(basename(dirname(path)), 1, 10))
}

#' The damaged .db files of a linked metadata, one row per file
#' @param linked linked metadata (all the flies, also those of the damaged files)
#' @param reasons why each file cannot be read, named by its path
#' @param remote the remote address of each .db file, named by its file name (see link_remote_ethoscope)
#' @return data.table with machine, date, path, remote (NA if not downloaded), reason and flies (how many were left out)
#' @noRd
damaged_files <- function(linked, reasons, remote = character(0)) {
  if (length(reasons) == 0) return(no_damaged_files())
  paths <- vapply(linked$file_info, function(x) as.character(x$path), character(1))
  out <- data.table::data.table(path = names(reasons), reason = unname(reasons))
  first <- match(out$path, paths)
  out[, `:=`(
    machine = as.character(linked$machine_name)[first], date = fly_date(linked)[first],
    flies = vapply(path, function(p) sum(paths == p), integer(1))
  )]
  out[, remote := unname(as.character(remote)[match(basename(path), names(remote))])]
  out[, .(machine, date, path, remote, reason, flies)][order(date, machine)]
}

#' An empty table of damaged files (see damaged_files)
#' @noRd
no_damaged_files <- function() {
  data.table::data.table(machine = character(), date = character(), path = character(), remote = character(),
                         reason = character(), flies = integer())
}

#' Title of the part of the warning about the damaged files
#' @noRd
damaged_title <- function(damaged) {
  n <- nrow(damaged)
  flies <- sum(damaged$flies)
  sprintf("%d recording%s cannot be read: %s %d fl%s %s left out. The other recordings are not affected.",
          n, if (n == 1) "" else "s", if (n == 1) "its" else "their", flies, if (flies == 1) "y" else "ies",
          if (flies == 1) "was" else "were")
}

#' The damaged files, as text for the log of the app
#' @noRd
damaged_log <- function(damaged) {
  paste(c(damaged_title(damaged), sprintf(
    "  %s, %s, %d fl%s left out: %s: %s%s", damaged$machine, damaged$date, damaged$flies,
    ifelse(damaged$flies == 1, "y", "ies"), damaged$reason, damaged$path,
    ifelse(is.na(damaged$remote), "", sprintf(" (remote file: %s)", damaged$remote))
  )), collapse = "\n")
}

#' Text for the log of the app about the damaged files and the recordings without snapshots
#' @noRd
recordings_log <- function(damaged = NULL, no_snapshots = NULL) {
  paste(c(
    if (!is.null(damaged) && nrow(damaged) > 0) damaged_log(damaged),
    if (!is.null(no_snapshots) && nrow(no_snapshots) > 0) snapshots_log(no_snapshots)
  ), collapse = "\n")
}

#' One file of a warning: name, problem, local and remote path
#' @noRd
recording_item <- function(machine, date, problem, path, remote) {
  known <- !is.na(remote)
  tags$li(
    tags$b(sprintf("%s, %s:", machine, date)), problem,
    tags$div(if (known) "Local copy: ", tags$code(path)),
    if (known) tags$div("Remote file: ", tags$code(remote))
  )
}

#' The warning about the damaged files and the recordings without snapshots, as shown in the app (NULL if none)
#' @noRd
recordings_warning <- function(damaged = NULL, no_snapshots = NULL) {
  has_damaged <- !is.null(damaged) && nrow(damaged) > 0
  has_snapshots <- !is.null(no_snapshots) && nrow(no_snapshots) > 0
  if (!has_damaged && !has_snapshots) return(NULL)
  tags$div(
    class = "fsl-snapshots-warning",
    if (has_damaged) tags$div(
      class = "fsl-damaged-files",
      tags$b(damaged_title(damaged)),
      tags$ul(lapply(seq_len(nrow(damaged)), function(i) {
        d <- damaged[i]
        recording_item(d$machine, d$date,
                       sprintf("%d fl%s left out; %s.", d$flies, if (d$flies == 1) "y" else "ies", d$reason),
                       d$path, d$remote)
      }))
    ),
    if (has_snapshots) snapshots_warning(no_snapshots, wrap = FALSE)
  )
}
