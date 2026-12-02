# Ethoscope databases on another computer ----
#
# remote_results$path (see FSLRethoConfiguration) is one result folder, or several, each served over
# http(s)/ftp with an index of its .db files. The indexes are merged into one list of recordings, and each
# recording is downloaded from the folder it was found in.
#
# A recording is identified by its ethoscope and the date and time it started (as in scopr). When more than one
# folder has the same recording, the copy of the first folder (in the order configured) is used.

#' The remote result folders, from the configuration or from the Load tab
#' @param x character: one or several addresses, also as one text with an address per line
#' @return character, one address per folder, without repeated folders or trailing slashes
#' @noRd
remote_folders <- function(x) {
  x <- trimws(unlist(strsplit(as.character(unlist(x)), "[\r\n]+")))
  x <- sub("/+$", "", x)
  unique(x[nzchar(x)])
}

#' Read the index of a remote result folder
#' @return data.table with folder, machine_name, date, time, relative (path of the .db file in the folder)
#' and size (bytes; NA if the index has no sizes). Stops if the index cannot be read or lists no recordings.
#' @noRd
read_remote_index <- function(folder, index_file) {
  url <- paste(folder, index_file, sep = "/")
  local <- tempfile(fileext = ".txt")
  on.exit(unlink(local))
  if (grepl("^[a-z]+://", folder)) {
    tryCatch(
      suppressWarnings(utils::download.file(url, local, mode = "wb", method = "libcurl", quiet = TRUE)),
      error = function(e) stop("its index ", url, " could not be downloaded", call. = FALSE)
    )
  } else if (!file.copy(url, local)) {
    stop("its index ", url, " could not be read", call. = FALSE)
  }
  lines <- if (file.size(local) > 0) {
    tryCatch(data.table::fread(file = local, header = FALSE, sep = ",", fill = TRUE, colClasses = "character"),
             error = function(e) NULL)
  }
  paths <- if (is.null(lines) || nrow(lines) == 0) character(0) else lines$V1
  fields <- strsplit(paths, "/")
  # machine_id/machine_name/date_time/file.db; anything else is not a recording, nor are hidden files and folders
  # (e.g. of an interrupted copy)
  valid <- lengths(fields) == 4 & grepl("\\.db$", paths) & !grepl("(^|/)\\.", paths)
  valid[valid] <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{2}-[0-9]{2}-[0-9]{2}$", vapply(fields[valid], `[`, "", 3))
  if (!any(valid)) stop("its index ", url, " lists no recordings", call. = FALSE)
  start <- vapply(fields[valid], `[`, "", 3)
  data.table::data.table(
    folder = folder,
    machine_name = vapply(fields[valid], `[`, "", 2),
    date = substr(start, 1, 10),
    time = gsub("-", ":", substr(start, 12, 19)),
    relative = paths[valid],
    size = if ("V2" %in% names(lines)) suppressWarnings(as.numeric(lines$V2[valid])) else NA_real_
  )
}

#' List the recordings of one or several remote result folders
#' @param folders see remote_folders
#' @param index_file name of the index of each folder
#' @return list with
#' * files: one row per .db file (see read_remote_index), each recording from the first folder that has it
#' * copies: the recordings left out because a previous folder has them, with used_folder and used_size
#' * unreachable: data.table with folder and reason, for the folders that could not be read
#' @noRd
remote_database <- function(folders, index_file) {
  folders <- remote_folders(folders)
  read <- lapply(folders, function(f) tryCatch(read_remote_index(f, index_file), error = conditionMessage))
  failed <- vapply(read, is.character, logical(1))
  unreachable <- data.table::data.table(folder = folders[failed], reason = as.character(unlist(read[failed])))
  files <- data.table::rbindlist(read[!failed])
  if (nrow(files) == 0) return(list(folders = folders, files = files, copies = files, unreachable = unreachable))

  files[, used_folder := folder[1], by = .(machine_name, date, time)]
  # (if a folder has several files for a recording, scopr uses the last one)
  files[, used_size := utils::tail(size[folder == used_folder], 1), by = .(machine_name, date, time)]
  copies <- files[folder != used_folder]
  files <- files[folder == used_folder]
  files[, c("used_folder", "used_size") := NULL]
  list(folders = folders, files = files, copies = copies, unreachable = unreachable)
}

#' Find the recording of each row of a metadata in a remote database
#' @param metadata typed metadata (see coerce_metadata)
#' @param database see remote_database
#' @return the metadata as returned by scopr:::build_query (without date and time), where path is the address
#' of the .db file in its remote folder
#' @noRd
find_remote_recordings <- function(metadata, database) {
  # scopr matches the metadata to the index of one folder: give it the merged index
  dir <- tempfile("remote_index")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  data.table::fwrite(database$files[, .(relative, 0)], file.path(dir, "index.txt"), col.names = FALSE)
  found <- suppressMessages(scopr:::build_query(result_dir = dir, query = metadata, index_file = "index.txt"))
  relative <- substring(found$path, nchar(dir) + 2)
  found[, path := paste(database$files$folder[match(relative, database$files$relative)], relative, sep = "/")]
  found[]
}

#' Size of a remote file, from the Content-Length of an HTTP HEAD request (NA if unknown)
#' @noRd
remote_file_size <- function(url) {
  headers <- tryCatch(curlGetHeaders(url), error = function(e) character(0))
  size <- sub("(?i)^content-length:\\s*", "", grep("(?i)^content-length:", headers, value = TRUE, perl = TRUE), perl = TRUE)
  if (length(size) == 0) NA_real_ else as.numeric(trimws(size[length(size)]))
}

#' Link ethoscope metadata to a remote database, downloading the .db files that are needed
#'
#' The .db files are copied to result_dir with the same folder structure, and only downloaded when they are
#' missing or their size differs from the remote file. The size is asked to the server rather than
#' read from the index, which is out of date for recordings that are still running.
#'
#' All the remote folders are downloaded into the same result_dir. The path of a .db file in a folder has
#' the ethoscope and the date and time of the recording, so two folders only share a local path if they have the
#' same recording, and only one of them is ever used for it (see remote_database). The exception is when the
#' folder usually used cannot be read: the copy of the next folder is then downloaded only if there is no local file,
#' so that it does not replace the file downloaded from the first one.
#' @param database see remote_database
#' @return list with linked (the linked metadata), note (what was downloaded) and failed (data.table with the
#' fsl_row of the metadata rows whose recording could not be downloaded, and the reason)
#' @noRd
link_remote_ethoscope <- function(metadata, database, result_dir, progress_file = NULL) {
  if (file.access(result_dir, mode = 2) != 0) {
    stop(sprintf("the local result folder '%s' is not writable, so the .db files cannot be downloaded into it", result_dir))
  }
  old <- options(timeout = 3600)
  on.exit(options(old))
  first_unreachable <- min(c(Inf, match(database$unreachable$folder, database$folders)))

  # .fsl_date: the date of the metadata, see link_ethoscope_keep_date
  metadata <- data.table::copy(data.table::as.data.table(metadata))[, .fsl_date := date]
  found <- find_remote_recordings(metadata, database)
  # the .db files needed, and what was done with each: downloaded, current (the local file was up to date), kept or failed
  files <- data.table::copy(database$files[, .(url = paste(folder, relative, sep = "/"), folder, relative)])[url %in% found$path]
  files[, `:=`(action = "current", reason = "")]
  for (i in seq_len(nrow(files))) {
    folder <- files$folder[i]
    url <- files$url[i]
    local <- file.path(result_dir, files$relative[i])
    remote_size <- remote_file_size(url)
    local_size <- if (file.exists(local)) file.size(local) else NA
    if (!is.na(local_size) && !is.na(remote_size) && local_size == remote_size) next
    if (!is.na(local_size) && match(folder, database$folders) > first_unreachable) {
      files[i, action := "kept"]
      next
    }
    report_progress(
      progress_file, sprintf("Downloading %s (%d of %d)", basename(local), i, nrow(files)),
      detail = if (is.na(remote_size)) NULL else sprintf("%.0f MB from %s", remote_size / 1e6, folder),
      value = (i - 1) / nrow(files)
    )
    error <- tryCatch({ download_db(url, local); NULL }, error = conditionMessage)
    if (is.null(error)) files[i, action := "downloaded"] else files[i, `:=`(action = "failed", reason = error)]
  }

  used <- files[match(found$path, url)]
  # link the files found above, not those that scopr would find in result_dir
  found[, path := paste(result_dir, used$relative, sep = "/")]
  bad <- used$action == "failed"
  failed <- data.table::data.table(
    fsl_row = found$fsl_row[bad],
    message = sprintf("Its recording could not be downloaded from %s: %s.", used$folder[bad], used$reason[bad])
  )
  found <- found[!bad]
  linked <- NULL
  if (nrow(found) > 0) {
    linked <- scopr::link_ethoscope_metadata(found)
    linked[, date := .fsl_date]
    linked[, .fsl_date := NULL]
  }
  list(linked = linked[], failed = failed, note = describe_downloads(files))
}

#' Download a .db file, replacing the local file only once it is complete
#' @noRd
download_db <- function(url, local) {
  dir.create(dirname(local), recursive = TRUE, showWarnings = FALSE)
  # unique temporary name: two users may download the same file at the same time
  tmp <- tempfile(pattern = basename(local), tmpdir = dirname(local), fileext = ".part")
  on.exit(unlink(tmp))
  utils::download.file(url, tmp, mode = "wb", method = "libcurl", quiet = TRUE)
  if (!file.rename(tmp, local)) stop("could not write ", local)
}

#' Summary of what link_remote_ethoscope did
#' @param files data.table with folder and action (downloaded, current, kept or failed) of each .db file
#' @noRd
describe_downloads <- function(files) {
  downloaded <- files[action == "downloaded", .N, by = folder]
  n <- function(a) sum(files$action == a)
  parts <- c(
    if (nrow(downloaded) == 0) "0 downloaded" else sprintf("%d downloaded from %s", downloaded$N, downloaded$folder),
    sprintf("%d already up to date", n("current")),
    if (n("kept") > 0) sprintf("%d kept as they were (the folder they usually come from could not be read)", n("kept")),
    if (n("failed") > 0) sprintf("%d could not be downloaded", n("failed"))
  )
  sprintf("%d .db file(s) needed: %s", nrow(files), paste(parts, collapse = ", "))
}
