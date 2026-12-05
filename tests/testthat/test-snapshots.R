context("snapshot viewer")

shots <- function(n, every_s) {
  data.table::data.table(
    id = seq_len(n), t = (seq_len(n) - 1) * every_s * 1000,
    datetime = as.POSIXct("2026-11-05 19:25:00", tz = "GMT") + (seq_len(n) - 1) * every_s
  )
}

test_that("few snapshots are listed one by one", {
  b <- snapshot_blocks(shots(5, 300))
  expect_equal(b$block, 1:5)
  expect_length(snapshot_choices(b), 5)
})

test_that("long recordings are grouped in 10 minute blocks, including the last one", {
  b <- snapshot_blocks(shots(611, 300)) # a snapshot every 5 minutes for ~51 h
  expect_true(all(b[, .N, by = block]$N <= 2))
  expect_equal(sum(b[, .N, by = block]$N), 611)
  choices <- snapshot_choices(b)
  expect_equal(unname(choices[length(choices)]), as.character(max(b$block)))
  expect_match(names(choices)[1], "^2026-11-05 19:25 \\(2 shots\\)$")
})

test_that("the nearest snapshot is found in ZT time", {
  s <- shots(5, 300)
  # the recording started 2 h after ZT0
  offset <- 2 * 3600
  expect_equal(nearest_snapshot(s, offset + 610, offset)$id, 3)
  expect_equal(nearest_snapshot(s, 0, offset)$id, 1)
  expect_equal(nearest_snapshot(s, 1e6, offset)$id, 5)
})

# a jpeg header of a 1280 x 960 frame (SOI, then a SOF0 segment)
fake_jpeg <- as.raw(c(0xFF, 0xD8, 0xFF, 0xC0, 0x00, 0x11, 0x08, 0x03, 0xC0, 0x05, 0x00, rep(0, 20)))

test_that("the size of a jpeg in memory is read", {
  expect_equal(jpeg_size(fake_jpeg), c(1280, 960))
})

test_that("the snapshot preview shows the whole frame or only the ROI of the fly", {
  roi <- data.table::data.table(roi_value = 3, x = 155, y = 366, w = 378, h = 33)
  whole <- as.character(snapshot_preview(fake_jpeg, roi, crop = FALSE, width = 320))
  expect_match(whole, "width: 320px; height: 240px;", fixed = TRUE)
  expect_match(whole, 'viewBox="0 0 1280 960"', fixed = TRUE)
  cropped <- as.character(snapshot_preview(fake_jpeg, roi, crop = TRUE, width = 444, caption = "ZT 1"))
  # the ROI with a margin of one ROI height on each side: 444 x 99 pixels of the frame
  expect_match(cropped, "width: 444px; height: 99px;", fixed = TRUE)
  expect_match(cropped, 'viewBox="122 333 444 99"', fixed = TRUE)
  expect_match(cropped, "left: -122.0px; top: -333.0px; width: 1280.0px", fixed = TRUE)
  expect_match(cropped, "ZT 1")
  # without the ROI of the fly, the whole frame is shown
  expect_match(as.character(snapshot_preview(fake_jpeg, NULL, crop = TRUE)), "height: 240px;", fixed = TRUE)
})

# a small .db file: snapshots is the number of snapshots, or NULL for no table
write_db <- function(path, snapshots = NULL, wal = FALSE) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
  on.exit(RSQLite::dbDisconnect(con))
  if (wal) RSQLite::dbGetQuery(con, "PRAGMA journal_mode=WAL")
  RSQLite::dbExecute(con, "CREATE TABLE METADATA (field TEXT, value TEXT)")
  if (!is.null(snapshots)) {
    RSQLite::dbExecute(con, "CREATE TABLE IMG_SNAPSHOTS (id INTEGER, t INTEGER, img BLOB)")
    for (i in seq_len(snapshots)) RSQLite::dbExecute(con, sprintf("INSERT INTO IMG_SNAPSHOTS VALUES (%d, %d, x'00')", i, i * 1000))
  }
  path
}
linked_to <- function(paths, machine = "E_001", date = "2024-01-01") {
  data.table::data.table(machine_name = machine, date = date, file_info = lapply(paths, function(p) list(path = p, file = basename(p))))
}

test_that("a .db file has snapshots, an empty table, no table, or cannot be checked", {
  # a path with characters that mean something in an address
  folder <- file.path(tempfile("db"), "a b#1%20?")
  path <- function(x) file.path(folder, x)
  write_db(path("rows.db"), 2)
  write_db(path("empty.db"), 0)
  write_db(path("none.db"))
  write_db(path("wal.db"), 1, wal = TRUE)
  writeLines(rep("this is not a database", 100), path("text.db"))
  file.create(path("zero.db"))
  files <- list.files(folder, full.names = TRUE)
  before <- list(tools::md5sum(files), file.mtime(files))
  status <- function(x) snapshots_status(path(x))$status
  expect_equal(status("rows.db"), "ok")
  expect_equal(status("wal.db"), "ok")
  expect_equal(status("empty.db"), "empty")
  expect_equal(status("none.db"), "missing")
  for (x in c("text.db", "zero.db", "not_there.db")) expect_equal(status(x), "unchecked")
  expect_match(snapshots_status(path("text.db"))$detail, "not a database")
  # nothing is created, modified or left beside the files
  expect_equal(list.files(folder, full.names = TRUE), files)
  expect_equal(list(tools::md5sum(files), file.mtime(files)), before)

  # without snapshots in the file, but with data not written to it yet
  writeLines("data", path("none.db-wal"))
  expect_equal(status("none.db"), "unchecked")
  # a file that changes is checked again
  unlink(path("empty.db"))
  write_db(path("empty.db"), 1)
  expect_equal(status("empty.db"), "ok")
})

test_that("every file is checked once, and one warning lists all of them", {
  dir <- tempfile("db")
  good <- write_db(file.path(dir, "good.db"), 1)
  empty <- write_db(file.path(dir, "empty.db"), 0)
  none <- write_db(file.path(dir, "none.db"))
  bad <- file.path(dir, "bad.db")
  writeLines(rep("this is not a database", 100), bad)
  linked <- rbind(
    linked_to(rep(bad, 2), "E_004", "2024-01-01"), linked_to(rep(good, 3), "E_001"), linked_to(rep(none, 20), "E_003", "2024-01-03"),
    linked_to(rep(empty, 2), "E_002", "2024-01-02"), linked_to(file.path(dir, "monitor.txt"), "M064")
  )
  checked <- character(0)
  real <- list(good = "ok", empty = "empty", none = "missing", bad = "unchecked")
  testthat::with_mock(
    snapshots_status = function(dbfile) {
      checked <<- c(checked, dbfile)
      list(status = real[[tools::file_path_sans_ext(basename(dbfile))]], detail = "")
    },
    files_without_snapshots(linked),
    .env = "fslretho"
  )
  expect_equal(sort(checked), sort(c(good, empty, none, bad)))

  out <- files_without_snapshots(linked, c(none.db = "http://host/none.db"))
  expect_equal(out$path, c(empty, none, bad))
  expect_equal(out$machine, c("E_002", "E_003", "E_004"))
  expect_equal(out$date, c("2024-01-02", "2024-01-03", "2024-01-01"))
  expect_equal(out$remote, c(NA, "http://host/none.db", NA))
  expect_equal(snapshots_title(out), "2 recordings have no snapshots (IMG_SNAPSHOTS). 1 recording could not be checked for snapshots.")
  html <- as.character(snapshots_warning(out))
  for (text in c("E_002, 2024-01-02", "the table IMG_SNAPSHOTS is empty", "no table IMG_SNAPSHOTS", "could not be checked: ",
                 "Local copy", "http://host/none.db", empty, none, bad)) expect_match(html, text, fixed = TRUE)
  expect_equal(length(strsplit(snapshots_log(out), "\n")[[1]]), 4)
  expect_equal(snapshots_title(out[3]), "1 recording could not be checked for snapshots.")
  expect_equal(nrow(files_without_snapshots(linked_to(good))), 0)
})

test_that("linking warns about recordings without snapshots, with the same flies as before", {
  results <- tempfile("results")
  write_recording(results, "001aaa", "E_001", "2024-01-01_10-00-00", 2)
  write_recording(results, "002bbb", "E_002", "2024-01-01_10-00-00", 2)
  db <- list.files(results, pattern = "\\.db$", recursive = TRUE, full.names = TRUE)
  con <- RSQLite::dbConnect(RSQLite::SQLite(), db[2])
  RSQLite::dbExecute(con, "CREATE TABLE IMG_SNAPSHOTS (id INTEGER, t INTEGER, img BLOB)")
  RSQLite::dbExecute(con, "INSERT INTO IMG_SNAPSHOTS VALUES (1, 1000, x'00')")
  RSQLite::dbDisconnect(con)
  path <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour", "E_001,2024-01-01,1,7", "E_001,2024-01-01,2,7", "E_002,2024-01-01,1,7"), path)
  link <- function() link_dataset(path, "local", "", results, "")
  res <- link()
  expect_equal(nrow(res$no_snapshots), 1)
  expect_equal(res$no_snapshots$status, "missing")
  expect_equal(normalizePath(res$no_snapshots$path), normalizePath(db[1]))
  expect_equal(res$flies$status, rep("ok", 3))
  # the check itself fails: the flies are linked as without it
  failed <- testthat::with_mock(files_without_snapshots = function(...) stop("no"), suppressMessages(link()), .env = "fslretho")
  expect_null(failed$no_snapshots)
  expect_equal(failed$flies, res$flies)
  expect_equal(failed$linked, res$linked)

  # the app writes it to its log
  shown <- capture_messages(testServer(
    loadDataServer, args = list(reload = reactive(0), params = reactive(list()), parent_session = NULL), {
      session$setInputs(metadata = list(name = "metadata.csv", datapath = path), result_dir = results, source = "local")
      session$setInputs(link = 1)
    }
  ))
  expect_true(any(grepl("1 recording has no snapshots", shown) & grepl("E_001, 2024-01-01, no table IMG_SNAPSHOTS", shown) & grepl(basename(db[1]), shown)))

  # a recording that cannot be read does not stop the others, and is listed with the damaged files (see test-damaged.R)
  writeLines(rep("this is not a database", 100), db[1])
  res <- suppressWarnings(link())
  expect_equal(nrow(res$no_snapshots), 0)
  expect_equal(res$damaged$machine, "E_001")
  expect_equal(res$flies[machine == "E_002", status], "ok")

  # DAM data has no snapshots to check
  dam <- tempfile(fileext = ".csv")
  writeLines(c("file,start_datetime,stop_datetime,region_id", "M064.txt,2017-07-01 08:00:00,2017-07-03,1"), dam)
  expect_null(link_dataset(dam, "local", "", "", damr::damr_example_dir())$no_snapshots)
})
