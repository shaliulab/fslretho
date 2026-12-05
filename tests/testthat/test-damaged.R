context("damaged .db files")

# Recordings of 2 flies each: E_001 and E_002 are good, the others are damaged as said by their name
damaged_results <- function() {
  results <- tempfile("results")
  machines <- c("E_001", "E_002", "E_003", "E_004", "E_005", "E_006", "E_007")
  for (i in seq_along(machines)) {
    write_recording(results, sprintf("%03daaa", i), machines[i], "2024-01-01_10-00-00", 30)
  }
  db <- stats::setNames(list.files(results, pattern = "\\.db$", recursive = TRUE, full.names = TRUE), machines)
  # malformed: not a database
  writeLines(rep("this is not a database", 100), db[["E_003"]])
  # 0 bytes
  file.create(db[["E_004"]])
  # cut short: the first half of a good file
  bytes <- readBin(db[["E_005"]], "raw", file.size(db[["E_005"]]))
  writeBin(bytes[seq_len(length(bytes) %/% 2)], db[["E_005"]])
  # without the table of the variables, which scopr needs to load it
  con <- RSQLite::dbConnect(RSQLite::SQLite(), db[["E_006"]])
  RSQLite::dbExecute(con, "DROP TABLE VAR_MAP")
  RSQLite::dbDisconnect(con)
  # without its ROI_MAP: the recording was stopped before it was complete
  con <- RSQLite::dbConnect(RSQLite::SQLite(), db[["E_007"]])
  RSQLite::dbExecute(con, "DROP TABLE ROI_MAP")
  RSQLite::dbDisconnect(con)
  list(dir = results, db = db, machines = machines)
}

damaged_metadata <- function(machines) {
  path <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour",
               sprintf("%s,2024-01-01,%d,7", rep(machines, each = 2), rep(1:2, length(machines)))), path)
  path
}

load_params <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
                    FUN = unname(ANNOTATIONS["sleep annotation"]))

test_that("a damaged .db file only leaves out the flies of its recording", {
  r <- damaged_results()
  res <- suppressWarnings(link_dataset(damaged_metadata(r$machines), "local", "", r$dir, ""))
  good <- c("E_001", "E_002")
  expect_equal(res$flies[machine %in% good, status], rep("ok", 4))
  expect_true(all(res$flies[machine %in% good, rows] > 0))
  expect_equal(res$flies[!machine %in% good, status], rep("error", 10))
  expect_true(all(grepl("^The .db file of this recording cannot be read", res$flies[!machine %in% good, message])))
  expect_equal(sort(as.character(res$linked$machine_name)), rep(good, each = 2))

  # one row per damaged file, with how many flies were left out and why
  d <- res$damaged
  expect_equal(d$machine, c("E_003", "E_004", "E_005", "E_006", "E_007"))
  expect_equal(d$date, rep("2024-01-01", 5))
  expect_equal(d$flies, rep(2L, 5))
  expect_equal(normalizePath(d$path), unname(normalizePath(r$db[d$machine])))
  expect_match(d$reason[d$machine == "E_003"], "not a database")
  expect_equal(d$reason[d$machine == "E_004"], "the file has 0 bytes")
  expect_match(d$reason[d$machine == "E_005"], "malformed")
  expect_match(d$reason[d$machine == "E_006"], "it has no VAR_MAP table")
  expect_match(d$reason[d$machine == "E_007"], "it has no ROI_MAP table")
  # they are not listed again as without snapshots
  expect_false(any(res$no_snapshots$path %in% d$path))
  expect_equal(nrow(res$no_snapshots), 2)

  # one warning, with the damaged files and then the recordings without snapshots; also in the log
  html <- as.character(recordings_warning(res$damaged, res$no_snapshots))
  expect_match(html, "5 recordings cannot be read: their 10 flies were left out.", fixed = TRUE)
  expect_match(html, "E_005, 2024-01-01:", fixed = TRUE)
  expect_match(html, "2 flies left out; the file has 0 bytes.", fixed = TRUE)
  expect_match(html, "2 recordings have no snapshots", fixed = TRUE)
  for (p in d$path) expect_match(html, p, fixed = TRUE)
  log <- strsplit(recordings_log(res$damaged, res$no_snapshots), "\n")[[1]]
  expect_equal(length(log), 1 + 5 + 1 + 2)
  expect_match(log[3], "E_004, 2024-01-01, 2 flies left out: the file has 0 bytes: ", fixed = TRUE)

  # the good flies load as when they are alone
  loaded <- suppressWarnings(load_linked(res$linked, res$monitor, load_params))
  alone <- suppressWarnings(link_dataset(damaged_metadata(good), "local", "", r$dir, ""))
  expect_equal(alone$flies, res$flies[machine %in% good])
  expect_equal(nrow(alone$damaged), 0)
  expect_equal(loaded$data, suppressWarnings(load_linked(alone$linked, alone$monitor, load_params))$data)
  expect_equal(nrow(loaded$damaged), 0)
})

test_that("linking only damaged files explains it, without stopping", {
  r <- damaged_results()
  res <- suppressWarnings(link_dataset(damaged_metadata(c("E_003", "E_004")), "local", "", r$dir, ""))
  expect_null(res$linked)
  expect_equal(res$title, "None of the flies in the metadata can be loaded: the reason is given for each row")
  expect_equal(res$flies$status, rep("error", 4))
  expect_equal(res$damaged$machine, c("E_003", "E_004"))
})

test_that("a file damaged after linking only leaves out its own flies when loading", {
  r <- damaged_results()
  res <- suppressWarnings(link_dataset(damaged_metadata(c("E_001", "E_002")), "local", "", r$dir, ""))
  writeLines(rep("this is not a database", 100), r$db[["E_002"]])
  out <- suppressMessages(suppressWarnings(load_linked(res$linked, res$monitor, load_params)))
  expect_equal(sort(unique(as.character(behavr::meta(out$data)$machine_name))), "E_001")
  expect_equal(out$damaged$machine, "E_002")
  expect_equal(out$damaged$flies, 2L)
  expect_length(out$not_loaded, 0)
  flies <- flies_after_load(res$flies, out)
  expect_equal(flies[machine == "E_001", status], rep("loaded", 2))
  expect_equal(flies[machine == "E_002", status], rep("error", 2))
  expect_match(flies[machine == "E_002", message][1], "cannot be read")
  # when every file is damaged, the error says which and why
  writeLines(rep("this is not a database", 100), r$db[["E_001"]])
  expect_error(suppressMessages(suppressWarnings(load_linked(res$linked, res$monitor, load_params))), "none of the .db files could be read")
})

test_that("the app shows the damaged files in the warning and its log", {
  r <- damaged_results()
  path <- damaged_metadata(c("E_001", "E_004"))
  shown <- capture_messages(testServer(
    loadDataServer, args = list(reload = reactive(0), params = reactive(list()), parent_session = NULL), {
      session$setInputs(metadata = list(name = "metadata.csv", datapath = path), result_dir = r$dir, source = "local")
      session$setInputs(link = 1)
      expect_equal(linked()$flies[machine == "E_001", status], rep("ok", 2))
      expect_equal(linked()$damaged$machine, "E_004")
    }
  ))
  expect_true(any(grepl("1 recording cannot be read: its 2 flies were left out", shown) &
                    grepl("E_004, 2024-01-01, 2 flies left out: the file has 0 bytes: ", shown, fixed = TRUE)))
})

test_that("a file that cannot be downloaded only leaves out its own flies", {
  r <- damaged_results()
  remote <- tempfile("remote")
  dir.create(remote)
  file.copy(file.path(r$dir, "001aaa"), remote, recursive = TRUE)
  file.copy(file.path(r$dir, "002aaa"), remote, recursive = TRUE)
  local <- tempfile("local")
  dir.create(local)
  # E_002 fails to download: with no copy here, and with an old copy here
  fake_download <- function(url, destfile) {
    if (grepl("E_002|002aaa", url)) stop("HTTP error 503")
    file.copy(url, destfile)
  }
  index <- file.path(remote, "index.txt")
  writeLines(sub(paste0("^", remote, "/"), "", list.files(remote, pattern = "\\.db$", recursive = TRUE, full.names = TRUE)), index)
  link <- function() {
    testthat::with_mock(
      download_db = fake_download,
      remote_file_size = function(url) file.size(url),
      fslretho_conf = function() list(remote_results = list(index_file = "index.txt")),
      suppressMessages(suppressWarnings(link_dataset(damaged_metadata(c("E_001", "E_002")), "remote", remote, local, ""))),
      .env = "fslretho"
    )
  }
  res <- link()
  expect_equal(res$flies[machine == "E_001", status], rep("ok", 2))
  expect_equal(res$flies[machine == "E_002" | is.na(id), status], rep("error", 2))
  expect_equal(res$damaged$machine, "E_002")
  expect_equal(res$damaged$flies, 2L)
  expect_match(res$damaged$reason, "could not be downloaded (HTTP error 503)", fixed = TRUE)
  expect_match(res$note, "1 could not be downloaded")

  # an old copy here (shorter than the remote file) is not used
  write_recording(local, "002aaa", "E_002", "2024-01-01_10-00-00", 2)
  res <- link()
  expect_equal(res$flies[machine == "E_002", status], rep("error", 2))
  expect_equal(res$damaged$machine, "E_002")
  expect_equal(dirname(dirname(dirname(dirname(res$damaged$remote)))), remote)
  expect_equal(nrow(res$linked), 2)
})
