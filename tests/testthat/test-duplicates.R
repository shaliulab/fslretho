context("metadata rows of the same fly: the row whose recording started latest, or none (3.17.4)")

two_recordings <- data.table::data.table(machine_name = "ETHOSCOPE_031", date = "2026-12-14",
                                         start = as.POSIXct(c("2026-12-14 15:11:35", "2026-12-14 17:27:48"), tz = "UTC"))
one_recording <- two_recordings[2]

# the owner's case: flies registered in one sheet, swapped for others registered in another sheet, same ethoscope and
# day; here 2 ROIs per sheet. time: NULL (no time column) or the time of each sheet's rows
swap <- function(first_time = NULL, second_time = NULL) {
  m <- data.table::data.table(sheet = rep(c("high-res", "sleep-lines2"), each = 2), machine_name = "ETHOSCOPE_031",
                              date = "2026-12-14", region_id = as.character(c(1:2, 1:2)),
                              genotype = rep(c("iso31xmz19", "cacophony"), each = 2))
  if (!is.null(first_time) || !is.null(second_time)) m[, time := rep(c(first_time %||% NA, second_time %||% NA), each = 2)]
  m
}
resolve_both_orders <- function(m, recordings) {
  lapply(list(seq_len(nrow(m)), rev(seq_len(nrow(m)))), function(o) {
    r <- resolve_duplicates(m[o], recordings, labels = m$sheet[o])
    list(kept = m[o][r$keep], dropped = r$dropped)
  })
}

test_that("rows linked to different recordings: the row whose recording started latest is kept, in both orders", {
  for (r in resolve_both_orders(swap("15:11:35", "17:27:48"), two_recordings)) {
    expect_equal(r$kept$genotype, c("cacophony", "cacophony"))
    expect_equal(r$dropped$label, c("high-res", "high-res"))
    expect_equal(r$dropped$kept_label, c("sleep-lines2", "sleep-lines2"))
    expect_true(all(r$dropped$decided))
    expect_match(r$dropped$reason, "its recording started earlier \\(time 15:11:35: the recording started 15:11:35\\) than that of the row kept \\(time 17:27:48: the recording started 17:27:48\\)")
    expect_equal(r$dropped$recordings, c("15:11:35, 17:27:48", "15:11:35, 17:27:48"))
  }
  # whichever sheet has the later recording
  for (r in resolve_both_orders(swap("17:27:48", "15:11:35"), two_recordings)) expect_equal(r$kept$genotype, c("iso31xmz19", "iso31xmz19"))
})

test_that("two recordings: a row without a time is linked to the last recording of the day, so it wins over the first one", {
  for (r in resolve_both_orders(swap(first_time = "15:11:35"), two_recordings)) {
    expect_equal(r$kept$genotype, c("cacophony", "cacophony"))
    expect_match(r$dropped$reason, "than that of the row kept \\(no time: the last recording of the day, started 17:27:48\\)")
  }
})

test_that("rows linked to the same recording (no time column, as on 2026-12-14): none is kept, and the reason says so", {
  for (recordings in list(two_recordings, one_recording)) {
    for (r in resolve_both_orders(swap(), recordings)) {
      expect_equal(nrow(r$kept), 0)
      expect_equal(nrow(r$dropped), 4)
      expect_false(any(r$dropped$decided))
      expect_true(all(is.na(r$dropped$kept_label)))
      expect_match(r$dropped$reason, "cannot decide: high-res, sleep-lines2 are linked to the same recording \\(no time: the last recording of the day, started 17:27:48\\), so none is kept; add a time column")
    }
  }
  # the time of the last recording and no time: the same recording too
  for (r in resolve_both_orders(swap(second_time = "17:27:48"), two_recordings)) expect_equal(nrow(r$kept), 0)
})

test_that("one row linked and the other not: none is kept (one recording, rows that only differ by their time)", {
  # only the 17:27:48 recording: the rows of 15:11:35 have no recording
  for (r in resolve_both_orders(swap("15:11:35", "17:27:48"), one_recording)) {
    expect_equal(nrow(r$kept), 0)
    expect_false(any(r$dropped$decided))
    expect_match(r$dropped$reason, "cannot decide: sleep-lines2 linked to a recording but high-res not \\(time 15:11:35: no recording started then\\), so none is kept")
    expect_equal(r$dropped$recordings, rep("17:27:48", 4))
  }
})

test_that("no row linked: none is kept", {
  empty <- two_recordings[0]
  for (r in resolve_both_orders(swap(), empty)) {
    expect_equal(nrow(r$kept), 0)
    expect_match(r$dropped$reason, "none of the rows of this fly is linked to a recording")
    expect_equal(r$dropped$recordings, rep("none", 4))
  }
  expect_equal(sum(resolve_duplicates(swap())$keep), 0)
})

test_that("only the latest recording decides: two earlier rows on the same recording do not prevent keeping the latest", {
  m <- data.table::data.table(machine_name = "ETHOSCOPE_031", date = "2026-12-14", region_id = "1",
                              time = c("15:11:35", "15:11:35", "17:27:48"), genotype = c("a", "b", "c"))
  for (o in list(1:3, 3:1, c(2, 3, 1))) {
    r <- resolve_duplicates(m[o], two_recordings)
    expect_equal(m[o][r$keep]$genotype, "c")
  }
})

test_that("the key: ethoscope in any case and ROI as a number are the same fly; other ROIs, dates and ethoscopes are not", {
  rec <- data.table::data.table(machine_name = c("ETHOSCOPE_031", "ethoscope_031"), date = "2026-12-14",
                                start = as.POSIXct(c("2026-12-14 10:00:00", "2026-12-14 11:00:00"), tz = "UTC"))
  m <- data.table::data.table(machine_name = c("ETHOSCOPE_031", "ethoscope_031 ", "ETHOSCOPE_031", "ETHOSCOPE_032", "ETHOSCOPE_031"),
                              date = c("2026-12-14", "2026-12-14", "2026-12-15", "2026-12-14", "2026-12-14"),
                              region_id = c("1", "01", "1", "1", "2"),
                              time = c("10:00:00", "11:00:00", "09:00:00", "09:00:00", "09:00:00"))
  expect_equal(which(colliding_rows(m)), 1:2)
  r <- resolve_duplicates(m, rec)
  expect_equal(which(!r$keep), 1L)
  expect_equal(r$dropped$kept_row, 2L)
  # without region_id: one fly per ethoscope and day (rows 1, 2 and 5: the 09:00:00 row has no recording, so none is kept)
  r <- resolve_duplicates(m[, .(machine_name, date, time)], rec)
  expect_equal(which(!r$keep), c(1L, 2L, 5L))
  expect_true(all(is.na(r$dropped$region_id)))
  # no collisions: nothing left out
  expect_equal(nrow(resolve_duplicates(m[3:5], rec)$dropped), 0)
})

test_that("local_recordings finds the .db files of an ethoscope on a day in a result directory", {
  results <- tempfile("results")
  for (start in c("2026-12-14_15-11-35", "2026-12-14_17-27-48", "2026-12-13_10-00-00", "2026-12-14_18-00-00")) {
    dir <- file.path(results, "031aad", "ETHOSCOPE_031", start)
    dir.create(dir, recursive = TRUE)
    # a folder without its .db is not a recording scopr can link
    if (start != "2026-12-14_18-00-00") file.create(file.path(dir, paste0(start, "_031aad.db")))
  }
  rec <- local_recordings(results, data.table::data.table(machine_name = c("ETHOSCOPE_031", "ETHOSCOPE_031"), date = "2026-12-14"))
  expect_equal(sort(format(rec$start, "%H:%M:%S", tz = "UTC")), c("15:11:35", "17:27:48"))
  expect_equal(nrow(local_recordings(results, data.table::data.table(machine_name = "ETHOSCOPE_032", date = "2026-12-14"))), 0)
  expect_equal(nrow(local_recordings("", data.table::data.table(machine_name = "ETHOSCOPE_031", date = "2026-12-14"))), 0)
})

test_that("the notification lists the rows not loaded (no decision possible) and those left out for a later one", {
  undecided <- resolve_duplicates(swap(), one_recording, labels = c("high-res (iso31xmz19, row 2)", "high-res (iso31xmz19, row 3)",
                                                                     "sleep-lines2 (cacophony, row 5)", "sleep-lines2 (cacophony, row 6)"))
  html <- as.character(duplicates_message(undecided$dropped))
  for (s in c("4 metadata row(s) were NOT loaded", "it cannot be decided which one to keep", "high-res (iso31xmz19, row 2)",
              "sleep-lines2 (cacophony, row 6)", "ETHOSCOPE_031", "ROI 1", "ROI 2", "2026-12-14", "17:27:48",
              "Add a time column")) {
    expect_true(grepl(s, html, fixed = TRUE), info = s)
  }
  expect_false(grepl("is kept", gsub("none is kept", "", html), fixed = TRUE))
  decided <- resolve_duplicates(swap("15:11:35", "17:27:48"), two_recordings, labels = c("a1", "a2", "b1", "b2"))
  html <- as.character(duplicates_message(decided$dropped))
  expect_true(grepl("2 metadata row(s) describe a fly also described by another row: the row whose recording started latest is kept", html, fixed = TRUE))
  expect_false(grepl("NOT loaded", html, fixed = TRUE))
  expect_null(duplicates_message(decided$dropped[0]))
  expect_equal(nrow(dropped_for(decided$dropped, swap()[3])), 1)
})

test_that("the library keeps every row of a fly described twice; the Load tab decides", {
  dir <- tempfile("sheets"); dir.create(dir)
  a <- write_sheet(dir, "wb - high-res.csv", c("machine_name,date,region_id,reference_hour,genotype",
                                               sprintf("ETHOSCOPE_031,2026-12-14,%d,12,iso31xmz19", 1:2)))
  b <- write_sheet(dir, "wb - sleep-lines2.csv", c("machine_name,date,region_id,reference_hour,genotype",
                                                   sprintf("ETHOSCOPE_031,2026-12-14,%d,12,cacophony", 1:2)))
  for (order in list(c(a, b), c(b, a))) {
    r <- read_library(order)
    expect_equal(nrow(r$flies), 4)
    expect_equal(r$duplicated, 4L)
    expect_equal(sort(unique(r$flies$sheet)), c("high-res", "sleep-lines2"))
  }
})

test_that("the Load tab: rows are linked, the one whose recording started latest is used, or none, in both orders", {
  results <- tempfile("results")
  write_recording(results, "031aad", "ETHOSCOPE_031", "2026-12-14_15-11-35", 2)
  write_recording(results, "031aad", "ETHOSCOPE_031", "2026-12-14_17-27-48", 2)
  link_rows <- function(header, rows) {
    path <- tempfile(fileext = ".csv")
    writeLines(c(header, rows), path)
    suppressWarnings(link_dataset(path, "local", "", results, ""))
  }
  header <- "sheet,machine_name,date,region_id,reference_hour,genotype,time"
  timed <- c("high-res,ETHOSCOPE_031,2026-12-14,1,12,first,15:11:35", "sleep-lines2,ETHOSCOPE_031,2026-12-14,1,12,second,17:27:48",
             "high-res,ETHOSCOPE_031,2026-12-14,2,12,first,15:11:35", "sleep-lines2,ETHOSCOPE_031,2026-12-14,2,12,second,17:27:48")
  for (order in list(1:4, 4:1)) {
    res <- link_rows(header, timed[order])
    expect_equal(sort(as.character(res$linked$genotype)), c("second", "second"))
    files <- vapply(res$linked$file_info, function(x) basename(as.character(x$path)), character(1))
    expect_true(all(grepl("^2026-12-14_17-27-48", files)))
    expect_equal(nrow(res$duplicates), 2)
    expect_true(all(res$duplicates$decided))
    expect_true(all(grepl("^high-res \\(first, row [0-9]\\)$", res$duplicates$label)))
    left_out <- res$flies[status == "error"]
    expect_equal(nrow(left_out), 2)
    expect_true(all(grepl("Same fly \\(ethoscope, date and ROI\\) as row [0-9]+, which is used instead: its recording started earlier", left_out$message)))
  }
  # no time column: both go to the last recording of the day, nothing can be decided, nothing is loaded
  untimed <- sub(",[0-9:]+$", "", timed)
  for (order in list(1:4, 4:1)) {
    res <- link_rows(sub(",time$", "", header), untimed[order])
    expect_null(res$linked)
    expect_equal(nrow(res$duplicates), 4)
    expect_false(any(res$duplicates$decided))
    expect_equal(nrow(res$flies[status == "error"]), 4)
    expect_true(all(grepl("Same fly \\(ethoscope, date and ROI\\) as other rows, and none of them is used: cannot decide", res$flies$message)))
  }
  # only the first recording is wanted: its time links it there
  res <- link_rows(header, timed[1])
  expect_true(grepl("^2026-12-14_15-11-35", basename(as.character(res$linked$file_info[[1]]$path))))
  expect_null(res$duplicates)
})

# the same ethoscope fly in two flyhostel experiments, as in sleep-lines2 (2026-05/06): one row per experiment
two_experiments <- function(dates = c("2026-05-06", "2026-05-04"), ...) {
  m <- data.table::data.table(sheet = "sleep-lines2", machine_name = "ETHOSCOPE_008", date = "2026-05-03", region_id = "3",
                              genotype = "iso31", sex = "MAL", fly_no = "7", comment = c("ok", "NONE"),
                              flyhostel_date = dates, flyhostel_time = c("12-00-00", "11-00-00"), number_of_animals = "6",
                              basedir = c("/fh/b", "/fh/a"), framerate = "150")
  extra <- list(...)
  for (col in names(extra)) m[, (col) := extra[[col]]]
  m
}

test_that("the same fly in several flyhostel experiments: every flyhostel_date valid and different, the rest the same", {
  expect_equal(flyhostel_groups(two_experiments()), list(c(2L, 1L)))
  # the order of the rows does not matter: the group is in flyhostel_date order
  expect_equal(flyhostel_groups(two_experiments()[2:1]), list(1:2))
  # a column filled in one row only (NONE in the other) is not a disagreement
  expect_length(flyhostel_groups(two_experiments(wing = c("cut", "NONE"))), 1)
  # not when the flyhostel_date is the same, missing in one row, or not a date
  expect_length(flyhostel_groups(two_experiments(dates = c("2026-05-04", "2026-05-04"))), 0)
  expect_length(flyhostel_groups(two_experiments(dates = c("2026-05-04", "NONE"))), 0)
  expect_length(flyhostel_groups(two_experiments(dates = c("2026-05-04", "4/5/2026"))), 0)
  # nor when another column filled in both differs: another fly
  expect_length(flyhostel_groups(two_experiments(genotype = c("iso31", "cacophony"))), 0)
  expect_length(flyhostel_groups(two_experiments(fly_no = c("7", "8"))), 0)
  expect_length(flyhostel_groups(two_experiments(time = c("10:00:00", "11:00:00"))), 0)
  # no flyhostel_date column: never
  expect_length(flyhostel_groups(two_experiments()[, flyhostel_date := NULL]), 0)
})

test_that("the fly is kept once, with the flyhostel columns joined in flyhostel_date order", {
  m <- rbind(two_experiments(), two_experiments(region_id = "4"))
  r <- merge_flyhostel(m, labels = sprintf("row %d", 1:4))
  expect_equal(r$keep, c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(nrow(r$metadata), 2)
  f <- r$metadata[1]
  expect_equal(f$flyhostel_date, "2026-05-04; 2026-05-06")
  expect_equal(f$flyhostel_time, "11-00-00; 12-00-00")
  expect_equal(f$basedir, "/fh/a; /fh/b")
  # the same in every row: one value
  expect_equal(f$number_of_animals, "6")
  expect_equal(f$framerate, "150")
  expect_equal(f$comment, "ok")
  expect_equal(f$genotype, "iso31")
  expect_equal(r$merged$rows, c("row 2; row 1", "row 4; row 3"))
  expect_equal(r$merged$flyhostel_date, rep("2026-05-04; 2026-05-06", 2))
  # nothing to merge
  r <- merge_flyhostel(two_experiments(genotype = c("a", "b")))
  expect_null(r$merged)
  expect_equal(nrow(r$metadata), 2)
  # the info message
  html <- as.character(flyhostel_message(merge_flyhostel(m)$merged))
  expect_match(html, "2 flies of the ethoscopes are in several flyhostel experiments", fixed = TRUE)
  expect_match(html, "2026-05-04; 2026-05-06", fixed = TRUE)
})

test_that("the metadata check and the library do not count them as the same fly twice", {
  p <- check_metadata(two_experiments()[, reference_hour := "12"])
  expect_false(any(grepl("Several rows describe the same fly", p$problem)))
  p <- check_metadata(two_experiments(genotype = c("a", "b"))[, reference_hour := "12"])
  expect_true(any(grepl("Several rows describe the same fly", p$problem)))
  dir <- tempfile("sheets"); dir.create(dir)
  m <- two_experiments()[, `:=`(sheet = NULL, reference_hour = "12")]
  f <- write_sheet(dir, "wb - sleep-lines2.csv", c(paste(names(m), collapse = ","), apply(m, 1, paste, collapse = ",")))
  r <- read_library(f)
  expect_equal(nrow(r$flies), 2)
  expect_equal(r$duplicated, 0L)
})

test_that("the Load tab: the fly in two flyhostel experiments is linked once; a real collision is not", {
  results <- tempfile("results")
  write_recording(results, "008aad", "ETHOSCOPE_008", "2026-05-03_10-00-00", 4)
  # the recording has ROIs 1 and 2
  m <- rbind(two_experiments(region_id = "1"), two_experiments(region_id = "2", genotype = "orco", dates = c("2026-05-06", "NONE")))
  m[, reference_hour := "12"]
  path <- tempfile(fileext = ".csv")
  data.table::fwrite(m, path)
  res <- suppressWarnings(link_dataset(path, "local", "", results, ""))
  expect_equal(nrow(res$linked), 1)
  expect_equal(as.character(res$linked$region_id), "1")
  expect_equal(res$linked$flyhostel_date, "2026-05-04; 2026-05-06")
  expect_equal(res$same_fly$rows, "sleep-lines2 (iso31, row 3); sleep-lines2 (iso31, row 2)")
  # ROI 2: flyhostel_date in one row only, so the same fly twice, on the same recording: none used
  expect_equal(nrow(res$duplicates), 2)
  expect_false(any(res$duplicates$decided))
  expect_equal(res$flies[status == "error", sort(fsl_row)], 3:4)
})

test_that("the Load tab: a row that cannot be linked (no recording at its time) means none of the rows of its fly is used", {
  # only the second recording is in the results (e.g. the first was not copied there)
  results <- tempfile("results")
  write_recording(results, "031aad", "ETHOSCOPE_031", "2026-12-14_17-27-48", 2)
  path <- tempfile(fileext = ".csv")
  writeLines(c("sheet,machine_name,date,region_id,reference_hour,genotype,time",
               "high-res,ETHOSCOPE_031,2026-12-14,1,12,first,15:11:35", "sleep-lines2,ETHOSCOPE_031,2026-12-14,1,12,second,17:27:48",
               "sleep-lines2,ETHOSCOPE_031,2026-12-14,2,12,second,17:27:48"), path)
  res <- suppressWarnings(link_dataset(path, "local", "", results, ""))
  # ROI 2 has one row: linked
  expect_equal(as.integer(res$linked$region_id), 2L)
  expect_equal(nrow(res$duplicates), 2)
  expect_false(any(res$duplicates$decided))
  expect_match(res$duplicates$reason[1], "cannot decide: sleep-lines2 (second, row 3) linked to a recording but high-res (first, row 2) not (row 2:", fixed = TRUE)
  f <- res$flies[fsl_row %in% 1:2]
  expect_true(all(f$status == "error"))
  expect_true(all(grepl("none of them is used", f$message)))
})
