context("alignment on the SD")

gmt <- function(x) as.numeric(as.POSIXct(x, tz = "GMT"))

# A recording (.db) with an SD schedule, and only the last frame of one ROI
fake_recording <- function(start, sd = NULL, hours = 70, class = NULL, machine = "ETHOSCOPE_001") {
  dir <- tempfile("rec")
  dir.create(dir)
  path <- file.path(dir, paste0(format(as.POSIXct(start, tz = "GMT"), "%Y-%m-%d_%H-%M-%S"), "_001", sub(".*_", "", machine), ".db"))
  if (is.null(class)) class <- if (is.null(sd)) "DefaultStimulator" else "RobustSleepDepriver"
  kwargs <- if (is.null(sd)) "{}" else sprintf("{'date_range': '%s'}", sd)
  options <- sprintf("{'interactor': {'possible_classes': [<class 'ethoscope.stimulators.%s'>], 'class': <class 'ethoscope.stimulators.%s'>, 'kwargs': %s, 'args': ()}}",
                     class, class, kwargs)
  con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
  on.exit(RSQLite::dbDisconnect(con))
  RSQLite::dbWriteTable(con, "METADATA", data.frame(
    field = c("machine_id", "machine_name", "date_time", "frame_width", "frame_height", "selected_options"),
    # the recordings start at a fraction of a second
    value = c("001", machine, sprintf("%.4f", gmt(start) + 0.6), "1280", "960", options)
  ))
  RSQLite::dbWriteTable(con, "ROI_1", data.frame(id = 1:2, t = c(0, hours * 3600 * 1000)))
  path
}

# Scored flies, one per recording, with a row every 30 min since the start of the recording
fake_data <- function(paths, reference_hour = 7, date = substr(basename(paths), 1, 10), hours = 70, simplified = TRUE) {
  n <- length(paths)
  reference_hour <- rep_len(reference_hour, n)
  ids <- sprintf("fly%02d", seq_len(n))
  meta <- data.table::data.table(id = ids, machine_name = paste0("M", seq_len(n)), date = date, reference_hour = reference_hour)
  if (simplified) meta[, file_info := paths] else meta[, file_info := lapply(paths, function(p) list(path = p, file = basename(p)))]
  d <- data.table::rbindlist(lapply(seq_len(n), function(i) {
    start <- as.POSIXct(substr(basename(paths[i]), 1, 19), format = "%Y-%m-%d_%H-%M-%S", tz = "GMT")
    zt <- scopr::get_ms_after_ref(list(date_time = start), reference_hour[i]) / 1000
    data.table::data.table(id = ids[i], t = zt + seq(0, hours * 3600, 1800), asleep = TRUE)
  }))
  d[, row := .I]
  data.table::setkey(d, id)
  data.table::setkey(meta, id)
  behavr::setbehavr(d, meta)
  d
}

shifts <- function(d) behavr::meta(d)$sd_shift_days
report <- function(d) attr(d, "sd_alignment")

# 2 nights before the SD (ZT60), as the recordings of 2023-04-14 of the experiment it was made for
two_nights <- function(...) fake_recording("2023-04-14 09:37:12", "2023-04-16 19:00:00 > 2023-04-17 07:00:00", ...)
# 1 night before the SD (ZT36), started 3 days later
one_night <- function(...) fake_recording("2023-04-17 13:09:10", "2023-04-18 19:00:00 > 2023-04-19 07:00:00", ...)

test_that("recordings with more nights are moved earlier by whole days, and lose the data before the new ZT0", {
  d <- fake_data(c(two_nights(), one_night()))
  a <- align_sd_nights(d, 1)
  expect_equal(shifts(a), c(1, 0))
  expect_equal(report(a)$nights_before, c(2, 1))
  expect_equal(report(a)$t_sd / 3600, c(60, 36))
  # the same rows since ZT24, one day earlier
  expect_equal(as.data.frame(a[id == "fly01", .(t, row)]), as.data.frame(d[id == "fly01" & t >= 86400, .(t = t - 86400, row)]))
  expect_gte(min(a$t), 0)
  expect_equal(a[id == "fly02", t], d[id == "fly02", t])
  expect_equal(report(a)$hours_dropped, c(24 - min(d[id == "fly01", t]) / 3600, 0))
  # the input is not modified
  expect_false("sd_shift_days" %in% names(behavr::meta(d)))
})

test_that("recordings with fewer nights are moved later, without dropping data", {
  d <- fake_data(c(two_nights(), one_night()))
  a <- align_sd_nights(d, 2)
  expect_equal(shifts(a), c(0, -1))
  expect_equal(nrow(a), nrow(d))
  expect_equal(a[id == "fly02", t], d[id == "fly02", t + 86400])
  w <- alignment_warnings(report(a))
  expect_length(w, 1)
  expect_match(w, "Fewer than 2 normal night(s) before the SD: M2 2023-04-17", fixed = TRUE)
  expect_equal(shifts(align_sd_nights(d, 0)), c(2, 1))
})

test_that("the nights are counted from the reference hour of each fly, also when the SD starts at lights on", {
  # SD from ZT24 exactly: it is after the first night
  path <- fake_recording("2023-04-14 09:37:12", "2023-04-15 07:00:00 > 2023-04-15 19:00:00")
  d <- fake_data(c(path, path, path), reference_hour = c(7, 8, 6.5))
  expect_equal(report(align_sd_nights(d, 1))$nights_before, c(1, 0, 1))
  # whatever the second the recording starts at
  for (s in c(1, 7, 13, 29, 41, 59)) {
    path <- fake_recording(sprintf("2023-04-14 09:37:%02d", s), "2023-04-16 07:00:00 > 2023-04-16 19:00:00")
    expect_equal(report(align_sd_nights(fake_data(path), 2))$nights_before, 2)
  }
})

test_that("the first of several SD is used, not its end nor its duration", {
  path <- fake_recording("2023-04-14 09:37:12",
                         "2023-04-16 19:00:00 > 2023-04-17 07:00:00,2023-04-15 19:00:00 > 2023-04-16 23:00:00")
  expect_equal(report(align_sd_nights(fake_data(path), 1))$t_sd / 3600, 36)
})

test_that("controls follow the SD recordings of the same date", {
  control <- function(start) fake_recording(start, machine = "ETHOSCOPE_049")
  d <- fake_data(c(two_nights(), control("2023-04-14 10:41:00"), one_night(), control("2023-04-17 13:10:00")))
  a <- align_sd_nights(d, 1)
  expect_equal(shifts(a), c(1, 1, 0, 0))
  expect_equal(report(a)$follows, c("", "M1 2023-04-14", "", "M3 2023-04-17"))
  expect_equal(a[id == "fly02", t], d[id == "fly02" & t >= 86400, t - 86400])
  expect_length(alignment_warnings(report(a)), 0)
  expect_match(describe_alignment(report(a)[2]), "Control: follows the SD of M1 2023-04-14. Moved 1 day earlier", fixed = TRUE)
  expect_equal(shifts(align_sd_nights(d, 2)), c(0, 0, -1, -1))
})

test_that("the nights of a control are counted from its own ZT0", {
  # the SD starts at 19:00: 12 h after the ZT0 of the SD flies, and 1 h before that of the control
  path <- fake_recording("2023-04-14 21:00:00", machine = "ETHOSCOPE_049")
  a <- align_sd_nights(fake_data(c(two_nights(), path), reference_hour = c(7, 20)), 1)
  expect_equal(report(a)$t_sd / 3600, c(60, 47))
  expect_equal(report(a)$nights_before, c(2, 1))
})

test_that("a control is not changed if the SD recordings of its date disagree, or there are none", {
  control <- fake_recording("2023-04-14 10:41:00", machine = "ETHOSCOPE_049")
  early <- fake_recording("2023-04-14 09:50:00", "2023-04-15 19:00:00 > 2023-04-16 07:00:00")
  d <- fake_data(c(two_nights(), early, control))
  a <- align_sd_nights(d, 1)
  expect_equal(shifts(a), c(1, 0, 0))
  expect_equal(a[id == "fly03", t], d[id == "fly03", t])
  expect_match(alignment_warnings(report(a)), "M3 2023-04-14, it has no SD, .*M1 2023-04-14: 2, M2 2023-04-14: 1")

  # minutes apart, but the same night: no conflict
  late <- fake_recording("2023-04-14 09:50:00", "2023-04-16 19:10:00 > 2023-04-17 07:00:00")
  a <- align_sd_nights(fake_data(c(two_nights(), late, control)), 1)
  expect_equal(shifts(a), c(1, 1, 1))
  expect_equal(report(a)$follows[3], "M1 2023-04-14, M2 2023-04-14")
  expect_length(alignment_warnings(report(a)), 0)

  # the SD was in a recording of another date
  d <- fake_data(c(one_night(), control))
  a <- align_sd_nights(d, 0)
  expect_equal(shifts(a), c(1, 0))
  expect_equal(a[id == "fly02", t], d[id == "fly02", t])
  expect_match(alignment_warnings(report(a)), "no recording with SD was loaded with the same date: M2 2023-04-14")

  # the date is that of the metadata of the user
  a <- align_sd_nights(fake_data(c(two_nights(), control), date = c("2023-04-14", "2023-04-13")), 1)
  expect_equal(shifts(a), c(1, 0))
})

test_that("recordings whose SD schedule cannot be used are not changed, and are not controls", {
  unreadable <- fake_recording("2023-04-14 09:50:00", "from 7 pm to 7 am")
  reversed <- fake_recording("2023-04-14 09:50:00", "2023-04-16 19:00:00 > 2023-04-15 07:00:00")
  outside <- fake_recording("2023-04-14 09:50:00", "2023-04-20 19:00:00 > 2023-04-21 07:00:00")
  before <- fake_recording("2023-04-14 09:50:00", "2023-04-13 19:00:00 > 2023-04-14 07:00:00")
  for (path in c(unreadable, reversed, outside, before)) {
    d <- fake_data(c(two_nights(), path))
    a <- align_sd_nights(d, 1)
    expect_equal(shifts(a), c(1, 0))
    expect_equal(a[id == "fly02", t], d[id == "fly02", t])
    expect_match(alignment_warnings(report(a)), "Not aligned on the SD: M2 2023-04-14, its SD")
    # and nobody follows them
    control <- fake_recording("2023-04-14 10:41:00", machine = "ETHOSCOPE_049")
    expect_true(report(align_sd_nights(fake_data(c(path, control)), 1))$no_sd[2])
  }
  # an SD schedule that cannot be read does not stop the others from loading
  meta <- behavr::meta(fake_data(c(two_nights(), unreadable), simplified = FALSE))
  d <- fake_data(c(two_nights(), unreadable), simplified = FALSE)
  parsed <- behavr::meta(parse_sd_daterange(d))
  expect_equal(round(parsed$start_sd[1] / 3600, 2), 60)
  expect_equal(parsed$start_sd[2], parsed$end_sd[2])
})

test_that("the SD times of the metadata are shifted too, and flies without data left are removed", {
  # the second recording stopped in the first night, but the schedule of its machine is inside the first one
  short <- fake_recording("2023-04-14 10:41:00", machine = "ETHOSCOPE_049", hours = 10)
  d <- rbind(fake_data(two_nights(), hours = 70), fake_data(short, hours = 10)[, id := "fly02"])
  meta <- rbind(behavr::meta(fake_data(two_nights())), data.table::copy(behavr::meta(fake_data(short)))[, id := "fly02"])
  meta[, `:=`(start_sd = 60 * 3600, end_sd = 72 * 3600)]
  d <- data.table::as.data.table(d)
  data.table::setkey(d, id); data.table::setkey(meta, id)
  behavr::setbehavr(d, meta)
  a <- align_sd_nights(d, 1)
  m <- behavr::meta(a)
  expect_equal(m$id, "fly01")
  expect_equal(c(m$start_sd, m$end_sd) / 3600, c(36, 48))
  expect_equal(attr(a, "sd_lost"), "fly02")
  expect_equal(report(a)$flies_lost, c(0, 1))
})

test_that("the number of nights is validated, and kept with the dataset", {
  expect_true(all(valid_nights(NULL), valid_nights(NA), valid_nights(0), valid_nights(2)))
  expect_false(any(valid_nights(-1), valid_nights(1.5)))
  d <- fake_data(two_nights())
  expect_error(align_sd_nights(d, -1), "0, 1, 2")
  expect_null(sd_nights_kept(d))
  expect_equal(sd_shift_seconds(behavr::meta(d)), 0)
  a <- align_sd_nights(d, 1)
  expect_equal(sd_nights_kept(a), 1)
  expect_equal(sd_shift_seconds(behavr::meta(a)), 86400)
  expect_error(align_sd_nights(a, 1), "already aligned")
  expect_equal(dataset_title("x.csv", a), "x.csv (SD after 1 normal night)")
  expect_equal(dataset_title("x.csv", d), "x.csv")
  expect_equal(dataset_title(NULL, NULL), "No data loaded")
  # the bins of the aligned data: whole days, so the light and dark phases are the same
  b <- bin_dataset(a, 30, mean)
  expect_equal(b$phase, bin_dataset(d, 30, mean)[t >= 86400, phase])
  expect_match(reproducibility_script("x", list(result_dir = "/r", scoring = list(curate = TRUE), summary_time_window = 30,
                                                summary_FUN = "mean", sd_nights = 1)),
               "dt <- fslretho::align_sd_nights(dt, nights = 1)", fixed = TRUE)
  expect_false(grepl("align_sd_nights", reproducibility_script("x", list(result_dir = "/r", scoring = list(curate = TRUE),
                                                                         summary_time_window = 30, summary_FUN = "mean"))))
})

test_that("the snapshots of an aligned fly are found with its aligned times", {
  path <- two_nights()
  expect_equal(snapshot_offset(path, 7, 86400), snapshot_offset(path, 7) - 86400)
})

test_that("the input of the Load tab is used, and empty changes nothing", {
  # the example recordings have no SD
  load_nights <- function(nights) {
    out <- NULL
    params <- reactive(list(curate = FALSE, FUN = NULL))
    testServer(loadDataServer, args = list(reload = reactive(0), params = params, parent_session = NULL), {
      path <- tempfile(fileext = ".csv")
      writeLines(c("machine_name,date,region_id,reference_hour", "E_029,2016-01-25,1,7"), path)
      session$setInputs(metadata = list(name = "metadata.csv", datapath = path), sd_nights = nights,
                        result_dir = file.path(scopr::scopr_example_dir(), "ethoscope_results"))
      session$setInputs(link = 1)
      session$setInputs(load = 1)
      out <<- list(data = output_rv$data, alignment = if (!is.null(output_rv$data)) paste(output$alignment_ui$html, collapse = ""))
    })
    out
  }
  empty <- load_nights(NA)
  expect_false("sd_nights_kept" %in% names(behavr::meta(empty$data)))
  one <- load_nights(1)
  expect_equal(sd_nights_kept(one$data), 1)
  expect_equal(one$data$t, empty$data$t)
  expect_match(one$alignment, "no recording with SD was loaded with the same date")
  expect_null(load_nights(-1)$data)
})

test_that("DAM data is not aligned", {
  meta <- damr::link_dam_metadata(
    data.table::data.table(file = "M064.txt", start_datetime = "2017-07-01 08:00:00", stop_datetime = "2017-07-03", region_id = 1),
    result_dir = damr::damr_example_dir()
  )
  params <- list(min_time_immobile = 300)
  expect_equal(load_linked(meta, "dam", params, sd_nights = 1)$data, load_linked(meta, "dam", params)$data)
})

test_that("sleep per day after the alignment (1 night kept): divided by the days of data of each aligned fly (3.13.2)", {
  d <- fake_data(c(two_nights(), one_night()))
  a <- align_sd_nights(d, 1)
  # binned data: the starts of 30 min bins
  b <- data.table::as.data.table(a)[, .(id, t = floor(t / 1800) * 1800, asleep = as.numeric(asleep))]
  add_day_phase(b)
  code <- quote(data %>% filter(phase %in% "L"))
  f <- b[phase == "L"]
  s <- summarise_flies(f, behavr::meta(a), "asleep", "per_day", full = b, code = code)
  s <- s[order(as.character(id))]
  # the hours of each aligned fly, light and dark, whatever the phase filter
  hours <- b[, .(hours = .N * 1800 / 3600), by = .(id = as.character(id))][order(id), hours]
  expect_equal(s$hours, hours)
  expect_equal(s$value, f[, .(m = .N * 30), by = .(id = as.character(id))][order(id), m] / (hours / 24))
  expect_equal(sd_nights_kept(a), 1)
})
