context("reproducibility")

test_that("the reproducibility script is valid R code", {
  params <- list(
    result_dir = "/ethoscope_data/results",
    scoring = list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
                   velocity_correction_coef_sd = 0.003, min_time_immobile_sd = 300, time_window_length_sd = 10,
                   intervals = list(interval_sd = "SD")),
    summary_time_window = 30, summary_FUN = "median"
  )
  script <- reproducibility_script("metadata.csv", params)
  expect_silent(parse(text = script))
  expect_match(script, "min_time_immobile_sd = 300")
  expect_match(script, "stats::median")
})

test_that("the reproducibility script for DAM data is valid R code", {
  params <- list(monitor = "dam", result_dir = "/DAM_data/results", scoring = list(min_time_immobile = 300),
                 summary_time_window = 30, summary_FUN = "mean")
  script <- reproducibility_script("dam.csv", params)
  expect_silent(parse(text = script))
  expect_match(script, "sleepr::sleep_dam_annotation, min_time_immobile = 300")
  expect_false(grepl("scopr::", script))
})

test_that("the reproducibility script loads only the flies selected", {
  params <- list(result_dir = "/ethoscope_data/results",
                 scoring = list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE),
                 summary_time_window = 30, summary_FUN = "mean", ids = c("a.db|01", "a.db|03"))
  script <- reproducibility_script("metadata.csv", params)
  expect_silent(parse(text = script))
  expect_match(script, "metadata <- metadata[id %in% selected]", fixed = TRUE)
  expect_match(script, "'a.db|03'\n)")
  expect_false(grepl("selected <-", reproducibility_script("metadata.csv", modifyList(params, list(ids = NULL)))))
})

# Run a generated script from start to end in a new R process, as a user would
# @return list with status, log (its output) and the files it writes
run_script <- function(script, metadata_path) {
  dir <- tempfile("script")
  dir.create(dir)
  # the only line the user has to edit
  script <- sub("PATH/TO/YOUR/metadata.csv", metadata_path, script, fixed = TRUE)
  writeLines(script, file.path(dir, "analysis.R"))
  old <- setwd(dir)
  on.exit(setwd(old))
  log <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), "analysis.R", stdout = TRUE, stderr = TRUE))
  list(
    status = if (is.null(attr(log, "status"))) 0L else attr(log, "status"), log = paste(utils::tail(log, 20), collapse = "\n"),
    plot = file.path(dir, "plot.png"),
    binned = if (file.exists(file.path(dir, "binned_dataset.csv"))) data.table::fread(file.path(dir, "binned_dataset.csv"))
  )
}

# A recording of two flies that can be scored: they move all day and, at night, 1 minute in 20
write_recording <- function(result_dir, machine_id, machine_name, start, hours, sd = NULL) {
  dir <- file.path(result_dir, machine_id, machine_name, start)
  dir.create(dir, recursive = TRUE)
  date_time <- as.numeric(as.POSIXct(start, format = "%Y-%m-%d_%H-%M-%S", tz = "GMT"))
  con <- RSQLite::dbConnect(RSQLite::SQLite(), file.path(dir, paste0(start, "_", machine_id, ".db")))
  on.exit(RSQLite::dbDisconnect(con))
  class <- if (is.null(sd)) "DefaultStimulator" else "RobustSleepDepriver"
  RSQLite::dbWriteTable(con, "METADATA", data.frame(
    field = c("machine_id", "machine_name", "date_time", "frame_width", "frame_height", "selected_options"),
    value = c(machine_id, machine_name, date_time, 1280, 960, sprintf(
      "{'interactor': {'class': <class 'ethoscope.stimulators.%s'>, 'kwargs': %s, 'args': ()}}",
      class, if (is.null(sd)) "{}" else sprintf("{'date_range': '%s'}", sd)
    ))
  ))
  RSQLite::dbWriteTable(con, "VAR_MAP", data.frame(
    var_name = c("x", "y", "w", "h", "phi", "xy_dist_log10x1000", "is_inferred", "has_interacted"),
    sql_type = c(rep("SMALLINT", 6), "BOOLEAN", "SMALLINT"),
    functional_type = c(rep("distance", 4), "angle", "relative_distance_1e6", "bool", "interaction")
  ))
  RSQLite::dbWriteTable(con, "ROI_MAP", data.frame(roi_idx = 1:2, roi_value = 1:2, x = c(0, 600), y = 0, w = 500, h = 50))
  t <- seq(0, hours * 3600, by = 2)
  zt <- ((date_time + t) / 3600 - 7) %% 24
  for (roi in 1:2) {
    moving <- (zt < 12 | floor(t / 60 + 7 * roi) %% 20 == 0) & t %% 10 < 5
    RSQLite::dbWriteTable(con, paste0("ROI_", roi), data.frame(
      id = seq_along(t), t = round(t * 1000), x = 250 + ifelse(moving, 30 * (-1)^(seq_along(t)), 0), y = 25, w = 20, h = 10, phi = 0,
      xy_dist_log10x1000 = ifelse(moving, -1000, -4000), is_inferred = 0L, has_interacted = 0L
    ))
  }
}

# the binned sleep, as downloaded from the app
app_binned <- function(data, minutes = 30, fun = "mean") {
  path <- tempfile(fileext = ".csv")
  data.table::fwrite(export_table("sleep-binned", bin_dataset(data, minutes, SUMMARY_FUNCTIONS[[fun]]), "asleep", fun), path)
  data.table::fread(path)
}

expect_same_as_app <- function(run, data, minutes = 30, fun = "mean") {
  expect_equal(run$status, 0L, info = run$log)
  expect_true(file.exists(run$plot) && file.size(run$plot) > 0)
  app <- app_binned(data, minutes, fun)
  cols <- names(app)[1:4]
  expect_equal(cols, c("id", "t", binned_column_name("asleep", fun), "interval"))
  expect_equal(names(run$binned)[1:4], cols)
  # the script sorts the rows
  data.table::setorderv(app, c("id", "t", "interval"))
  expect_equal(as.data.frame(run$binned[, cols, with = FALSE]), as.data.frame(app[, cols, with = FALSE]))
  # and the metadata
  expect_true("genotype" %in% names(run$binned))
}

test_that("the script runs to the end and writes what the app downloads (ethoscope)", {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 63, "2023-04-16 19:00:00 > 2023-04-16 22:10:00")
  write_recording(result_dir, "102", "ETHOSCOPE_102", "2023-04-14_09-40-00", 63)
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour,genotype",
               "ETHOSCOPE_101,2023-04-14,1,7,sd", "ETHOSCOPE_101,2023-04-14,2,7,sd", "ETHOSCOPE_102,2023-04-14,1,7,control"), metadata)
  scoring <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE)
  sd_scoring <- c(scoring, list(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60, time_window_length_sd = 10,
                                intervals = list(interval_sd = "SD")))
  run <- function(scoring, sd_nights = NULL, minutes = 30, fun = "mean") {
    data <- load_dataset(metadata, "local", "", result_dir, "", c(scoring, list(FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]))),
                         sd_nights = sd_nights)$data
    script <- reproducibility_script("metadata.csv", list(
      monitor = "ethoscope", result_dir = result_dir, scoring = scoring, sd_nights = sd_nights_kept(data), summary_time_window = minutes, summary_FUN = fun
    ))
    list(run = run_script(script, metadata), data = data)
  }
  r <- run(scoring)
  expect_same_as_app(r$run, r$data)
  # the flies sleep at night: there is something to compare
  expect_gt(stats::sd(r$run$binned$fraction_of_time_asleep), 0.1)
  first <- r$run$binned

  r <- run(scoring, sd_nights = 1)
  expect_same_as_app(r$run, r$data)
  expect_equal(max(r$run$binned$t), max(first$t) - 86400)

  # other bins
  r <- run(scoring, minutes = 60, fun = "median")
  expect_same_as_app(r$run, r$data, 60, "median")

  # the SD with its own parameters: its bins have one row per interval
  r <- run(sd_scoring)
  expect_same_as_app(r$run, r$data)
  expect_setequal(r$run$binned$interval, c("default", "sd"))
  expect_gt(nrow(r$run$binned[duplicated(paste(id, t))]), 0)
})

test_that("the script runs to the end and writes what the app downloads (DAM)", {
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("file,start_datetime,stop_datetime,region_id,genotype",
               "M064.txt,2017-07-01 08:00:00,2017-07-03,1,A", "M064.txt,2017-07-01 08:00:00,2017-07-03,2,B"), metadata)
  data <- load_dataset(metadata, "local", "", "", damr::damr_example_dir(), list(min_time_immobile = 300))$data
  script <- reproducibility_script("dam.csv", list(
    monitor = "dam", result_dir = damr::damr_example_dir(), scoring = list(min_time_immobile = 300), summary_time_window = 30, summary_FUN = "mean"
  ))
  expect_same_as_app(run_script(script, metadata), data)
})
