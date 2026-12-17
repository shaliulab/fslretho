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
  run <- function(scoring, sd_nights = NULL, minutes = 30, fun = "mean", window = NULL) {
    data <- load_dataset(metadata, "local", "", result_dir, "", c(scoring, list(FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]))),
                         sd_nights = sd_nights, window = window)$data
    script <- reproducibility_script("metadata.csv", list(
      monitor = "ethoscope", result_dir = result_dir, scoring = scoring, sd_nights = sd_nights_kept(data), summary_time_window = minutes, summary_FUN = fun,
      window = data_time_window(data)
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

  # the SD with its own parameters: one row per fly and bin
  for (fun in c("mean", "median")) {
    r <- run(sd_scoring, fun = fun)
    expect_same_as_app(r$run, r$data, fun = fun)
    expect_setequal(r$run$binned$interval, c("default", "sd"))
    expect_equal(nrow(r$run$binned[duplicated(paste(id, t))]), 0)
  }
  r <- run(modifyList(sd_scoring, list(time_window_length_sd = 15)), sd_nights = 1)
  expect_same_as_app(r$run, r$data)

  # a time window (3.18.0), alone, with the alignment and with the SD parameters
  r <- run(scoring, window = time_window(14.25, 50))
  expect_same_as_app(r$run, r$data)
  expect_equal(range(r$run$binned$t), c(14, 49.5) * 3600)
  r <- run(scoring, sd_nights = 1, window = time_window(30, NA))
  expect_same_as_app(r$run, r$data)
  expect_equal(min(r$run$binned$t), 30 * 3600)
  r <- run(sd_scoring, window = time_window(61, 62.5))
  expect_same_as_app(r$run, r$data)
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
