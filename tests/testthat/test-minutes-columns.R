context("columns in minutes of the downloads")

# Every download, for every choice that changes its column names: Y axis, Summary function and length of the bins,
# groups of the average, variable and period of the bar plot, kind of latency.
# Each element: name of the download, the table downloaded, the dataset it comes from and the metadata columns in it.
every_download <- function(scored, groups = "genotype", bins = c(30, 15), funs = names(SUMMARY_FUNCTIONS)) {
  meta <- behavr::meta(scored)
  all_bouts <- compute_bouts(scored)
  out <- list()
  add <- function(name, data, y = NULL, fun = "mean", g = character(0)) {
    out[[length(out) + 1]] <<- list(name = name, data = data, table = export_table(name, data, y, fun, g), groups = g,
                                   case = paste(name, if (!is.null(y)) y, fun, paste(g, collapse = "+")))
  }
  for (bin in bins) for (fun in funs) {
    binned <- behavr::rejoin(suppressWarnings(bin_dataset(scored, bin, SUMMARY_FUNCTIONS[[fun]])))
    for (y in intersect(c("asleep", "sleep_min", "moving", "interactions", "max_velocity", "p_wake"), names(binned))) {
      add("sleep-binned", binned, y, fun)
      add("sleep-binned-average", binned, y, fun)
      add("sleep-binned-average", binned, y, fun, groups)
    }
    bouts <- suppressWarnings(bin_dataset(all_bouts, bin, SUMMARY_FUNCTIONS[[fun]], sleep_minutes = FALSE))
    add("bouts", bouts, "duration", fun)
    if (fun != "mean") next
    shown <- bouts_shown(all_bouts, bouts, bin * 60)
    add("sleep-summary", sleep_by_day(binned, scored))
    add("bouts-one-per-row", shown)
    add("bouts-summary", bout_durations_by_fly(summarise_bouts(shown, meta), meta, as.character(meta$id)))
    for (period in SUMMARY_PERIODS) {
      for (var in c("asleep", "p_wake", "p_doze", "activity", "moving", "interactions", "max_velocity", "duration")) {
        s <- if (var == "duration") summarise_bouts(shown, meta, period) else if (var %in% names(binned)) summarise_flies(binned, meta, var, period)
        if (is.null(s)) next
        data.table::setattr(s, "value_label", summary_label(var, period))
        add("sleep-summary-flies", s)
      }
    }
    for (kind in c("first", "longest")) {
      l <- sleep_latency(scored, meta, kind, binned, bin * 60)
      data.table::setattr(l, "value_label", latency_label(kind))
      add("sleep-latency", l)
    }
  }
  out
}

# A name with "min" as a word (sleep_min, data_min_L, sleep_per_day_min...), other than at its start, where it is the
# minimum (min_asleep with the Summary function min, min_bout_duration_minutes)
min_as_minutes <- function(x) grepl("_min(_|$)", x)

# The column of the dataset each downloaded column comes from, before 3.11.0 named after it
source_column <- function(d, name, column) {
  internal <- c(stats::setNames(names(MINUTES_COLUMNS), MINUTES_COLUMNS))
  if (column %in% names(internal) && internal[[column]] %in% names(d$data)) return(d$data[[internal[[column]]]])
  if (name %in% c("sleep-summary-flies", "sleep-latency")) return(d$data$value)
  NULL
}

check_downloads <- function(downloads) {
  renamed <- character(0)
  for (d in downloads) {
    columns <- setdiff(names(d$table), d$groups)
    expect_false(any(min_as_minutes(columns)), info = paste(d$case, ":", paste(columns, collapse = ", ")))
    # the values of the renamed columns are those of the dataset (the values downloaded until 3.10.0)
    for (column in intersect(columns, RENAMED_COLUMNS$new)) {
      renamed <- c(renamed, column)
      if (d$name == "sleep-binned-average") next # an average, checked below
      expect_equal(d$table[[column]], source_column(d, d$name, column), info = paste(d$case, column))
    }
  }
  unique(renamed)
}

recordings <- function() {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 63)
  write_recording(result_dir, "102", "ETHOSCOPE_102", "2023-04-14_09-40-00", 63)
  metadata <- tempfile(fileext = ".csv")
  # age_min: a metadata column whose min is not minutes, kept as it is
  writeLines(c("machine_name,date,region_id,reference_hour,genotype,age_min",
               "ETHOSCOPE_101,2023-04-14,1,7,a,3", "ETHOSCOPE_101,2023-04-14,2,7,b,3", "ETHOSCOPE_102,2023-04-14,1,7,a,5"), metadata)
  params <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
                 FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]))
  suppressWarnings(load_dataset(metadata, "local", "", result_dir, "", params)$data)
}

test_that("no column of a download has min meaning minutes, whatever is chosen in the app", {
  downloads <- every_download(recordings(), groups = c("genotype", "age_min"), bins = 30)
  renamed <- check_downloads(downloads)
  # every new name is in a download, except bout duration: a bar plot of the Bout analysis tab that is not downloaded
  expect_setequal(renamed, RENAMED_COLUMNS$new)
  # min as the minimum and the metadata columns keep their names
  names_of <- function(name, fun = "mean") {
    unique(unlist(lapply(Filter(function(d) d$name == name && grepl(paste0(" ", fun, " "), d$case), downloads), function(d) names(d$table))))
  }
  expect_true("min_bout_duration_minutes" %in% names_of("bouts-summary"))
  expect_true(all(c("min_asleep", "sleep_minutes") %in% names_of("sleep-binned", "min")))
  expect_true("age_min" %in% names_of("sleep-binned-average"))
  expect_equal(names(Filter(function(d) d$name == "sleep-summary", downloads)[[1]]$table),
               c("id", "day", "sleep_minutes_L", "sleep_minutes_D", "sleep_minutes", "data_minutes_L", "data_minutes_D"))
})

test_that("the average of flies has sleep_minutes when it is plotted, with the values of the average of sleep_min", {
  binned <- data.table::data.table(id = rep(c("a", "b"), each = 2), t = c(0, 1800), sleep_min = c(10, 20, 30, 0), asleep = 0.5)
  out <- export_table("sleep-binned-average", binned, y = "sleep_min")
  expect_equal(names(out)[1:3], c("t", "sleep_minutes", "n_flies"))
  expect_equal(out$sleep_minutes, c(20, 10))
})

test_that("the Help tab and NEWS.md have the table of the renamed columns", {
  help <- paste(as.character(help_other()), collapse = "\n")
  for (i in seq_len(nrow(RENAMED_COLUMNS))) {
    expect_match(help, sprintf("<code>%s</code>", RENAMED_COLUMNS$old[i]), fixed = TRUE)
    expect_match(help, sprintf("<code>%s</code>", RENAMED_COLUMNS$new[i]), fixed = TRUE)
  }
  news <- file.path(testthat::test_path(), "..", "..", "NEWS.md")
  skip_if_not(file.exists(news), "NEWS.md is not in the source")
  news <- readLines(news)
  for (i in seq_len(nrow(RENAMED_COLUMNS))) {
    expect_true(any(grepl(sprintf("`%s` | `%s`", RENAMED_COLUMNS$old[i], RENAMED_COLUMNS$new[i]), news, fixed = TRUE)), info = RENAMED_COLUMNS$old[i])
  }
})

# The real experiment of the owner (OR88): set FSLRETHO_OR88_METADATA to its metadata file, with the results of the
# ethoscopes where the configuration of the app says
test_that("the renamed columns have the values they had on OR88", {
  metadata <- Sys.getenv("FSLRETHO_OR88_METADATA")
  skip_if(metadata == "" || !file.exists(metadata), "FSLRETHO_OR88_METADATA is not set")
  conf <- fslretho_conf()
  params <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
                 FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")]))
  scored <- suppressMessages(suppressWarnings(
    load_dataset(metadata, "local", NULL, conf$scopr$folders$results$path, conf$damr$folders$results$path, params)$data
  ))
  expect_gt(nrow(behavr::meta(scored)), 50)
  renamed <- check_downloads(every_download(scored, bins = 30, funs = c("mean", "min")))
  expect_setequal(renamed, RENAMED_COLUMNS$new)
})
