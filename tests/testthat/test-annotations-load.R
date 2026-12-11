context("every annotation of the Load tab, with the sleep one (3.16.1; Microbehavior removed in 3.16.2)")

plain_dt <- function(d) data.table::as.data.table(d)

# an SD fly and a control in one recording, another recording without SD
annotation_recordings <- function() {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 30, "2023-04-14 19:00:00 > 2023-04-14 22:10:00")
  write_recording(result_dir, "102", "ETHOSCOPE_102", "2023-04-14_09-40-00", 30)
  metadata <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour,genotype", "ETHOSCOPE_101,2023-04-14,1,7,sd",
               "ETHOSCOPE_101,2023-04-14,2,7,sd", "ETHOSCOPE_102,2023-04-14,1,7,control"), metadata)
  list(result_dir = result_dir, metadata = metadata)
}

load_annotations <- function(r, annotations, movement, w = 15, sd_w = NULL) {
  params <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = w, curate = TRUE,
                 FUN = unname(ANNOTATIONS[annotations]))
  if (!is.null(sd_w)) params <- c(params, list(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60,
                                               time_window_length_sd = sd_w, intervals = list(interval_sd = "SD")))
  params <- with_movement_settings(params, movement)
  l <- suppressMessages(link_dataset(r$metadata, "local", "", r$result_dir, ""))
  suppressWarnings(suppressMessages(load_linked(l$linked, l$monitor, params)))
}

test_that("the annotations offered: sleep, distance, SD in-progress; Microbehavior is gone (3.16.2)", {
  expect_setequal(names(ANNOTATIONS), c("sleep annotation", "distance annotation", "SD in-progress annotation"))
  expect_false(any(grepl("icrobehavior", names(ANNOTATIONS))))
  for (f in c("microbehavior_annotation", "minimal_micromovement_detector", "missing_annotations_warning")) {
    expect_false(exists(f, envir = asNamespace("fslretho"), inherits = FALSE), info = f)
  }
  expect_false("microbehavior" %in% COLUMNS_TO_KEEP)
})

test_that("the parameters of the annotations of the list differ in number: scopr failed with sleep + distance", {
  n <- vapply(ANNOTATIONS, function(f) length(annotation_parameters(f)), integer(1))
  expect_true(length(unique(n)) > 1)
  # scopr (load_row) gathers them like this: a list, the cause of "invalid subscript type 'list'"
  expect_true(is.list(sapply(unname(ANNOTATIONS[c("sleep annotation", "distance annotation")]), function(f) attr(f, "parameters")())))
  # combined, they are one function with all the parameters
  combined <- combine_annotations(unname(ANNOTATIONS))
  expect_true(is.function(combined))
  expect_setequal(attr(combined, "parameters")(), unique(unlist(lapply(ANNOTATIONS, annotation_parameters))))
  expect_true(all(c("asleep", "sd_on") %in% attr(combined, "variables")()))
  # one annotation, or none: as before (the same cache key)
  one <- unname(ANNOTATIONS["sleep annotation"])
  expect_identical(combine_annotations(one), one)
  expect_null(combine_annotations(NULL))
  expect_identical(combine_annotations(fsl_sleep_annotation), fsl_sleep_annotation)
})

test_that("every annotation with the sleep one: 15 s windows, SD fly, switch on and off, with and without SD parameters", {
  r <- annotation_recordings()
  base <- c("sleep annotation", "SD in-progress annotation")
  for (movement in c(FALSE, TRUE)) for (sd_w in list(NULL, 15)) {
    ref <- load_annotations(r, base, movement, sd_w = sd_w)
    ref_dt <- plain_dt(ref$data)
    for (a in setdiff(names(ANNOTATIONS), base)) {
      label <- sprintf("%s, movement %s, SD scoring %s", a, movement, !is.null(sd_w))
      out <- load_annotations(r, c(base, a), movement, sd_w = sd_w)
      d <- plain_dt(out$data)
      expect_equal(nrow(behavr::meta(out$data)), 3, info = label)
      expect_equal(anyDuplicated(d, by = c("id", "t")), 0L, info = label)
      expect_false(windows_incomplete(out$data), info = label)
      # every window of 15 s, the sleep the same as without the extra annotation
      expect_equal(d[, .(id, t, asleep, moving, sd_on)], ref_dt[, .(id, t, asleep, moving, sd_on)], info = label)
      expect_true(any(d$sd_on) && "sd" %in% as.character(behavr::meta(out$data)$genotype), info = label)
      expect_equal("max_distance" %in% names(d), movement, info = label)
      expect_false("microbehavior" %in% names(d), info = label)
      expect_length(out$warnings[grepl("icrobehavior", out$warnings)], 0)
      if (a == "distance annotation") {
        expect_true(all(c("sum_movement", "micromovement") %in% names(d)), info = label)
        expect_true(mean(!is.na(d$sum_movement)) > 0.95, info = label)
        # summarised in the bins too, so it can be plotted (Sleep tab)
        binned <- plain_dt(bin_dataset(out$data, 30, mean))
        expect_true("sum_movement" %in% names(binned), info = label)
        expect_true(all(binned$sum_movement >= 0, na.rm = TRUE) && any(binned$sum_movement > 0, na.rm = TRUE), info = label)
      }
    }
    # all of them together
    out <- load_annotations(r, names(ANNOTATIONS), movement, sd_w = sd_w)
    d <- plain_dt(out$data)
    expect_equal(d[, .(id, t, asleep)], ref_dt[, .(id, t, asleep)])
    expect_true("sum_movement" %in% names(d))
  }
})

test_that("an annotation alone: the distance one loads", {
  r <- annotation_recordings()
  d <- plain_dt(load_annotations(r, "distance annotation", FALSE)$data)
  expect_true("sum_movement" %in% names(d))
})

test_that("a session saved with the Microbehavior annotation: its columns are dropped, and said once", {
  d <- behavr::toy_ethoscope_data(seed = 2, duration = behavr::hours(2))
  d <- suppressMessages(sleepr::sleep_annotation(d, time_window_length = 10))
  # with Microbehavior only: microbehavior and its micromovement
  m <- data.table::copy(d)[, `:=`(micromovement = FALSE, microbehavior = FALSE)]
  # as read from a session file: not over-allocated
  m <- readRDS({f <- tempfile(fileext = ".rds"); saveRDS(m, f); f})
  out <- drop_microbehavior(m)
  expect_false(any(c("microbehavior", "micromovement") %in% names(out)))
  expect_equal(attr(out, "fsl_dropped"), c("microbehavior", "micromovement"))
  expect_true(behavr::is.behavr(out))
  expect_equal(plain_dt(out)[, .(id, t, asleep)], plain_dt(d)[, .(id, t, asleep)])
  expect_match(microbehavior_dropped_message(attr(out, "fsl_dropped")), "columns microbehavior and micromovement are left out")
  # with the distance annotation too: its micromovement stays
  m2 <- data.table::copy(d)[, `:=`(sum_movement = 1, micromovement = FALSE, microbehavior = FALSE)]
  out2 <- drop_microbehavior(m2)
  expect_true(all(c("sum_movement", "micromovement") %in% names(out2)))
  expect_equal(attr(out2, "fsl_dropped"), "microbehavior")
  expect_match(microbehavior_dropped_message("microbehavior"), "its column microbehavior is left out")
  # without it: unchanged, nothing said
  out3 <- drop_microbehavior(data.table::copy(d))
  expect_null(attr(out3, "fsl_dropped"))
  expect_equal(out3, d)
  expect_null(drop_microbehavior(NULL))
})
