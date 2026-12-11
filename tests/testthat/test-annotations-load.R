context("annotations: always sleep and SD in-progress; Microbehavior and distance removed (3.16.2)")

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

test_that("the annotations are fixed: sleep and SD in-progress; the removed ones and their code are gone", {
  expect_equal(names(ANNOTATIONS), c("sleep annotation", "SD in-progress annotation"))
  for (f in c("microbehavior_annotation", "minimal_micromovement_detector", "missing_annotations_warning",
              "combine_annotations", "annotation_parameters", "integrate_annotations")) {
    expect_false(exists(f, envir = asNamespace("fslretho"), inherits = FALSE), info = f)
  }
  # no choice in the scoring parameters; the parameters always have both
  ui <- as.character(scoringParamsUI("scoring"))
  expect_false(grepl("scoring-FUN", ui, fixed = TRUE))
  expect_false(grepl("icrobehavior|distance annotation", ui))
  expect_true(grepl("sleep annotation (moving, asleep) and SD in-progress annotation (sd_on)", ui, fixed = TRUE))
  testServer(scoringParamsServer, {
    session$setInputs(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 15, curate = TRUE,
                      differentiate_SD = FALSE)
    expect_identical(session$returned()$FUN, unname(ANNOTATIONS))
  })
  # scopr gets only the sleep annotation (the SD in-progress one is computed after): the same cache key as before
  fun <- unname(ANNOTATIONS)
  expect_identical(fun[!uses_meta(fun)], list(fsl_sleep_annotation))
  expect_false(any(c("sum_movement", "micromovement", "microbehavior") %in% Y_VARS))
})

test_that("the flies load as from the Load tab: 15 s windows, SD fly, switch on and off, with and without SD parameters", {
  r <- annotation_recordings()
  l <- suppressMessages(link_dataset(r$metadata, "local", "", r$result_dir, ""))
  for (movement in c(FALSE, TRUE)) for (sd_w in list(NULL, 15)) {
    label <- sprintf("movement %s, SD scoring %s", movement, !is.null(sd_w))
    params <- list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 15, curate = TRUE,
                   FUN = unname(ANNOTATIONS))
    if (!is.null(sd_w)) params <- c(params, list(velocity_correction_coef_sd = 0.0048, min_time_immobile_sd = 60,
                                                 time_window_length_sd = sd_w, intervals = list(interval_sd = "SD")))
    out <- suppressWarnings(suppressMessages(load_linked(l$linked, l$monitor, with_movement_settings(params, movement))))
    d <- plain_dt(out$data)
    expect_equal(nrow(behavr::meta(out$data)), 3, info = label)
    expect_equal(anyDuplicated(d, by = c("id", "t")), 0L, info = label)
    expect_false(windows_incomplete(out$data), info = label)
    expect_true(all(diff(d[id == d$id[1], t]) == 15), info = label)
    expect_true(any(d$sd_on) && all(c("asleep", "moving") %in% names(d)), info = label)
    expect_equal("max_distance" %in% names(d), movement, info = label)
    expect_false(any(c("sum_movement", "micromovement", "microbehavior") %in% names(d)), info = label)
    expect_length(out$warnings, 0)
  }
})

test_that("a session saved with the removed annotations: their columns are dropped, and said once", {
  d <- suppressMessages(sleepr::sleep_annotation(behavr::toy_ethoscope_data(seed = 2, duration = behavr::hours(2)),
                                                 time_window_length = 10))
  # as read from a session file: not over-allocated
  from_file <- function(x) readRDS({f <- tempfile(fileext = ".rds"); saveRDS(x, f); f})
  cases <- list(
    micro = list(cols = c("micromovement", "microbehavior"), ann = "Microbehavior annotation"),
    distance = list(cols = c("sum_movement", "micromovement"), ann = "distance annotation"),
    both = list(cols = c("sum_movement", "micromovement", "microbehavior"), ann = c("Microbehavior annotation", "distance annotation"))
  )
  for (k in names(cases)) {
    m <- data.table::copy(d)
    for (col in cases[[k]]$cols) m[, (col) := 0]
    out <- drop_removed_annotations(from_file(m))
    expect_false(any(c("sum_movement", "micromovement", "microbehavior") %in% names(out)), info = k)
    expect_setequal(attr(out, "fsl_dropped"), cases[[k]]$cols)
    expect_setequal(attr(out, "fsl_dropped_annotations"), cases[[k]]$ann)
    expect_true(behavr::is.behavr(out), info = k)
    expect_equal(plain_dt(out)[, .(id, t, asleep)], plain_dt(d)[, .(id, t, asleep)], info = k)
  }
  expect_equal(removed_annotations_message(c("sum_movement", "micromovement"), "distance annotation"),
               "This session was scored with the distance annotation, which was removed in 3.16.2: its columns sum_movement, micromovement are left out.")
  expect_match(removed_annotations_message("microbehavior", c("Microbehavior annotation", "distance annotation")),
               "the Microbehavior annotation and the distance annotation, which were removed in 3.16.2: its column microbehavior is left out")
  # without them: unchanged, nothing said
  out <- drop_removed_annotations(data.table::copy(d))
  expect_null(attr(out, "fsl_dropped"))
  expect_equal(out, d)
  expect_null(drop_removed_annotations(NULL))
})
