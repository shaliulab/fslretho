context("Plot filters: lists of the values for the columns of whole numbers (3.14.0)")

# binned data of two flies as the plots get it (rejoined with the metadata), 60-min bins
whole_data <- function() {
  d <- data.table::data.table(
    id = rep(c("a", "b"), each = 6), t = rep(3600 * 0:5, 2), asleep = runif(12),
    n_inactive = c(0L, 3L, 60L, 12L, NA, 7L, 59L, 0L, 1L, 2L, 3L, 4L),
    n_active = c(60L, 57L, 0L, 48L, NA, 53L, 1L, 60L, 59L, 58L, 57L, 56L),
    # metadata: whole numbers (doubles or integers), and start_sd with decimals as in OR88
    reference_hour = rep(c(7, 12), each = 6), sd_shift_days = rep(c(0, 1), each = 6), sd_nights_kept = 1,
    replicate = rep(c(123456, 100000), each = 6), start_sd = rep(c(172859.39893055, 259199.9), each = 6),
    weight = rep(c(1.5, 2), each = 6), region_id = rep(1:2, each = 6)
  )
  add_day_phase(d)
  d
}
META <- c("id", "reference_hour", "sd_shift_days", "sd_nights_kept", "replicate", "start_sd", "weight", "region_id")

test_that("the columns of whole numbers only are listed: n_inactive, n_active, the SD alignment and the metadata", {
  d <- whole_data()
  types <- whole_number_types(d, META)
  expect_equal(types, c(n_inactive = "integer", n_active = "integer", sd_shift_days = "double", sd_nights_kept = "double",
                        reference_hour = "double", replicate = "double"))
  # without the metadata, only those known to be whole numbers
  expect_equal(names(whole_number_types(d)), c("n_inactive", "n_active", "sd_shift_days", "sd_nights_kept"))
  # one decimal value is enough to keep the slider
  d$n_active[3] <- 0.5
  expect_false("n_active" %in% names(whole_number_types(d, META)))
  # t, the day (already a category), asleep, start_sd and weight are never listed
  expect_false(any(c("t", "day", "asleep", "start_sd", "weight", "region_id") %in% names(types)))
  # only missing values, or nothing: not listed
  expect_length(whole_number_types(data.table::data.table(n_inactive = NA_integer_)), 0)
  expect_length(whole_number_types(data.table::data.table(n_inactive = integer(0))), 0)
})

test_that("listed columns are categories in the plot, in numeric order, and numbers again afterwards", {
  d <- whole_data()
  types <- whole_number_types(d, META)
  x <- coerce_columns(data.table::copy(d), names(types))
  for (col in names(types)) expect_s3_class(x[[col]], "factor")
  expect_equal(levels(x$n_inactive), c("0", "1", "2", "3", "4", "7", "12", "59", "60"))
  expect_true(is.na(x$n_inactive[5]))
  expect_s3_class(x$day, "factor")
  expect_type(x$asleep, "double")
  expect_type(x$start_sd, "double")
  # back to the same numbers and types (also after filtering out rows, and with values such as 1e5)
  same <- function(a, b) expect_identical(a[, !c("day", "region_id")], b[, !c("day", "region_id")])
  same(restore_columns(x, types), d)
  same(restore_columns(x[c(2, 9, 12)], types), d[c(2, 9, 12)])
  expect_identical(restore_columns(NULL, types), NULL)
  expect_identical(restore_columns(d, types), d)
  # the factor day stays a factor, as before 3.14.0
  expect_s3_class(restore_columns(x, types)$day, "factor")
})

#' Rows kept by the filter of the panel (datamods) on a column, as esquisse applies it
kept_by <- function(data, col, values) {
  e <- datamods:::make_expr_filter(filters = stats::setNames(list(values), col), filters_na = stats::setNames(list(NULL), col),
                                   data = data, data_name = "data")$expr
  if (is.null(e)) return(seq_len(nrow(data)))
  which(rlang::eval_tidy(e, data = data))
}

test_that("values chosen in the list keep the rows of the same range of the slider before", {
  d <- whole_data()
  types <- whole_number_types(d, META)
  x <- coerce_columns(data.table::copy(d), names(types))
  for (col in c("n_inactive", "n_active", "sd_shift_days", "reference_hour", "replicate")) {
    present <- sort(unique(d[[col]][!is.na(d[[col]])]))
    ranges <- list(range(present), present[c(1, 2)], present[c(2, length(present))], present[c(1, 1)])
    for (r in ranges) {
      values <- as.character(present[present >= r[1] & present <= r[2]])
      before <- kept_by(d, col, r)
      expect_equal(kept_by(x, col, values), before, info = paste(col, paste(values, collapse = ",")))
      # the code of the filter applied to the numbers (period analysis, the flies without bouts): the same rows
      e <- datamods:::make_expr_filter(stats::setNames(list(values), col), stats::setNames(list(NULL), col), x, "data")$expr
      if (!is.null(e)) expect_equal(which(rlang::eval_tidy(e, data = d)), before, info = col)
    }
    # all the values: the rows of the whole range of the slider (the missing values are left out by both)
    expect_equal(kept_by(x, col, as.character(present)), kept_by(d, col, range(present)), info = col)
  }
  # values that are not consecutive
  expect_equal(kept_by(x, "n_inactive", c("0", "60")), which(d$n_inactive %in% c(0, 60)))
})

test_that("the filters of the panel are lists for these columns, sliders for the others", {
  d <- whole_data()
  x <- coerce_columns(data.table::copy(d), names(whole_number_types(d, META)))
  ui <- as.character(datamods:::create_filters(x, session = shiny::MockShinySession$new())$ui)
  list_of <- function(col) {
    id <- paste0("filter_", datamods:::makeId(col))
    regmatches(ui, regexpr(sprintf('<select id="[^"]*%s"[^>]*multiple[^>]*>.*?</select>', id), ui))
  }
  slider <- function(col) grepl(sprintf('class="js-range-slider" id="[^"]*filter_%s"', datamods:::makeId(col)), ui)
  # (day: a single day here, and datamods gives no filter to a category with a single value)
  for (col in c("n_inactive", "n_active", "sd_shift_days", "reference_hour", "replicate")) {
    expect_length(list_of(col), 1)
    expect_false(slider(col), info = col)
  }
  expect_match(list_of("n_inactive"), '<option value="60" selected>')
  for (col in c("asleep", "start_sd", "weight", "t")) expect_true(slider(col), info = col)
  # the javascript orders every list of numbers and finds the filters by their id
  js <- readLines(system.file("www", "js", "my_javascript.js", package = "fslretho"))
  pattern <- sub(".*/(.*)/;$", "\\1", grep("var FSL_FILTER_ID", js, value = TRUE))
  for (col in c("n_inactive", "reference_hour", "genotype")) {
    expect_true(grepl(pattern, paste0("sleepPlot-esquisse-controls-filter-data-filter_", datamods:::makeId(col))))
  }
})

test_that("the downloads, the summaries and the period analysis get the numbers as before", {
  scored <- local({
    set.seed(3)
    ids <- c("a", "b")
    s <- data.table::rbindlist(lapply(ids, function(id) {
      asleep <- rep(runif(900) < 0.5, rgeom(900, 0.02) + 1)[seq_len(2.5 * 8640)] %in% TRUE
      data.table::data.table(id = id, t = 10 * (seq_along(asleep) - 1), interval = "default", asleep = asleep,
                             moving = !asleep)
    }))
    data.table::setkey(s, id)
    behavr::setbehavr(s, data.table::data.table(id = ids, genotype = c("wt", "mut"), region_id = 1:2,
                                                reference_hour = c(7, 7), key = "id"))
    s
  })
  binned <- suppressWarnings(bin_dataset(scored, 60, SUMMARY_FUNCTIONS[["mean"]]))
  data <- data.table::as.data.table(behavr::rejoin(binned))
  types <- whole_number_types(data, names(behavr::meta(binned)))
  expect_true(all(c("n_inactive", "n_active", "reference_hour") %in% names(types)))
  plotted <- coerce_columns(data.table::copy(data), names(types))
  back <- restore_columns(plotted, types)
  expect_equal(back[, !c("day", "region_id")], data[, !c("day", "region_id")])
  csv <- function(t) paste(capture.output(data.table::fwrite(data.table::as.data.table(t))), collapse = "\n")
  for (y in c("asleep", "n_inactive", "p_wake")) {
    expect_equal(csv(export_table("sleep-binned", back, y, "mean")), csv(export_table("sleep-binned", data, y, "mean")))
    expect_equal(csv(export_table("sleep-binned-average", back, y, "mean", "reference_hour")),
                 csv(export_table("sleep-binned-average", data, y, "mean", "reference_hour")), info = y)
  }
})

test_that("the line under the plots gives the values kept, also when datamods writes the values left out", {
  expect_equal(describe_filters(quote(data %>% filter(n_inactive %in% c("3", "0", "1", "2", "7")))), "n_inactive 0-3, 7")
  expect_equal(describe_filters(quote(data %>% filter(!(n_active %in% c("0", "1"))))), "n_active 0-1 left out")
  expect_equal(describe_filters(quote(data %>% filter(!(n_active %in% c("5")) & !is.na(n_active)))), "n_active 5 left out")
  expect_equal(describe_filters(quote(data %>% filter(genotype %in% c("wt")))), "genotype: wt")
  # as datamods writes it
  d <- coerce_columns(whole_data(), "n_inactive")
  e <- datamods:::make_expr_filter(list(n_inactive = c("0", "1", "2", "3", "4", "7", "12")), list(n_inactive = NULL), d, "data")
  expect_equal(describe_filters(e$expr_dplyr), "n_inactive 59-60 left out")
})

test_that("with 50 values or more the column keeps a slider, in steps of 1 instead of decimals", {
  d <- data.table::data.table(id = "a", n_inactive = c(0:60, NA), n_active = c(60:0, NA), sd_shift_days = 0)
  types <- whole_number_types(d)
  x <- coerce_columns(data.table::copy(d), names(types))
  # 61 values: datamods would leave out a list of 50 or more, the filter stays a slider
  expect_type(x$n_inactive, "double")
  ui <- as.character(datamods:::create_filters(x, session = shiny::MockShinySession$new())$ui)
  slider <- regmatches(ui, regexpr(sprintf('<input class="js-range-slider" id="[^"]*filter_%s"[^>]*>', datamods:::makeId("n_inactive")), ui))
  expect_length(slider, 1)
  expect_match(slider, 'data-step="1"')
  expect_match(slider, 'data-max="60"')
  # the integers before: decimal steps
  before <- as.character(datamods:::create_filters(d, session = shiny::MockShinySession$new())$ui)
  expect_match(before, sprintf('id="[^"]*filter_%s"[^>]*data-step="0.5"', datamods:::makeId("n_inactive")))
  # 49 values: a list
  y <- coerce_columns(data.table::copy(d[n_inactive < 49 | is.na(n_inactive)]), names(types))
  expect_s3_class(y$n_inactive, "factor")
  expect_equal(nlevels(y$n_inactive), LIST_MAX_VALUES)
  # numbers (integers) again afterwards
  expect_identical(restore_columns(x, types), d)
  expect_identical(restore_columns(y, types), d[n_inactive < 49 | is.na(n_inactive)])
  # the same rows for a range
  expect_equal(kept_by(x, "n_inactive", c(5, 20)), kept_by(d, "n_inactive", c(5, 20)))
})

test_that("n_points and midline_crosses are plotted as numbers (a slider in steps of 1), never as categories (3.15.0)", {
  d <- data.table::data.table(id = "a", t = c(0, 1800, 3600), n_points = c(180L, 175L, 0L), midline_crosses = c(3L, NA, 0L),
                              sum_distance = c(1.5, 0.25, NA))
  types <- whole_number_types(d)
  expect_equal(types, c(n_points = "integer", midline_crosses = "integer"))
  plotted <- coerce_columns(data.table::copy(d), names(types))
  expect_is(plotted$n_points, "numeric")
  expect_is(plotted$midline_crosses, "numeric")
  expect_false(is.factor(plotted$midline_crosses))
  expect_equal(plotted$midline_crosses, c(3, NA, 0))
  back <- restore_columns(plotted, types)
  expect_equal(back, d)
})
