context("Monday weeks in the date pickers; whole-number day filters in the plots")

test_that("the date pickers start the week on Monday", {
  expect_equal(WEEK_START, 1)
  # every dateInput and dateRangeInput of the app gives the first day of the week
  src <- file.path("..", "..", "R")
  skip_if_not(dir.exists(src), "no package sources")
  calls <- 0
  for (f in list.files(src, pattern = "[.]R$", full.names = TRUE)) {
    code <- paste(readLines(f), collapse = "\n")
    m <- gregexpr("\\bdate(Range)?Input\\(", code)[[1]]
    if (m[1] == -1) next
    for (start in m) {
      # the call: up to the parenthesis that closes it
      chars <- strsplit(substring(code, start), "")[[1]]
      depth <- cumsum((chars == "(") - (chars == ")"))
      call <- paste(chars[seq_len(which(depth == 0 & chars == ")")[1])], collapse = "")
      calls <- calls + 1
      expect_match(call, "weekstart = WEEK_START", info = paste(basename(f), call))
    }
  }
  expect_gte(calls, 1)
})

#' Run code in the library box of a user with access (as in test-library.R)
test_library_box <- function(dir, code) {
  code <- substitute(code)
  with_conf(
    list(metadata_library = list(path = dir, users = "alice"), folders = list(users = list(path = tempfile("users")))),
    eval(bquote(testServer(libraryServer, args = list(user = reactiveVal("alice")), .(code))), parent.frame())
  )
}

test_that("the dates of the metadata library start the week on Monday, up to today as before", {
  test_library_box(library_dir(), {
    session$flushReact()
    session$setInputs(all_sheets = 1)
    html <- output$filters_ui$html
    expect_match(html, "Recordings started between")
    # both dates (from, to)
    expect_equal(lengths(regmatches(html, gregexpr('data-date-week-start="1"', html, fixed = TRUE))), 2)
    expect_match(html, sprintf('data-max-date="%s"', all_dates()$last))
  })
})

# binned data of two flies: day 1 to 4 (as add_day_phase makes it)
days_data <- function() {
  d <- data.table::data.table(id = rep(c("a", "b"), each = 8), t = rep(seq(0, 4 * 86400 - 1, length.out = 8), 2), asleep = runif(16),
                              n_inactive = rep(0:7, 2), region_id = rep(1:2, each = 8))
  add_day_phase(d)
  d
}

test_that("day is a category with the days in increasing order; other columns are unchanged", {
  d <- days_data()
  expect_type(d$day, "integer")
  x <- coerce_columns(data.table::copy(d))
  expect_s3_class(x$day, "factor")
  expect_equal(levels(x$day), c("1", "2", "3", "4"))
  expect_equal(as.integer(as.character(x$day)), d$day)
  # numeric order (10 after 9), day 0 and negative days, missing days stay missing
  y <- coerce_columns(data.table::data.table(day = c(10L, 2L, 0L, -1L, NA, 1L, 9L)))
  expect_equal(levels(y$day), c("-1", "0", "1", "2", "9", "10"))
  expect_equal(as.character(y$day), c("10", "2", "0", "-1", NA, "1", "9"))
  # as before: region_id a category, other numbers (n_inactive, t...) numbers
  expect_s3_class(x$region_id, "factor")
  expect_type(x$n_inactive, "integer")
  expect_type(x$t, "double")
  # twice is the same as once
  expect_identical(coerce_columns(data.table::copy(x)), x)
})

test_that("the day filter of the plots is a list of the days present, not a slider", {
  x <- coerce_columns(days_data())
  ui <- as.character(datamods:::create_filters(x, session = shiny::MockShinySession$new())$ui)
  id <- paste0("filter_", datamods:::makeId("day"))
  # the id that the javascript (order of the days) looks for
  expect_equal(id, "filter_646179")
  js <- readLines(system.file("www", "js", "my_javascript.js", package = "fslretho"))
  expect_true(grepl(sub(".*/(.*)/;$", "\\1", grep("var FSL_FILTER_ID", js, value = TRUE)), paste0("sleepPlot-esquisse-controls-filter-data-", id)))
  day <- regmatches(ui, regexpr(sprintf('<select id="[^"]*%s"[^>]*multiple[^>]*>.*?</select>', id), ui))
  expect_length(day, 1)
  for (v in 1:4) expect_match(day, sprintf('<option value="%d" selected>', v))
  expect_false(grepl(sprintf('class="js-range-slider" id="[^"]*%s"', id), ui))
  # the other numeric columns are still sliders
  expect_match(ui, sprintf('class="js-range-slider" id="[^"]*filter_%s"', datamods:::makeId("asleep")))
  expect_match(ui, sprintf('class="js-range-slider" id="[^"]*filter_%s"', datamods:::makeId("n_inactive")))
})

#' Rows kept by a filter of the panel (datamods), as esquisse applies it
kept <- function(data, values) {
  e <- datamods:::make_expr_filter(filters = list(day = values), filters_na = list(day = NULL), data = data, data_name = "data")$expr
  if (is.null(e)) return(seq_len(nrow(data)))
  which(rlang::eval_tidy(e, data = data))
}

test_that("days chosen in the list keep the same rows as the same range of the slider before", {
  d <- days_data()
  x <- coerce_columns(data.table::copy(d))
  for (r in list(c(1, 4), c(2, 3), c(1, 1), c(3, 4), c(2, 2))) {
    days <- as.character(seq(r[1], r[2]))
    before <- kept(d, r)
    expect_equal(kept(x, days), before, info = paste(days, collapse = ","))
    # the code of the filter, applied to the dataset (integer days: period analysis, flies without bouts)
    e <- datamods:::make_expr_filter(list(day = days), list(day = NULL), x, "data")$expr
    if (!is.null(e)) expect_equal(which(rlang::eval_tidy(e, data = d)), before)
  }
  # the decimal ranges of the slider before keep the same days
  expect_equal(kept(d, c(1.98, 3.02)), kept(x, c("2", "3")))
  # days that are not consecutive
  expect_equal(kept(x, c("1", "4")), which(d$day %in% c(1, 4)))
  # none: no rows
  expect_length(kept(x, character(0)), 0)
})

# scored data of 3 days (with sleep bouts at random), as in test-summary.R
days_sleep <- function() {
  set.seed(3)
  ids <- c("a", "b")
  scored <- data.table::rbindlist(lapply(ids, function(id) {
    asleep <- rep(runif(900) < 0.5, rgeom(900, 0.02) + 1)[seq_len(2.5 * 8640)] %in% TRUE
    data.table::data.table(id = id, t = 10 * (seq_along(asleep) - 1), interval = "default", asleep = asleep)
  }))
  data.table::setkey(scored, id)
  behavr::setbehavr(scored, data.table::data.table(id = ids, genotype = c("wt", "mut"), region_id = 1:2, key = "id"))
  scored
}

test_that("the downloads of the plot data are the same with the day as a category", {
  scored <- days_sleep()
  binned <- behavr::rejoin(suppressWarnings(bin_dataset(scored, 30, SUMMARY_FUNCTIONS[["mean"]])))
  plotted <- coerce_columns(data.table::copy(data.table::as.data.table(binned)))
  csv <- function(t) paste(capture.output(data.table::fwrite(data.table::as.data.table(t))), collapse = "\n")
  expect_equal(csv(export_table("sleep-binned", plotted, "asleep", "mean", character(0))),
               csv(export_table("sleep-binned", binned, "asleep", "mean", character(0))))
  for (g in list(character(0), "day", c("day", "phase"))) {
    expect_equal(csv(export_table("sleep-binned-average", plotted, "asleep", "mean", g)),
                 csv(export_table("sleep-binned-average", binned, "asleep", "mean", g)), info = paste(g, collapse = "+"))
  }
  # the sleep summary computes its days from t
  expect_equal(sleep_by_day(plotted, scored), sleep_by_day(binned, scored))
})

test_that("a saved session opens with its days", {
  scored <- days_sleep()
  binned <- suppressWarnings(bin_dataset(scored, 30, SUMMARY_FUNCTIONS[["mean"]]))
  f <- tempfile(fileext = ".rds")
  saveRDS(list(data = binned, name = "x", query = NULL), f)
  s <- readRDS(f)
  plotted <- coerce_columns(data.table::as.data.table(behavr::rejoin(s$data)))
  expect_equal(levels(plotted$day), as.character(sort(unique(binned$day))))
  expect_equal(as.integer(as.character(plotted$day)), behavr::rejoin(binned)$day)
})
