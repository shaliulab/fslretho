context("sleep per day: divided by the days of data within the time and day filters (3.13.2)")

meta <- data.table::data.table(
  id = c("a", "b", "c"), machine_name = c("ETHOSCOPE_001", "ETHOSCOPE_001", "ETHOSCOPE_002"),
  region_id = c(1L, 2L, 1L), date = "2026-11-05", genotype = c("wt", "mut", "wt")
)
# 30 min bins; asleep the whole dark phase and half of the light phase
binned <- function(id, days = 3) {
  t <- seq(0, days * 86400 - 1800, by = 1800)
  d <- data.table::data.table(id = id, t = t, asleep = ifelse((t %% 86400) >= 43200, 1, 0.5))
  add_day_phase(d)
}
all_binned <- function() rbind(binned("a"), binned("b"), binned("c"))
filters <- function(...) {
  code <- quote(data)
  for (s in list(...)) code <- call("%>%", code, call("filter", s))
  code
}
# the data shown in the plot: the data before the filters, with the filters applied (as esquisse does)
shown <- function(d, code) {
  f <- data.table::copy(d)
  f[["t (hours)"]] <- f$t / 3600
  while (is.call(code) && identical(code[[1]], as.name("%>%"))) {
    f <- f[eval(code[[3]][[2]], f, baseenv()) %in% TRUE]
    code <- code[[2]]
  }
  f[["t (hours)"]] <- NULL
  f
}
values <- function(d, period, code = NULL, var = "asleep", m = meta) {
  s <- summarise_flies(shown(d, code), m, var, period, full = d, code = code)
  s[order(as.character(id)), value]
}
old_values <- function(d, period, code = NULL, var = "asleep") {
  s <- summarise_flies(shown(d, code), meta, var, period)
  s[order(as.character(id)), value]
}

test_that("without filters, the values are those of 3.13.1", {
  d <- all_binned()
  for (period in c("total", "per_day", "L", "D")) {
    expect_equal(values(d, period), old_values(d, period))
  }
  expect_equal(values(d, "per_day"), rep(720 + 360, 3))
  expect_equal(values(d, "L"), rep(360, 3))
  expect_equal(values(d, "D"), rep(720, 3))
  # with a time filter only, too (the denominator is the same span)
  code <- filters(quote(`t (hours)` >= 12 & `t (hours)` <= 59.5))
  for (period in c("total", "per_day", "L", "D")) expect_equal(values(d, period, code), old_values(d, period, code))
  # the other variables (means) do not change
  d$p_wake <- rep(c(0.1, 0.3), length.out = nrow(d))
  code <- filters(quote(phase %in% "L"))
  for (period in c("total", "per_day", "L")) expect_equal(values(d, period, code, "p_wake"), old_values(d, period, code, "p_wake"))
})

test_that("a phase filter keeping L: per day is the light sleep of whole days; L per day as before; D per day empty", {
  d <- all_binned()
  code <- filters(quote(phase %in% "L"))
  # 3 x 360 min of light sleep over 3 days (before: over 36 h = 1.5 days, twice as much)
  expect_equal(values(d, "per_day", code), rep(360, 3))
  expect_equal(old_values(d, "per_day", code), rep(720, 3))
  expect_equal(values(d, "L", code), rep(360, 3))
  s <- summarise_flies(shown(d, code), meta, "asleep", "D", full = d, code = code)
  expect_equal(nrow(s), 3)
  expect_true(all(is.na(s$value)))
  expect_true(attr(s, "empty_phase"))
  text <- window_flies_text(shown(d, code), "asleep", "D", s, code)
  expect_match(text, "no value. Over is the dark phase, but the phase filter of the plot above keeps no bin of the dark phase: the values are empty (not 0).", fixed = TRUE)
  # the total does not change
  expect_equal(values(d, "total", code), old_values(d, "total", code))
  # the reverse
  code <- filters(quote(phase %in% "D"))
  expect_equal(values(d, "per_day", code), rep(720, 3))
  expect_true(all(is.na(values(d, "L", code))))
})

test_that("a value filter on asleep does not shrink the days", {
  d <- all_binned()
  code <- filters(quote(asleep >= 0.6 & asleep <= 1))
  # only the dark bins are kept: 720 min a day, over 3 days
  expect_equal(values(d, "per_day", code), rep(720, 3))
  expect_equal(values(d, "D", code), rep(720, 3))
  # no light bin is kept: no sleep in the light phases kept, over 3 light phases
  expect_equal(values(d, "L", code), rep(0, 3))
  s <- summarise_flies(shown(d, code), meta, "asleep", "per_day", full = d, code = code)
  expect_equal(s$hours, rep(72, 3))
  expect_equal(s$hours_shown, rep(36, 3))
})

test_that("a day filter: the days kept; with a phase filter too", {
  d <- all_binned()
  code <- filters(quote(day %in% c("1", "2")))
  expect_equal(values(d, "per_day", code), rep(720 + 360, 3))
  expect_equal(summarise_flies(shown(d, code), meta, "asleep", "per_day", full = d, code = code)$hours, rep(48, 3))
  code <- filters(quote(day %in% c("1", "2")), quote(phase %in% "L"))
  expect_equal(values(d, "per_day", code), rep(360, 3))
  # with the time column as datamods writes it
  code <- filters(quote(`t (hours)` >= 0 & `t (hours)` <= 23.5), quote(phase %in% "L"))
  expect_equal(values(d, "per_day", code), rep(360, 3))
})

test_that("a fly whose recording ends early uses its own hours; metadata filters only choose flies", {
  d <- rbind(binned("a"), binned("b"), binned("c", days = 1))
  code <- filters(quote(phase %in% "L"))
  s <- summarise_flies(shown(d, code), meta, "asleep", "per_day", full = d, code = code)
  s <- s[order(as.character(id))]
  expect_equal(s$hours, c(72, 72, 24))
  expect_equal(s$value, rep(360, 3))
  code <- filters(quote(genotype %in% "wt"), quote(phase %in% "L"))
  f <- shown(d, filters(quote(phase %in% "L")))[id %in% c("a", "c")]
  s <- summarise_flies(f, meta, "asleep", "per_day", full = d, code = code)
  expect_equal(sort(as.character(s$id)), c("a", "c"))
  expect_equal(s$value, rep(360, 2))
})

test_that("the window line gives the hours the values are divided by", {
  d <- all_binned()
  code <- filters(quote(phase %in% "L"))
  f <- shown(d, code)
  text <- window_flies_text(f, "asleep", "per_day", summarise_flies(f, meta, "asleep", "per_day", full = d, code = code), code)
  expect_match(text, "3 flies (36 h of data shown per fly)", fixed = TRUE)
  expect_match(text, "divided by the days of data of each fly within the time and day filters (72 h of data per fly in that span, divided by 24); phase and value filters do not change these days.", fixed = TRUE)
  text <- window_flies_text(f, "asleep", "L", summarise_flies(f, meta, "asleep", "L", full = d, code = code), code)
  expect_match(text, "(36 h of light data per fly in that span, divided by 12)", fixed = TRUE)
})

test_that("the per-fly download follows the plot; the Sleep summary by day does not change", {
  d <- all_binned()
  code <- filters(quote(phase %in% "L"))
  s <- summarise_flies(shown(d, code), meta, "asleep", "per_day", full = d, code = code)
  data.table::setattr(s, "value_label", summary_label("asleep", "per_day"))
  out <- export_table("sleep-summary-flies", s)
  expect_equal(names(out), c("id", "sleep_per_day_minutes"))
  expect_equal(out$sleep_per_day_minutes, rep(360, 3))
  # by day: its own computation, from the bins shown
  scored <- data.table::rbindlist(lapply(c("a", "b", "c"), function(i) {
    t <- seq(0, 3 * 86400 - 60, by = 60)
    data.table::data.table(id = i, t = t, interval = "default", asleep = (t %% 86400) >= 43200 | (t %% 1800) < 900)
  }))
  by_day <- sleep_by_day(shown(d, code), scored)
  expect_equal(unique(by_day$sleep_min_L), 360)
  expect_true(all(is.na(by_day$sleep_min_D)))
})

test_that("the module divides by the days of the data before the filters (full_rv), and the download follows", {
  loaded <- dataset_rv()
  plot_rv <- dataset_rv()
  full_rv <- dataset_rv()
  d <- all_binned()
  scored <- data.table::data.table(id = rep(c("a", "b", "c"), each = 3 * 1440), t = rep(seq(0, 3 * 86400 - 60, by = 60), 3))
  scored[, asleep := (t %% 86400) >= 43200]
  scored <- behavr::behavr(data.table::setkey(scored, id), data.table::setkey(data.table::copy(meta), id))
  server <- function(input, output, session) {
    out <- flySummaryServer("summary", plot_rv, loaded, vars = "asleep", plot_y = reactive("asleep"), tab = "sleep", full_rv = full_rv)
    session$userData$out <- out
  }
  testServer(server, {
    set_dataset(loaded, scored, "my.csv")
    set_dataset(full_rv, d, "my.csv")
    code <- filters(quote(phase %in% "L"))
    plot_rv$code_filters <- code
    set_dataset(plot_rv, shown(d, code), "my.csv")
    session$setInputs(`summary-var` = "asleep", `summary-period` = "per_day", `summary-group` = "genotype", `summary-fill` = "genotype")
    session$flushReact()
    s <- session$userData$out$data
    expect_equal(s[order(as.character(id)), value], rep(360, 3))
    expect_equal(export_table("sleep-summary-flies", s)$sleep_per_day_minutes, rep(360, 3))
    expect_match(output$`summary-window`, "(72 h of data per fly in that span, divided by 24)", fixed = TRUE)
    session$setInputs(`summary-period` = "D")
    session$flushReact()
    expect_true(all(is.na(session$userData$out$data$value)))
    expect_match(output$`summary-window`, "the values are empty (not 0)", fixed = TRUE)
    output$`summary-plot`
  })
})
