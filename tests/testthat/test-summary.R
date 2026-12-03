context("one value per fly")

# 2 days of 30 min bins; asleep the whole dark phase and half of the light phase
binned <- function(id) {
  t <- seq(0, 2 * 86400 - 1800, by = 1800)
  data.table::data.table(id = id, t = t, asleep = ifelse((t %% 86400) >= 43200, 1, 0.5))
}

meta <- data.table::data.table(
  id = c("c", "a", "b"), machine_name = c("ETHOSCOPE_002", "ETHOSCOPE_001", "ETHOSCOPE_001"),
  region_id = c(1L, 2L, 1L), datetime = "2026-11-05 19:25:25"
)

test_that("flies are sorted by date, machine and region", {
  expect_equal(sorted_flies(meta), c("b", "a", "c"))
})

test_that("minutes of sleep over the period, per day and per phase", {
  d <- rbind(binned("a"), binned("b"), binned("c"))
  total <- summarise_flies(d, meta, "asleep", "total")
  expect_equal(levels(total$id), c("b", "a", "c"))
  expect_equal(total$value, rep(2 * (720 + 360), 3)) # 2 days x (12 h dark + 6 h of the light phase)
  expect_equal(summarise_flies(d, meta, "asleep", "per_day")$value, rep(720 + 360, 3))
  expect_equal(summarise_flies(d, meta, "asleep", "D")$value, rep(720, 3))
  expect_equal(summarise_flies(d, meta, "asleep", "L")$value, rep(360, 3))
  expect_true("machine_name" %in% names(total))
})

test_that("other variables are averaged, bout durations in minutes", {
  d <- data.table::data.table(id = "a", t = c(0, 1800, 3600), duration = c(60, 120, 180), p_wake = c(0.1, NA, 0.3))
  expect_equal(summarise_flies(d, meta, "duration")$value, 2)
  expect_equal(summarise_flies(d, meta, "p_wake")$value, 0.2)
})

test_that("minutes of sleep per day and phase add up to the total of the bar plot", {
  total <- function(d, m) summarise_flies(d, m, "asleep", "total")[order(as.character(id)), value]
  # 2.5 days from ZT 10:00, so that the light phase of day 1 has 2 h of data
  t <- seq(36000, 36000 + 2.5 * 86400 - 10, by = 10)
  set.seed(1)
  scored <- data.table::rbindlist(lapply(c("a", "b"), function(id) {
    data.table::data.table(id = id, t = t, interval = "default", asleep = rep(runif(ceiling(length(t) / 30)) < 0.4, each = 30)[seq_along(t)])
  }))
  # b has no data in the dark phase of day 2
  scored <- scored[!(id == "b" & t >= 129600 & t < 172800)]
  data.table::setkey(scored, id)
  behavr::setbehavr(scored, data.table::data.table(id = c("a", "b"), key = "id"))
  by_hand <- data.table::as.data.table(scored)[, .(m = sum(asleep) / 6), by = .(id, day = floor(t / 86400) + 1, phase = ifelse(t %% 86400 < 43200, "L", "D"))]
  pick <- function(i, d, p) { x <- by_hand[id == i & day == d & phase == p, m]; if (length(x) == 0) NA_real_ else x }
  # bins of 25 and 35 min cross ZT12 and ZT24
  for (minutes in c(5, 30, 25, 35, 50)) {
    b <- bin_dataset(scored, minutes, mean)
    out <- sleep_by_day(b, scored)
    expect_equal(names(out), c("id", "day", "sleep_min_L", "sleep_min_D", "sleep_min", "data_min_L", "data_min_D"))
    expect_equal(out$day, c(1:3, 1:3))
    expect_equal(out[, sum(sleep_min), by = id]$V1, total(b, behavr::meta(scored)))
    expect_equal(out$sleep_min, rowSums(out[, .(sleep_min_L, sleep_min_D)], na.rm = TRUE))
    # minutes of data: the windows, whatever the bins. Day 1 starts at ZT10, and the data ends at ZT22 of day 3
    expect_equal(out$data_min_L, rep(c(120, 720, 720), 2))
    expect_equal(out$data_min_D, c(720, 720, 600, 720, 0, 600))
    # the phase without data is empty
    expect_equal(is.na(out$sleep_min_D), out$id == "b" & out$day == 2)
    expect_false(anyNA(out$sleep_min_L))
    # the minutes are in the phase where they were slept (b: a bin with part of its data counts as whole in the plot)
    for (i in which(out$id == "a" | out$day == 2 & minutes %in% c(5, 30))) {
      full <- minutes %in% c(5, 30) || out$day[i] == 2
      if (full) expect_equal(out$sleep_min_L[i], pick(out$id[i], out$day[i], "L"))
      if (full) expect_equal(out$sleep_min_D[i], pick(out$id[i], out$day[i], "D"))
    }
  }
  # day and phase are those of the binned data, also with its filters
  b <- bin_dataset(scored, 30, mean)
  only <- data.table::as.data.table(b)[day == 2 & phase == "L"]
  out <- sleep_by_day(only, scored)
  expect_equal(out$day, c(2L, 2L))
  expect_true(all(is.na(out$sleep_min_D)))
  # the data of the bins shown
  expect_equal(out$data_min_L, c(720, 720))
  expect_equal(out$data_min_D, c(0, 0))
  # a partial phase shows its length in windows, not in bins
  short <- scored[id == "a" & t < 43200 + 100]
  expect_equal(sleep_by_day(bin_dataset(short, 30, mean), short)$data_min_D, 100 / 60)
  expect_equal(out$sleep_min_L, only[, sum(asleep) * 30, by = id]$V1)
  # awake is 0, not empty
  awake <- data.table::copy(scored)[, asleep := FALSE]
  out <- sleep_by_day(bin_dataset(awake, 25, mean), awake)
  expect_equal(out$sleep_min, rep(0, 6))
  expect_equal(sum(is.na(out$sleep_min_D)), 1)
  expect_null(sleep_by_day(only[0], scored))
})

test_that("minutes of sleep per day and phase with an SD that has its own window length", {
  scored <- data.table::data.table(id = "a", t = c(seq(0, 43190, by = 10), seq(43200, 86340, by = 60)))
  scored[, `:=`(interval = ifelse(t < 43200, "default", "sd"), asleep = t >= 43200 - 300 & t < 43200 + 600)]
  data.table::setkey(scored, id)
  behavr::setbehavr(scored, data.table::data.table(id = "a", sd_scored = TRUE, key = "id"))
  for (minutes in c(30, 25, 50)) {
    out <- sleep_by_day(bin_dataset(scored, minutes, mean), scored)
    expect_equal(unlist(out[, -"id"]), c(day = 1, sleep_min_L = 5, sleep_min_D = 10, sleep_min = 15, data_min_L = 720, data_min_D = 720))
  }
})

test_that("the bout summary has the mean of the bar plot, and the longest and shortest of the single bouts", {
  set.seed(3)
  ids <- c("a", "b", "c", "never")
  scored <- data.table::rbindlist(lapply(ids, function(id) {
    asleep <- id != "never" & rep(runif(900) < 0.5, rgeom(900, 0.02) + 1)[seq_len(2.2 * 8640)] %in% TRUE
    data.table::data.table(id = id, t = 10 * (seq_along(asleep) - 1), interval = "default", asleep = asleep)
  }))
  data.table::setkey(scored, id)
  meta <- data.table::data.table(id = ids, genotype = c("wt", "wt", "mut", "mut"), region_id = 1:4, key = "id")
  behavr::setbehavr(scored, meta)
  bouts <- compute_bouts(scored)
  for (minutes in c(30, 25)) for (fun in c("mean", "median")) {
    binned <- data.table::as.data.table(bin_dataset(bouts, minutes, SUMMARY_FUNCTIONS[[fun]], sleep_minutes = FALSE))
    for (shown in list(binned, binned[day == 2])) for (period in SUMMARY_PERIODS) {
      listed <- bouts_shown(bouts, shown, minutes * 60)
      old <- summarise_flies(shown, meta, "duration", period)
      out <- export_table("bouts-summary", bout_durations_by_fly(old, listed, meta, ids, period, minutes * 60))
      expect_equal(names(out), c("id", "mean_bout_duration_minutes", "max_bout_duration_minutes", "min_bout_duration_minutes"))
      expect_equal(out$id, ids)
      expect_equal(out[id != "never", mean_bout_duration_minutes], old[match(c("a", "b", "c"), as.character(id)), value])
      # by hand, from the file with one row per bout
      file <- as.data.frame(export_table("bouts-one-per-row", listed))
      start <- floor(file$t / (minutes * 60)) * minutes * 60
      if (period %in% c("L", "D")) file <- file[(start %% 86400 < 43200) == (period == "L"), ]
      for (i in c("a", "b", "c")) {
        expect_equal(out[id == i, max_bout_duration_minutes], max(file$bout_duration_s[file$id == i]) / 60)
        expect_equal(out[id == i, min_bout_duration_minutes], min(file$bout_duration_s[file$id == i]) / 60)
      }
      expect_true(all(out[id != "never", min_bout_duration_minutes <= mean_bout_duration_minutes + 1e-9 &
                                           mean_bout_duration_minutes <= max_bout_duration_minutes + 1e-9]))
      # a fly without sleep bouts is there, with empty values
      expect_true(all(is.na(out[id == "never", -"id"])))
    }
  }
  path <- tempfile()
  data.table::fwrite(out, path)
  expect_match(readLines(path)[5], "^never,,,$")
})

test_that("flies without sleep bouts follow the filters of the plot", {
  meta <- data.table::data.table(id = c("a", "b", "never"), genotype = c("wt", "mut", "mut"), region_id = 1:3, age = c(5, 6, 7),
                                 file_info = list(1, 2, 3), key = "id")
  expect_equal(flies_passing_filters(meta), c("a", "b", "never"))
  # only the filters on the metadata count
  expect_equal(flies_passing_filters(meta, quote(my %>% filter(t >= 3600 & t <= 7200) %>% filter(day %in% 2L))), c("a", "b", "never"))
  expect_equal(flies_passing_filters(meta, quote(my %>% filter(genotype %in% "wt") %>% filter(day %in% 2L))), "a")
  expect_equal(flies_passing_filters(meta, quote(my %>% filter(!(genotype %in% "wt")) %>% filter(age >= 5.5 & age <= 6.5 | is.na(age)))), "b")
  expect_equal(flies_passing_filters(meta, quote(my %>% filter(region_id %in% c("1", "3")))), c("a", "never"))
})

test_that("the bout summary follows the plot and the period", {
  meta <- data.table::data.table(id = c("a", "b", "never"), genotype = c("wt", "mut", "mut"), key = "id")
  loaded <- dataset_rv(); summary_rv <- dataset_rv(); listed <- dataset_rv(); plot_rv <- shiny::reactiveValues(code_filters = NULL)
  data <- data.table::data.table(id = c("a", "b", "never"), t = 0, key = "id")
  behavr::setbehavr(data, meta)
  testServer(boutDurationsServer, args = list(summary_rv = summary_rv, bouts_rv = listed, binned_rv = list(bin_length = 1800),
                                              plot_rv = plot_rv, meta_rv = loaded), {
    set_dataset(loaded, data, "my.csv")
    set_dataset(listed, data.table::data.table(id = c("a", "a", "b"), t = c(100, 50000, 200), duration = c(600, 1200, 300)), "my.csv")
    s <- data.table::data.table(id = c("a", "b"), value = c(15, 5))
    data.table::setattr(s, "period", "total")
    set_dataset(summary_rv, s, "my.csv")
    session$flushReact()
    expect_equal(output_rv$data$max, c(20, 5, NA))
    expect_equal(output_rv$data$min, c(10, 5, NA))
    s <- data.table::data.table(id = "b", value = 5)
    data.table::setattr(s, "period", "L")
    plot_rv$code_filters <- quote(my %>% filter(genotype %in% "mut"))
    set_dataset(listed, listed$data[id == "b"], "my.csv")
    set_dataset(summary_rv, s, "my.csv")
    session$flushReact()
    expect_equal(output_rv$data$id, c("b", "never"))
    expect_equal(output_rv$data$mean, c(5, NA))
  })
})
