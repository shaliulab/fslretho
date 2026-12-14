context("right-click downloads: the values of each fly, checked against values computed here from the windows")

# 3.17.3: the per-fly downloads had the group mean, sd and sem repeated on every row, next to the value of the fly, and
# were read as the value of each fly. Here 6 flies that all differ (3 per genotype): every download must give each fly
# its own value, as computed independently from the scored windows (not from the binned data the app uses), and the
# group summary the mean, sd and sem of those values.

window <- 60
days <- 2
ids <- paste0("f", 1:6)
meta <- data.table::data.table(
  id = ids, machine_name = "ETHOSCOPE_001", region_id = 1:6, datetime = "2026-12-10 17:26:40",
  genotype = rep(c("wt", "mut"), each = 3), sex = c("F", "M", "F", "M", "F", "M"), key = "id"
)
# windows of 60 s over 2 days; each fly sleeps in its own blocks, so that every value differs between flies
scored <- data.table::rbindlist(lapply(seq_along(ids), function(k) {
  t <- seq(0, days * 86400 - window, by = window)
  zt <- (t %% 86400) / 3600
  asleep <- (zt >= 12 + 0.25 * k & zt < 12 + 0.25 * k + 2 + k / 2) |   # a night bout starting k/4 h after lights off
            (zt >= 3 & zt < 3 + k / 3) |                               # a day bout of k/3 h
            (t %% 7200 < 600 * k & zt >= 18)                           # short bouts late at night
  data.table::data.table(id = ids[k], t = t, asleep = asleep, interval = "default")
}))
data.table::setkey(scored, id)
scored_b <- behavr::behavr(scored, meta)

# the binned data of the plots (30 min bins, the fraction of each bin asleep), as the app bins it
bin <- 1800
binned <- scored[, .(asleep = mean(asleep)), by = .(id, t = floor(t / bin) * bin)]
data.table::setkey(binned, id)
binned_b <- behavr::behavr(binned, meta)
shown <- data.table::as.data.table(behavr::rejoin(binned_b))

# values computed here from the windows
own_sleep <- function(period, keep = ids) {
  s <- scored[id %in% keep]
  s[, light := (t %% 86400) < 43200]
  out <- switch(period,
    total = s[, .(v = sum(asleep) * window / 60), by = id],
    per_day = s[, .(v = sum(asleep) * window / 60 / (.N * window / 86400)), by = id],
    L = s[light == TRUE, .(v = sum(asleep) * window / 60 / (.N * window / 43200)), by = id],
    D = s[light == FALSE, .(v = sum(asleep) * window / 60 / (.N * window / 43200)), by = id])
  stats::setNames(out$v, out$id)
}
runs <- function() {
  s <- data.table::copy(scored)[order(id, t)]
  s[, run := cumsum(c(TRUE, asleep[-1] != asleep[-.N])), by = id]
  s[asleep == TRUE, .(start = t[1], duration = .N * window), by = .(id, run)]
}
own_latency <- function() {
  r <- runs()
  zt12 <- 43200 + 86400 * (0:(days - 1))
  per_night <- data.table::rbindlist(lapply(zt12, function(z) r[start >= z & start < z + 43200, .(latency = min(start) - z), by = id]))
  out <- per_night[, .(v = mean(latency) / 60), by = id]
  stats::setNames(out$v, out$id)
}
own_bouts <- function() {
  out <- runs()[, .(v = mean(duration) / 60), by = id]
  stats::setNames(out$v, out$id)
}
group_stats <- function(v) {
  g <- meta$genotype[match(names(v), meta$id)]
  data.table::data.table(genotype = g, v = unname(v))[, .(n = .N, mean = mean(v), sd = stats::sd(v), sem = stats::sd(v) / sqrt(.N)), by = genotype][order(genotype)]
}
check_fly_file <- function(f, col, expected) {
  expect_equal(nrow(f), length(expected))
  expect_equal(anyDuplicated(f$id), 0L)
  expect_equal(stats::setNames(f[[col]], f$id)[names(expected)], expected, tolerance = 1e-9)
  # the values differ: a mean of the group would not match
  expect_equal(data.table::uniqueN(f[[col]]), length(expected))
  expect_false(any(grepl("^group_|_mean$|_sd$|_sem$|^n_flies$|^all_flies$", names(f))))
}
check_group_file <- function(f, col, expected) {
  ref <- group_stats(expected)
  f <- f[order(genotype)]
  expect_equal(f$genotype, ref$genotype)
  expect_equal(f$n_flies, ref$n)
  expect_equal(f[[paste0(col, "_mean")]], ref$mean, tolerance = 1e-9)
  expect_equal(f[[paste0(col, "_sd")]], ref$sd, tolerance = 1e-9)
  expect_equal(f[[paste0(col, "_sem")]], ref$sem, tolerance = 1e-9)
}

test_that("Sleep tab, one value per fly and Groups: each fly's minutes of sleep, over the whole data, per day, L and D", {
  plot_rv <- reactiveValues(data = shown, name = "x", code_filters = NULL)
  testServer(flySummaryServer, args = list(plot_rv = plot_rv, meta_rv = reactiveValues(data = binned_b), vars = "asleep",
                                           plot_y = reactive("asleep"), tab = "sleep", full_rv = reactiveValues(data = shown)), {
    for (period in c("total", "per_day", "L", "D")) {
      session$setInputs(var = "asleep", period = period, fill = "genotype", group = "genotype")
      expected <- own_sleep(period)
      check_fly_file(data.table::fread(output$plot_data), "asleep", expected)
      check_fly_file(data.table::fread(output$groups_data), "asleep", expected)
      check_group_file(data.table::fread(output$groups_summary), "asleep", expected)
    }
    # an X axis that is not the colour: sex
    session$setInputs(period = "total", group = "sex")
    g <- data.table::fread(output$groups_data)
    check_fly_file(g, "asleep", own_sleep("total"))
    expect_equal(sort(unique(g$sex)), c("F", "M"))
    expect_equal(data.table::fread(output$groups_summary)$n_flies, c(3L, 3L))
  })
})

test_that("Sleep tab with a filter on the flies: only the flies kept, each with its own value", {
  keep <- meta[sex == "F", id]
  plot_rv <- reactiveValues(data = shown[sex == "F"], name = "x", code_filters = quote(data %>% filter(sex %in% "F")))
  testServer(flySummaryServer, args = list(plot_rv = plot_rv, meta_rv = reactiveValues(data = binned_b), vars = "asleep",
                                           plot_y = reactive("asleep"), tab = "sleep", full_rv = reactiveValues(data = shown)), {
    session$setInputs(var = "asleep", period = "per_day", fill = "genotype", group = "genotype")
    f <- data.table::fread(output$groups_data)
    check_fly_file(f, "asleep", own_sleep("per_day", keep))
    expect_true("sex" %in% names(f)) # the column of the filter
    check_group_file(data.table::fread(output$groups_summary), "asleep", own_sleep("per_day", keep))
  })
})

test_that("Sleep latency: each fly's own latency, the group summary by genotype and of all the flies", {
  plot_rv <- reactiveValues(data = shown, name = "x", code_filters = NULL)
  testServer(sleepLatencyServer, args = list(plot_rv = plot_rv, scored_rv = reactiveValues(data = scored_b), tab = "sleep"), {
    session$setInputs(kind = "first", group = "genotype")
    expected <- own_latency()
    f <- data.table::fread(output$plot_data)
    check_fly_file(f, "latency_first", expected)
    expect_equal(names(f)[1:3], c("id", "genotype", "latency_first"))
    check_group_file(data.table::fread(output$plot_summary), "latency_first", expected)
    session$setInputs(group = "")
    all <- data.table::fread(output$plot_summary)
    expect_equal(all$group, "All flies")
    expect_equal(all$latency_first_mean, mean(expected), tolerance = 1e-9)
    check_fly_file(data.table::fread(output$plot_data), "latency_first", expected)
  })
})

test_that("Bout tab, one value per fly and Groups: each fly's mean bout duration", {
  r <- runs()
  bouts <- reactiveValues(data = r[, .(id, t = start, duration)])
  plot_rv <- reactiveValues(data = data.table::as.data.table(r[, .(id, t = floor(start / bin) * bin, duration)]), name = "x", code_filters = NULL)
  testServer(flySummaryServer, args = list(plot_rv = plot_rv, meta_rv = reactiveValues(data = binned_b), vars = "duration",
                                           plot_y = reactive("duration"), bouts_rv = bouts, tab = "bout"), {
    session$setInputs(var = "duration", period = "total", fill = "genotype", group = "genotype")
    expected <- own_bouts()
    check_fly_file(data.table::fread(output$plot_data), "duration", expected)
    check_fly_file(data.table::fread(output$groups_data), "duration", expected)
    check_group_file(data.table::fread(output$groups_summary), "duration", expected)
  })
})

test_that("the first plot of the Sleep tab (t on the X axis): per bin, the mean, sd and sem of the flies of each genotype", {
  out <- esquisse_shown_data(shown, list(xvar = "t", yvar = "asleep", fill = "genotype"))
  ref <- scored[, .(a = mean(asleep)), by = .(id, t = floor(t / bin) * bin)]
  ref[, genotype := meta$genotype[match(id, meta$id)]]
  ref <- ref[, .(mean = mean(a), sd = stats::sd(a), n = .N), by = .(genotype, t)]
  m <- out[ref, on = c("genotype", t_seconds = "t")]
  expect_equal(nrow(m), nrow(ref))
  expect_equal(m$asleep_mean, m$mean, tolerance = 1e-9)
  expect_equal(m$asleep_sd, m$sd, tolerance = 1e-9)
  expect_equal(m$asleep_sem, m$sd / sqrt(m$n), tolerance = 1e-9)
  expect_equal(m$n_flies, m$n)
})

test_that("the Spectrogram (tiles of power by t and period): per t and period, the mean, sd and sem of the power of the flies", {
  spec <- data.table::data.table(
    id = rep(c("a", "b", "c"), each = 4), genotype = rep(c("wt", "wt", "mut"), each = 4),
    t = rep(c(0, 0, 3600, 3600), 3), period = rep(c(72000, 86400), 6),
    power = c(1, 5, 2, 6, 3, 9, 4, 10, 7, 7, 8, 8)
  )
  out <- esquisse_shown_data(spec, list(xvar = "t", yvar = "period"), z = "power")
  expect_equal(names(out)[1:10], c("t", "t_unit", "t_seconds", "period", "period_unit", "period_seconds", "power_mean", "power_sd", "power_sem", "n_flies"))
  expect_false("n_rows" %in% names(out))
  expect_equal(nrow(out), 4)
  ref <- spec[, .(mean = mean(power), sd = stats::sd(power), n = .N), by = .(t, period)][order(t, period)]
  expect_equal(out$power_mean, ref$mean)
  expect_equal(out$power_sd, ref$sd)
  expect_equal(out$power_sem, ref$sd / sqrt(ref$n))
  expect_equal(out$n_flies, rep(3L, 4))
  expect_equal(out$period, ref$period / 3600)
  # by genotype (fill)
  g <- esquisse_shown_data(spec, list(xvar = "t", yvar = "period", fill = "genotype"), z = "power")
  expect_equal(g[genotype == "mut" & t_seconds == 0 & period_seconds == 86400]$power_mean, 7)
  expect_true(is.na(g[genotype == "mut"]$power_sd[1]))
  # without z (other plots) as before
  expect_true("period_mean" %in% names(esquisse_shown_data(spec, list(xvar = "t", yvar = "period"))))
  # a fly with several rows at a t and period (as zeitgebr's CWT spectrogram had: the 15-min samples of a 30-min window)
  # counts once, with the mean of its rows: here fly a has 2 rows, b 1 and c 3 (3.17.4; 3.17.3 used the 6 rows)
  two <- data.table::data.table(id = c("a", "a", "b", "c", "c", "c"), t = 0, period = 86400, power = c(1, 3, 10, 4, 5, 6))
  o2 <- esquisse_shown_data(two, list(xvar = "t", yvar = "period"), z = "power")
  flies <- two[, .(power = mean(power)), by = id]$power
  expect_equal(o2$n_flies, 3L)
  expect_equal(o2$power_mean, mean(flies))
  expect_equal(o2$power_sd, stats::sd(flies))
  expect_equal(o2$power_sem, stats::sd(flies) / sqrt(3))
})

test_that("the CWT spectrogram has one row per t and period: the mean of the samples of each 30-min window (3.17.4)", {
  # 4 days sampled every 15 min, a 24 h rhythm and noise
  set.seed(1)
  t <- seq(0, behavr::days(4) - 1, by = behavr::mins(15))
  x <- sin(2 * pi * t / behavr::hours(24)) + stats::rnorm(length(t), sd = 0.3)
  args <- list(x, period_range = behavr::hours(c(16, 32)), sampling_rate = 1 / behavr::mins(15))
  fixed <- do.call(cwt_spectrogram_per_window, args)
  raw <- do.call(zeitgebr::cwt_spectrogram, args)
  # zeitgebr's result has the samples of each window: 2 per window (the first and last windows have 1)
  expect_equal(nrow(fixed), nrow(unique(raw[, .(t, period)])))
  expect_equal(max(raw[, .N, by = .(t, period)]$N), 2L)
  expect_equal(anyDuplicated(fixed[, .(t, period)]), 0L)
  expect_equal(names(fixed), c("t", "period", "power", "ridge"))
  ref <- raw[, .(power = mean(power)), by = .(t, period)]
  m <- fixed[ref, on = c("t", "period")]
  expect_equal(nrow(m), nrow(fixed))
  expect_equal(m$power, m$i.power, tolerance = 1e-12)
  expect_true(is.logical(fixed$ridge))
  expect_true(all(fixed[, sum(ridge), by = t]$V1 <= 1))
  # through compute_rhythm (spectrogram_standard on a behavr table): one row per fly, t and period
  dt <- behavr::behavr(data.table::data.table(id = rep(c("a", "b"), each = length(t)), t = rep(t, 2), asleep = c(x > 0, x < 0.2), key = "id"),
                       data.table::data.table(id = c("a", "b"), key = "id"))
  s <- compute_rhythm("Spectrogram", dt, "asleep", "Continuous wavelet transform", c(16, 32))
  expect_equal(anyDuplicated(s[, .(id, t, period)]), 0L)
  expect_equal(nrow(s), 2 * nrow(fixed))
})
