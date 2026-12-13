context("right-click a plot to download its data")

# 3 flies, 2 genotypes, 3 bins of 30 min
shown <- data.table::data.table(
  id = rep(c("a", "b", "c"), each = 3),
  genotype = rep(c("wt", "wt", "mut"), each = 3),
  sex = rep(c("F", "M", "F"), each = 3),
  t = rep(c(0, 1800, 3600), 3),
  asleep = c(0, 0.5, 1, 1, 0.5, 0, 0.2, 0.2, 0.2)
)

test_that("t on the X axis: the mean, sd, sem and n of the flies in each group and bin, as the plot averages them", {
  target <- list(xvar = "t", yvar = "asleep", fill = "genotype")
  out <- esquisse_shown_data(shown, target)
  expect_equal(nrow(out), 6)
  expect_equal(names(out), c("genotype", "t", "t_unit", "t_seconds", "asleep_mean", "asleep_sd", "asleep_sem", "n_flies"))
  wt0 <- out[genotype == "wt" & t_seconds == 0]
  expect_equal(wt0$t, 0)
  expect_equal(wt0$asleep_mean, 0.5)
  expect_equal(wt0$asleep_sd, stats::sd(c(0, 1)))
  expect_equal(wt0$asleep_sem, stats::sd(c(0, 1)) / sqrt(2))
  expect_equal(wt0$n_flies, 2L)
  expect_equal(out[genotype == "wt" & t_seconds == 3600]$t, 1)
  expect_true(all(out$t_unit == "hours"))
  mut <- out[genotype == "mut"]
  expect_equal(mut$n_flies, rep(1L, 3))
  expect_true(all(is.na(mut$asleep_sd)))
})

test_that("the values are in the unit plotted (y_rescale) and the filters' columns are kept", {
  target <- list(xvar = "t", yvar = "asleep", facet = "genotype")
  y_axis <- sleep_y_axis("asleep", 30, "mean")
  out <- esquisse_shown_data(shown[sex == "F"], target, y_axis, quote(data[sex %in% "F", ]))
  expect_equal(out[genotype == "wt" & t_seconds == 3600]$asleep_mean, 30)
  expect_equal(out[genotype == "mut" & t_seconds == 0]$asleep_mean, 6)
  expect_equal(unique(out$y_unit), "Time asleep per 30 min bin (min)")
  expect_equal(unique(out$sex), "F")
  # another variable than the one rescaled: no unit, values as they are
  out2 <- esquisse_shown_data(shown, list(xvar = "t", yvar = "asleep"), list(var = "sum_distance", label = "x"))
  expect_false("y_unit" %in% names(out2))
  expect_equal(out2[t_seconds == 0]$asleep_mean, mean(c(0, 1, 0.2)))
  expect_equal(out2$n_flies, rep(3L, 3))
})

test_that("bouts in minutes (divisor)", {
  bouts <- data.table::data.table(id = c("a", "b"), t = 0, duration = c(600, 1200))
  out <- esquisse_shown_data(bouts, list(xvar = "t", yvar = "duration"), list(var = "duration", divisor = 60, label = "Bout duration (min)"))
  expect_equal(out$duration_mean, 15)
})

test_that("other plots (no t on the X axis): the rows plotted with the columns used", {
  out <- esquisse_shown_data(shown, list(xvar = "genotype", yvar = "asleep", fill = "sex"), NULL, quote(data[t >= 1800, ]))
  expect_equal(nrow(out), nrow(shown))
  expect_true(all(c("id", "genotype", "sex", "asleep", "t", "t_unit") %in% names(out)))
  expect_equal(max(out$t), 1)
})

test_that("one value per fly: one row per fly with its own value, no group statistics; the groups in their own file", {
  s <- data.table::data.table(id = factor(c("a", "b", "c")), genotype = c("wt", "wt", "mut"), sex = c("F", "M", "F"),
                              value = c(100, 200, NA), hours = 48)
  bars <- fly_values_shown(s, "asleep", NA, "genotype", "Minutes asleep", quote(data[sex %in% c("F", "M"), ]))
  expect_equal(nrow(bars), 3)
  expect_equal(names(bars), c("id", "genotype", "sex", "asleep", "hours", "value_label"))
  groups <- fly_values_shown(s, "asleep", "genotype", NULL, "Minutes asleep")
  expect_equal(nrow(groups), 2) # a fly without a value is not plotted
  expect_equal(names(groups), c("id", "genotype", "asleep", "hours", "value_label"))
  expect_equal(groups$asleep, c(100, 200))
  expect_false(any(grepl("group|mean|_sd|sem|all_flies", names(groups))))
  all <- fly_values_shown(s, "latency_first", NULL, NULL, "Latency (min)")
  expect_equal(names(all), c("id", "latency_first", "hours", "value_label"))
  summary <- group_summary_shown(s, "asleep", "genotype", "Minutes asleep")
  expect_equal(names(summary), c("genotype", "n_flies", "asleep_mean", "asleep_sd", "asleep_sem", "value_label"))
  expect_equal(summary$genotype, "wt") # mut has no value
  expect_equal(summary$asleep_mean, 150)
  expect_equal(summary$asleep_sem, stats::sd(c(100, 200)) / sqrt(2))
  one <- group_summary_shown(s, "latency_first")
  expect_equal(one$group, "All flies")
  expect_equal(one$n_flies, 2L)
})

test_that("file names: plot, variable and date", {
  expect_equal(plot_data_filename("sleep-plot", "asleep"), sprintf("sleep-plot_asleep_%s.csv", Sys.Date()))
  expect_equal(plot_data_filename("sleep-latency", NULL), sprintf("sleep-latency_%s.csv", Sys.Date()))
  expect_equal(plot_data_filename("a b", "x/y"), sprintf("a-b_x-y_%s.csv", Sys.Date()))
})

test_that("the plots have their hidden download link", {
  ui <- as.character(esquisseModuleUI("sleepPlot"))
  expect_true(grepl('data-plot="sleepPlot-esquisse-plooooooot-plot"', ui, fixed = TRUE))
  expect_true(grepl('id="sleepPlot-plot_data"', ui, fixed = TRUE))
  ui <- as.character(flySummaryUI("sleepSummary"))
  expect_true(grepl('data-plot="sleepSummary-plot"', ui, fixed = TRUE))
  expect_true(grepl('data-plot="sleepSummary-groups"', ui, fixed = TRUE))
  expect_true(grepl('data-plot="sleepLatency-plot"', as.character(sleepLatencyUI("sleepLatency")), fixed = TRUE))
  # 3.17.3: the plots of the groups also have "Download group summary (CSV)"
  expect_true(grepl('id="sleepSummary-groups_summary"[^>]*data-plot="sleepSummary-groups" data-label="Download group summary \\(CSV\\)"', ui))
  expect_true(grepl('id="sleepLatency-plot_summary"[^>]*data-label="Download group summary \\(CSV\\)"', as.character(sleepLatencyUI("sleepLatency"))))
  expect_true(grepl('id="sleepSummary-plot_data"[^>]*data-label="Download data \\(CSV\\)"', ui))
})

test_that("the downloads of the one value per fly plots", {
  binned <- function(id, k) {
    t <- seq(0, 86400 - 1800, by = 1800)
    data.table::data.table(id = id, t = t, asleep = ifelse(t >= 43200, 1, 0.5) * k)
  }
  meta <- data.table::data.table(id = c("a", "b", "c", "d"), machine_name = "ETHOSCOPE_001", region_id = 1:4,
                                 datetime = "2026-11-05 19:25:25", genotype = c("wt", "mut", "wt", "mut"), key = "id")
  d <- rbind(binned("a", 1), binned("b", 0.5), binned("c", 0.8), binned("d", 0.2))
  data.table::setkey(d, id)
  b <- behavr::behavr(d, meta)
  plot_rv <- reactiveValues(data = data.table::as.data.table(behavr::rejoin(b)), name = "x", code_filters = NULL)
  meta_rv <- reactiveValues(data = b)
  testServer(flySummaryServer, args = list(plot_rv = plot_rv, meta_rv = meta_rv, vars = "asleep",
                                           plot_y = reactive("asleep"), tab = "sleep"), {
    session$setInputs(var = "asleep", period = "total", fill = "genotype", group = "genotype")
    bars <- data.table::fread(output$plot_data)
    expect_equal(bars$asleep, (720 + 360) * c(1, 0.5, 0.8, 0.2))
    expect_true("genotype" %in% names(bars))
    groups <- data.table::fread(output$groups_data)
    expect_equal(groups$asleep, bars$asleep)
    expect_false(any(grepl("^group_", names(groups))))
    summary <- data.table::fread(output$groups_summary)
    expect_equal(summary$genotype, c("mut", "wt"))
    expect_equal(summary$n_flies, c(2L, 2L))
  })
})
