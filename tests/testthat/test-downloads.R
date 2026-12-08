context("downloads")

test_that("downloads have id, t and a descriptive value column", {
  binned <- data.table::data.table(id = "a", t = c(0, 1800), asleep = c(0.2, 0.4), moving = c(0.8, 0.6), genotype = "wt")
  expect_equal(names(export_table("sleep-binned", binned, y = "asleep", fun = "mean")),
               c("id", "t", "fraction_of_time_asleep", "fraction_of_time_moving"))
  # the plotted variable comes first
  expect_equal(names(export_table("sleep-binned", binned, y = "moving", fun = "median")), c("id", "t", "median_moving", "median_asleep"))
  expect_equal(names(binned), c("id", "t", "asleep", "moving", "genotype")) # the app's data is not modified

  # every binned sleep variable, with the interval, whatever is on the Y axis
  full <- data.table::data.table(
    id = "a", interval = c("default", "sd"), t = 0, asleep = 0.5, moving = 0.5, interactions = 2, p_wake = 0.1,
    p_doze = 0.2, n_inactive = 10, n_active = 10, day = 1L, phase = "L", genotype = "wt",
    sleep_min = 15, is_interpolated = 0, sd_on = c(FALSE, TRUE)
  )
  out <- export_table("sleep-binned", full, y = "p_doze", fun = "mean")
  expect_equal(names(out), c("id", "t", "p_doze", "interval", "fraction_of_time_asleep", "sleep_minutes", "p_wake",
                             "n_inactive", "n_active", "mean_sd_interactions_per_window", "fraction_of_time_moving",
                             "fraction_of_windows_interpolated", "sd_on"))
  # only the variables summarised with the summary function change name
  expect_equal(names(export_table("sleep-binned", full, y = "asleep", fun = "max"))[3:7],
               c("max_asleep", "interval", "sleep_minutes", "p_wake", "n_inactive"))
  expect_equal(out$interval, c("default", "sd"))
  expect_equal(names(export_table("bouts", data.table::data.table(id = "a", t = 0, duration = 60, asleep = TRUE), y = "duration")),
               c("id", "t", "mean_bout_duration_s"))

  summary <- data.table::data.table(id = "a", genotype = "wt", value = 600, hours = 48)
  data.table::setattr(summary, "value_label", "Sleep per day (min)")
  expect_equal(names(export_table("sleep-summary-flies", summary)), c("id", "sleep_per_day_minutes"))

  pg <- data.table::data.table(id = "a", period = behavr::hours(c(23, 24)), power = 1:2, signif_threshold = 1)
  out <- export_table("periodogram", pg)
  expect_equal(names(out), c("id", "period_h", "power"))
  expect_equal(out$period_h, c(23, 24))
  expect_false("period_h" %in% names(pg))
})

test_that("the average of flies is that of the binned file", {
  set.seed(1)
  binned <- data.table::CJ(id = letters[1:5], t = seq(0, 5) * 1800)
  binned[, `:=`(asleep = runif(.N), p_wake = runif(.N), interval = "default", genotype = ifelse(id %in% c("a", "b", "c"), "wt", "mut"),
                sex = ifelse(id %in% c("a", "d"), "f", "m"), sd_on = FALSE)]
  # missing bins (no row), and bins without a value
  binned <- binned[!(id == "a" & t == 1800) & !(id %in% c("d", "e") & t == 3600)]
  binned[id == "b" & t == 0, asleep := NA]

  # computed by hand from the file that already existed
  by_hand <- function(groups = NULL) {
    path <- tempfile(fileext = ".csv")
    data.table::fwrite(export_table("sleep-binned", binned, y = "asleep"), path)
    f <- as.data.frame(data.table::fread(path))
    f$group <- if (is.null(groups)) "all" else do.call(paste, as.list(as.data.frame(binned)[match(f$id, binned$id), groups, drop = FALSE]))
    f <- f[!is.na(f$fraction_of_time_asleep), ]
    parts <- split(f$fraction_of_time_asleep, paste(f$group, f$t))
    data.frame(key = names(parts), mean = sapply(parts, mean), n = lengths(parts), sd = sapply(parts, sd),
               sem = sapply(parts, function(x) sd(x) / sqrt(length(x))), row.names = NULL)
  }
  check <- function(out, groups = NULL) {
    h <- by_hand(groups)
    key <- paste(if (is.null(groups)) "all" else do.call(paste, as.list(out[, groups, with = FALSE])), out$t)
    expect_setequal(key, h$key)
    h <- h[match(key, h$key), ]
    expect_equal(out$fraction_of_time_asleep, h$mean)
    expect_equal(out$n_flies, h$n)
    expect_equal(out$sd, h$sd)
    expect_equal(out$sem, h$sem)
  }

  all <- export_table("sleep-binned-average", binned, y = "asleep")
  expect_equal(names(all), c("t", "interval", "fraction_of_time_asleep", "n_flies", "sd", "sem", "p_wake", "p_wake_n", "p_wake_sd", "p_wake_sem"))
  expect_equal(all$n_flies, c(4, 4, 3, 5, 5, 5))
  check(all)
  by_genotype <- export_table("sleep-binned-average", binned, y = "asleep", groups = "genotype")
  expect_equal(names(by_genotype)[1:2], c("genotype", "t"))
  # no row for a bin without flies of the group
  expect_equal(nrow(by_genotype), 11)
  check(by_genotype, "genotype")
  check(export_table("sleep-binned-average", binned, y = "asleep", groups = c("genotype", "sex")), c("genotype", "sex"))

  # one fly: sd and sem are empty in the file
  path <- tempfile(fileext = ".csv")
  data.table::fwrite(export_table("sleep-binned-average", binned[id == "c"], y = "asleep"), path)
  expect_match(readLines(path)[2], "^0,default,[0-9.]+,1,,,[0-9.]+,1,,$")
  # a bin without any value
  out <- export_table("sleep-binned-average", binned[id == "b"], y = "asleep")
  expect_equal(out$n_flies, c(0, 1, 1, 1, 1, 1))
  expect_true(is.na(out$fraction_of_time_asleep[1]) && !is.nan(out$fraction_of_time_asleep[1]))
  # the plotted variable, with the name of the binned file
  expect_equal(names(export_table("sleep-binned-average", binned, y = "asleep", fun = "median"))[3], "median_asleep")
  expect_equal(export_table("sleep-binned-average", binned, y = "p_wake")$p_wake, binned[order(t), mean(p_wake), by = t]$V1)
  # flies scored with the SD parameters and the others are averaged apart
  two <- rbind(binned, data.table::copy(binned)[t == 0][, interval := "sd"])
  expect_equal(nrow(export_table("sleep-binned-average", two, y = "asleep")), 7)
  # a metadata column with the name of a result
  expect_equal(names(export_table("sleep-binned-average", data.table::copy(binned)[, sd := sex], y = "asleep", groups = "sd")),
               c("sd", "t", "interval", "fraction_of_time_asleep", "n_flies", "sd.1", "sem", "p_wake", "p_wake_n", "p_wake_sd", "p_wake_sem"))
})

test_that("the average of flies has moving, P(Wake), P(Doze) and interactions, each with its own number of flies", {
  set.seed(2)
  binned <- data.table::CJ(id = letters[1:6], t = seq(0, 7) * 1800)
  binned[, `:=`(asleep = runif(.N), moving = runif(.N), interactions = runif(.N, 0, 3), p_wake = runif(.N), p_doze = runif(.N),
                interval = "default", genotype = ifelse(id %in% c("a", "b", "c"), "wt", "mut"))]
  # undefined for some flies, for all but one, and for all
  binned[id %in% c("a", "b") | t == 1800 & id != "c" | t == 3600, p_wake := NA]
  binned[sample(.N, 20) , p_doze := NA]
  path <- tempfile(fileext = ".csv")
  for (fun in c("mean", "median")) for (y in c("asleep", "p_wake", "moving")) for (groups in list(character(0), "genotype")) {
    out <- export_table("sleep-binned-average", binned, y = y, fun = fun, groups = groups)
    expect_equal(anyDuplicated(names(out)), 0)
    # the first columns are those of always
    expect_equal(names(out)[1:(length(groups) + 6)], c(groups, "t", "interval", binned_column_name(y, fun), "n_flies", "sd", "sem"))
    data.table::fwrite(export_table("sleep-binned", binned, y = "asleep", fun = fun), path)
    f <- as.data.frame(data.table::fread(path))
    f$genotype <- ifelse(f$id %in% c("a", "b", "c"), "wt", "mut")
    for (v in c("moving", "p_wake", "p_doze", "interactions")) {
      col <- binned_column_name(v, fun)
      for (i in seq_len(nrow(out))) {
        x <- f[[col]][f$t == out$t[i] & (if (length(groups) == 0) TRUE else f$genotype == out$genotype[i])]
        x <- x[!is.na(x)]
        expect_equal(out[[paste0(col, "_n")]][i], length(x))
        expect_equal(out[[col]][i], if (length(x) > 0) mean(x) else NA_real_)
        expect_equal(out[[paste0(col, "_sd")]][i], if (length(x) > 1) sd(x) else NA_real_)
        expect_equal(out[[paste0(col, "_sem")]][i], if (length(x) > 1) sd(x) / sqrt(length(x)) else NA_real_)
      }
      expect_false(any(is.nan(out[[col]])))
    }
    if (y == "p_wake") expect_equal(out$n_flies, out$p_wake_n)
  }
  # without one of the variables, its columns are left out, as in the binned file
  out <- export_table("sleep-binned-average", binned[, !c("interactions", "moving")], y = "asleep")
  expect_false(any(grepl("interactions|moving", names(out))))
  # DAM data: interactions does not exist
  expect_true(all(c("p_wake_n", "fraction_of_time_moving_sem") %in%
                    names(export_table("sleep-binned-average", binned[, !"interactions"], y = "asleep"))))
})

test_that("the groups averaged are those of the plot", {
  data <- data.table::data.table(id = "a", t = 0, asleep = 1, p_wake = 1, genotype = "wt", sex = "f", phase = "L")
  expect_equal(plot_groups(NULL, data), character(0))
  expect_equal(plot_groups(list(xvar = "t", yvar = "asleep", fill = NULL), data), character(0))
  expect_equal(plot_groups(list(xvar = "t", yvar = "asleep", color = "genotype", fill = "genotype", facet = list("sex", "phase")), data),
               c("genotype", "sex", "phase"))
  # measured variables, and columns of another dataset, are not groups
  expect_equal(plot_groups(list(yvar = "asleep", color = "p_wake", size = "t", facet_row = "line"), data), character(0))
})

test_that("every download has details and an example table", {
  expect_setequal(names(DOWNLOAD_DETAILS), c("dbfiles", names(DOWNLOADS)))
  for (d in DOWNLOAD_DETAILS) expect_true(all(c("title", "summary", "needs", "description", "row", "from") %in% names(d)))
  dir <- file.path(testthat::test_path(), "..", "..", "inst", "download_examples")
  if (!dir.exists(dir)) dir <- download_examples_dir()
  for (name in names(DOWNLOADS)) {
    example <- read_download_example(name, dir)
    expect_false(is.null(example), info = name)
    # the example has the columns of the download
    expect_equal(names(example)[1], if (name == "sleep-binned-average") "t" else "id", info = name)
  }
  expect_null(read_download_example("not-a-download", dir))
})

test_that("the sampling of an example is shown in words", {
  expect_equal(example_sampling(data.table::data.table(id = "a", t = c("0", "1800", "3600"))), "t every 30 min")
  expect_equal(example_sampling(data.table::data.table(id = "a", t = c("0", "10", "20"))), "t every 10 s")
  expect_equal(example_sampling(data.table::data.table(id = "a", t = c("0", "30", "70"))), "t every ~35 s")
  expect_equal(example_sampling(data.table::data.table(id = "a", period_h = c("16", "16.1", "16.2"))), "period every 6 min")
  expect_null(example_sampling(data.table::data.table(id = c("a", "b"), value = c("1", "2"))))
})

test_that("every dataset has a card with a working download, and so does the menu", {
  d <- data.table::data.table(id = "a", t = c(0, 1800), asleep = c(0.123456789, 0.4), x = 1, y = 2, duration = 60, interval = "default",
                              period = 3600, power = 1, value = 5, nights = 1, mean = 2, max = 3, min = 1)
  datasets <- lapply(stats::setNames(names(DOWNLOADS), names(DOWNLOADS)), function(x) reactiveValues(data = d, name = "my.csv"))
  cards <- as.character(downloadCardsUI("downloads"))
  menu <- as.character(downloadsUI("downloads"))
  for (name in names(DOWNLOAD_DETAILS)) {
    expect_match(cards, sprintf('id="downloads-card_%s"', name), fixed = TRUE)
    expect_match(cards, sprintf('id="downloads-state_%s"', name), fixed = TRUE)
    expect_match(menu, sprintf('id="downloads-%s"', name), fixed = TRUE)
  }
  expect_equal(lengths(gregexpr('class="fsl-download-card"', cards, fixed = TRUE)), length(DOWNLOAD_DETAILS))

  testServer(downloadsServer, args = list(datasets = datasets, loaded = reactiveValues(data = d, name = "my.csv")), {
    for (name in names(DOWNLOADS)) {
      from_card <- output[[paste0("card_", name)]]
      expect_equal(basename(from_card), paste0(dataset_basename("my.csv"), "-", name, ".csv"))
      # the file is the table, not the preview
      expected <- tempfile()
      data.table::fwrite(export_table(name, d), expected)
      expect_equal(readLines(from_card), readLines(expected), info = name)
      expect_equal(readLines(output[[name]]), readLines(expected), info = name)
      expect_false(grepl("fsl-unavailable", paste(output[[paste0("state_", name)]]$html, collapse = "")), info = name)
    }
  })
})

test_that("the cards say what to do when a dataset is not available", {
  empty <- lapply(stats::setNames(names(DOWNLOADS), names(DOWNLOADS)), function(x) reactiveValues(data = NULL, name = NULL))
  loaded <- reactiveValues(data = NULL, name = NULL)
  testServer(downloadsServer, args = list(datasets = empty, loaded = loaded), {
    for (name in names(DOWNLOAD_DETAILS)) expect_match(output[[paste0("state_", name)]]$html, "Load data first", info = name)
    loaded$data <- data.table::data.table(id = "a")
    session$flushReact()
    expect_match(output$state_periodogram$html, "Press Run in the Period analysis tab first")
    expect_false(grepl("fsl-unavailable", paste(output$state_dbfiles$html, collapse = "")))
  })
})

test_that("the numbers of the preview are rounded and aligned", {
  expect_equal(preview_column(c("0", "0.1736", "")), list(text = c("0.000", "0.174", ""), numeric = TRUE))
  expect_equal(preview_column(c("34299.83", "34339.8"))$text, c("34299.8", "34339.8"))
  expect_equal(preview_column(c("0", "34200"))$text, c("0", "34200"))
  expect_equal(preview_column(c("TRUE", "FALSE")), list(text = c("TRUE", "FALSE"), numeric = FALSE))
  html <- as.character(example_thumbnail(data.table::data.table(id = "a", a_long_name = "1.23456")))
  expect_match(html, 'class="fsl-num" title="a_long_name"', fixed = TRUE)
  expect_match(html, ">1.23<", fixed = TRUE)
  # every preview has the same number of rows
  for (name in names(DOWNLOADS)) {
    rows <- gregexpr("<tr>", as.character(example_thumbnail(read_download_example(name))), fixed = TRUE)
    expect_equal(lengths(rows), 1 + EXAMPLE_ROWS, info = name)
  }
})
