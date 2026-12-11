context("plots with one value per fly: the fly hovered and the data of the values")

meta <- data.table::data.table(
  id = c("a", "b", "c"), machine_name = c("ETHOSCOPE_001", "ETHOSCOPE_001", "ETHOSCOPE_002"),
  region_id = c(1L, 2L, 1L), date = "2026-11-05", genotype = c("wt", "mut", "wt"), sex = "F"
)
# 3 days of 30 min bins; asleep the whole dark phase and half of the light phase
binned <- function(id, days = 3) {
  t <- seq(0, days * 86400 - 1800, by = 1800)
  d <- data.table::data.table(id = id, t = t, asleep = ifelse((t %% 86400) >= 43200, 1, 0.5))
  add_day_phase(d)
}
all_binned <- function() rbind(binned("a"), binned("b"), binned("c"))
# the filters made in esquisse, as datamods writes them
filters <- function(...) {
  steps <- list(...)
  code <- quote(data)
  for (s in steps) code <- call("%>%", code, call("filter", s))
  code
}

test_that("days as ranges", {
  expect_equal(day_ranges(c(3, 1, 2, 5, 7, 8)), "1-3, 5, 7-8")
  expect_equal(day_ranges(2), "2")
  expect_equal(day_ranges(integer(0)), "")
})

test_that("the filters of esquisse in words", {
  code <- quote(data %>% filter(day %in% c("1", "2", "3")) %>% filter(genotype %in% "a") %>%
                  filter(`t (hours)` >= 0 & `t (hours)` <= 30) %>% filter(asleep >= 0.2 & asleep <= 1) %>%
                  filter(phase %in% "L"))
  expect_equal(describe_filters(code), c("day 1-3", "genotype: a", "ZT 0 to ZT 30", "asleep 0.2 to 1", "phase L"))
  expect_equal(describe_filters(NULL), character(0))
  # what datamods writes, from its own code
  d <- data.frame(t = c(0, 3600, 90000), day = factor(c(1, 2, 2)), genotype = c("a", "b", "a"), check.names = FALSE)
  d[["t (hours)"]] <- d$t / 3600
  e <- datamods:::make_expr_filter(list(day = "2", `t (hours)` = c(1, 20)), list(day = NULL, `t (hours)` = NULL), d, "data")
  expect_equal(describe_filters(e$expr_dplyr), c("day 2", "ZT 1 to ZT 20"))
  # anything else: as written
  expect_equal(describe_filters(quote(data %>% filter(is.na(x) | x > 2))), "is.na(x) | x > 2")
  # the SD alignment
  expect_match(filters_sd_text(NULL, 1), "Filters of the plot above: none. Times aligned on the first SD night (1 normal night kept before it).", fixed = TRUE)
  expect_equal(filters_sd_text(NULL, NULL), "Filters of the plot above: none.")
})

test_that("the window of the values of the bar and group plots: times, days, phases, flies, Over and filters", {
  d <- all_binned()
  s <- summarise_flies(d, meta, "asleep", "total")
  text <- window_flies_text(d, "asleep", "total", s)
  expect_match(text, "^Sleep from ZT 0 to ZT 72 \\(days 1-3\\), light and dark phases, 3 flies \\(72 h of data shown per fly\\)\\. ")
  expect_match(text, "Over: whole period shown, the total of each fly.", fixed = TRUE)
  expect_match(text, "Filters of the plot above: none.", fixed = TRUE)
  # filtered on day 2 and genotype wt: what is shown
  f <- d[day == 2 & id %in% c("a", "c")]
  code <- filters(quote(day %in% "2"), quote(genotype %in% "wt"))
  text <- window_flies_text(f, "asleep", "per_day", summarise_flies(f, meta, "asleep", "per_day"), code)
  expect_match(text, "^Sleep from ZT 24 to ZT 48 \\(day 2\\), light and dark phases, 2 flies \\(24 h of data shown per fly\\)")
  expect_match(text, "Over: average per day, the sleep in the bins shown divided by the days of data of each fly within the time and day filters (24 h of data per fly in that span, divided by 24); phase and value filters do not change these days.", fixed = TRUE)
  expect_match(text, "Filters of the plot above: day 2; genotype: wt.", fixed = TRUE)
  # Over: light phase
  text <- window_flies_text(d, "asleep", "L", summarise_flies(d, meta, "asleep", "L"))
  expect_match(text, "^Sleep from ZT 0 to ZT 60 \\(days 1-3\\), light phases only, 3 flies \\(36 h of data shown per fly\\)")
  # flies with different amounts of data; a filter on a value; the SD alignment
  g <- d[!(id == "c" & day == 3)]
  text <- window_flies_text(g, "asleep", "total", summarise_flies(g, meta, "asleep", "total"),
                            filters(quote(asleep >= 0.6 & asleep <= 1)), sd_nights = 2)
  expect_match(text, "(48 to 72 h of data shown per fly)", fixed = TRUE)
  expect_match(text, "asleep 0.6 to 1.", fixed = TRUE)
  expect_match(text, "Times aligned on the first SD night (2 normal nights kept before it).", fixed = TRUE)
  # another variable: a mean
  d$p_wake <- 0.1
  expect_match(window_flies_text(d, "p_wake", "total", summarise_flies(d, meta, "p_wake")),
               "^P\\(Wake\\) from ZT 0 to ZT 72.*Over: the mean of the bins of each fly")
})

test_that("the window of the bout durations and of the sleep latency", {
  bouts <- data.table::data.table(id = c("a", "a", "b"), t = c(3600, 50000, 90000), duration = c(600, 1200, 300))
  s <- summarise_bouts(bouts, meta, "D")
  text <- window_bouts_text(bouts, "D", s, filters(quote(genotype %in% c("wt", "mut"))))
  expect_match(text, "^Sleep bouts starting from ZT 13.89 to ZT 13.89 \\(day 1\\), dark phases only, 1 bout of 1 fly\\. ")
  expect_match(text, "Over: dark phase, only the bouts that start in a dark phase.", fixed = TRUE)
  expect_match(text, "Filters of the plot above: genotype: wt, mut.", fixed = TRUE)
  expect_match(window_bouts_text(bouts, "total", summarise_bouts(bouts, meta)), "3 bouts of 2 flies")
  # latency: the nights used
  scored <- data.table::data.table(id = "a", t = seq(0, 2 * 86400 - 60, by = 60))
  scored[, asleep := (t >= 13 * 3600 & t < 15 * 3600) | (t >= 38 * 3600 & t < 40 * 3600)]
  out <- sleep_latency(scored, meta, "first")
  expect_equal(attr(out, "nights_used")$zt12, c(43200, 129600))
  text <- window_latency_text(attr(out, "nights_used"), out, NULL, NULL)
  expect_match(text, "^Nights from lights off at ZT 12, 36 \\(nights of days 1-2, ZT 12 to 24 of each\\), 1 fly with a latency\\. ")
  expect_match(text, "Over does not apply", fixed = TRUE)
  expect_match(window_latency_text(NULL, NULL, NULL, NULL), "^No night used")
})

test_that("the values of the sleep latency do not change (only the nights used are added)", {
  scored <- data.table::data.table(id = "a", t = seq(0, 2 * 86400 - 60, by = 60))
  scored[, asleep := (t >= 13 * 3600 & t < 15 * 3600) | (t >= 38 * 3600 & t < 40 * 3600)]
  out <- sleep_latency(scored, meta, "first")
  expect_equal(out$value, 90)
  expect_equal(out$nights, 2L)
  expect_equal(sum(out$nights), nrow(attr(out, "nights_used")))
})

test_that("what the filters of the plot above do to each plot (as said in the window lines)", {
  d <- all_binned()
  # a filter on the phase removes the dark bins from the bar plot...
  light <- d[phase == "L"]
  expect_equal(summarise_flies(light, meta, "asleep", "total")$value, rep(3 * 360, 3))
  # ... and "Average per day" divides by the days of data within the time and day filters (3 days), not shrunk by the
  # phase filter (3.13.2; before, 36 h = 1.5 days: twice the light-phase value); without the data before the filters, as before
  expect_equal(summarise_flies(light, meta, "asleep", "per_day", full = d, code = filters(quote(phase %in% "L")))$value, rep(360, 3))
  expect_equal(summarise_flies(light, meta, "asleep", "per_day")$value, rep(3 * 360 / 1.5, 3))
  expect_equal(summarise_flies(light, meta, "asleep", "L")$value, rep(360, 3))
  # the latency only takes the nights from the plot: the last light bin before lights off keeps a night
  scored <- data.table::data.table(id = "a", t = seq(0, 3 * 86400 - 60, by = 60))
  scored[, asleep := (t %% 86400) >= 13 * 3600 & (t %% 86400) < 15 * 3600]
  shown <- binned("a")[phase == "L"]
  out <- sleep_latency(scored, meta, "first", shown, 1800)
  expect_equal(out$nights, 3L)
  expect_equal(out$value, 60)
  # a filter on the times keeps the whole night that it cuts
  out <- sleep_latency(scored, meta, "first", binned("a")[t < 13.5 * 3600], 1800)
  expect_equal(out$nights, 1L)
  expect_equal(out$value, 60)
})

test_that("tooltips: the fly, machine, ROI, date, groups and the value with its unit", {
  s <- summarise_flies(all_binned(), meta, "asleep", "total")
  tips <- fly_tips(s, "Sleep (min)", "genotype", extra = function(fly) list(c("Hours of data", format(fly$hours))))
  expect_equal(names(tips), c("a", "b", "c"))
  rows <- do.call(rbind, tips$b)
  expect_equal(rows[, 1], c("Fly", "Machine", "ROI", "Date", "genotype", "sex", "Sleep (min)", "Hours of data"))
  expect_equal(rows[, 2], c("b", "ETHOSCOPE_001", "2", "2026-11-05", "mut", "F", "3240", "72"))
  # DAM monitors, and the colour of the bars
  dam <- data.table::data.table(id = factor("x"), experiment_id = "2024|Monitor7.txt", region_id = 3L, treatment = "t1", value = NA_real_)
  rows <- do.call(rbind, fly_tips(dam, "Sleep (min)", "treatment")$x)
  expect_equal(rows[, 1], c("Fly", "Monitor", "ROI", "treatment", "Sleep (min)"))
  expect_equal(rows[, 2], c("x", "Monitor7.txt", "3", "t1", "NA"))
})

test_that("where each fly is drawn: its bar, or its point in the group plots", {
  s <- summarise_flies(all_binned()[!(id == "c" & day == 3)], meta, "asleep", "total")
  bars <- fly_bars(s)
  expect_equal(bars$id, levels(s$id))
  expect_equal(bars$x, 1:3)
  expect_equal(bars$y1, s$value)
  expect_equal(bars$y0, c(0, 0, 0))
  # points: drawn where geom_sina puts them, each at the value of its fly, in its group
  set.seed(2)
  many <- data.table::data.table(id = factor(sprintf("f%02d", 1:20)), value = round(stats::runif(20, 0, 100)),
                                 genotype = rep(c("wt", "mut"), 10))
  gg <- group_boxplot(many, "genotype", "Sleep (min)")
  points <- fly_points(gg, many, "genotype")
  expect_setequal(points$id, as.character(many$id))
  m <- merge(points, many[, .(id = as.character(id), value, genotype)], by = "id")
  # (moved up or down by less than 0.5: the values are whole numbers)
  expect_true(all(abs(m$y - m$value) < 0.5))
  # flies with different values in a group keep their order (equal values may swap: their points are at the same height)
  for (g in unique(m$genotype)) {
    mg <- m[m$genotype == g, ]
    expect_equal(sort(mg$value), mg$value[order(mg$y)])
  }
  # mut is the first group (x = 1), wt the second, and the points are within their box
  expect_true(all(abs(m$x - ifelse(m$genotype == "mut", 1, 2)) <= 0.25))
  drawn <- data.table::as.data.table(ggplot2::ggplot_build(gg)$data[[2]])
  expect_equal(sort(points$x), sort(as.numeric(drawn$x)))
  # groups geom_sina cannot spread (all the values the same, or one fly): plain points, without warnings (3.16.1)
  same <- data.table::copy(many)[, value := 5]
  expect_warning(gs <- group_boxplot(same, "genotype", "y"), NA)
  expect_warning(ps <- fly_points(gs, same, "genotype"), NA)
  expect_setequal(ps$id, as.character(same$id))
  expect_true(all(ps$y == 5))
  ms <- merge(ps, same[, .(id = as.character(id), genotype)], by = "id")
  expect_true(all(abs(ms$x - ifelse(ms$genotype == "mut", 1, 2)) <= 0.25))
  # one group spread by geom_sina, the other with a single fly
  mixed <- rbind(many[genotype == "wt"], data.table::data.table(id = factor("solo"), value = 40, genotype = "mut"))
  expect_warning(gm <- group_boxplot(mixed, "genotype", "y"), NA)
  expect_warning(pm <- fly_points(gm, mixed, "genotype"), NA)
  expect_setequal(pm$id, as.character(mixed$id))
  expect_true(abs(pm$x[pm$id == "solo"] - 1) <= 0.25 && pm$y[pm$id == "solo"] == 40)
  # the colour of a group is the same whether it is spread or not
  cols <- unique(data.table::rbindlist(lapply(ggplot2::ggplot_build(gm)$data[-1], function(d) d[, c("x", "colour")]))[, .(g = round(x), colour)])
  expect_equal(nrow(cols), 2)
  # all flies in one group; a plot without points
  one <- fly_points(group_boxplot(many, NULL, "Sleep (min)"), many, NULL)
  expect_true(all(abs(one$x - 1) <= 0.25))
  expect_equal(nrow(fly_points(ggplot2::ggplot(), many, NULL)), 0)
})

# messages sent to the browser
record_messages <- function(session) {
  sent <- new.env()
  sent$all <- list()
  root <- .subset2(session, "parent")
  if (is.null(root)) root <- session
  root$sendCustomMessage <- function(type, message) sent$all[[length(sent$all) + 1]] <- list(type = type, message = message)
  sent
}

test_that("the plots of the sleep tab send where their flies are, with their tab, and say which data they use", {
  loaded <- dataset_rv()
  plot_rv <- dataset_rv()
  d <- all_binned()
  # different values for each fly (geom_sina draws nothing if they are all the same)
  d[id == "b", asleep := asleep * 0.8]
  d[id == "c", asleep := asleep * 0.6]
  scored <- data.table::data.table(id = rep(c("a", "b", "c"), each = 3 * 1440), t = rep(seq(0, 3 * 86400 - 60, by = 60), 3))
  scored[, asleep := (t %% 86400) >= (13 + match(id, c("a", "b", "c"))) * 3600 & (t %% 86400) < 17 * 3600]
  scored <- behavr::behavr(data.table::setkey(scored, id), data.table::setkey(data.table::copy(meta), id))
  server <- function(input, output, session) {
    flySummaryServer("summary", plot_rv, loaded, vars = "asleep", plot_y = reactive("asleep"), tab = "sleep")
    sleepLatencyServer("latency", plot_rv, loaded, tab = "sleep")
  }
  testServer(server, {
    sent <- record_messages(session)
    set_dataset(loaded, scored, "my.csv")
    plot_rv$code_filters <- filters(quote(day %in% c("1", "2")))
    set_dataset(plot_rv, d[day <= 2], "my.csv")
    session$setInputs(`summary-var` = "asleep", `summary-period` = "total", `summary-group` = "genotype",
                      `summary-fill` = "genotype", `latency-kind` = "first", `latency-group` = "genotype")
    session$flushReact()
    output$`summary-plot`
    output$`summary-groups`
    output$`latency-plot`
    layouts <- Filter(function(m) m$type == "fsl-fly-layout", sent$all)
    plots <- vapply(layouts, function(m) m$message$plot, character(1))
    expect_setequal(plots, c("summary-plot", "summary-groups", "latency-plot"))
    for (m in layouts) {
      expect_equal(m$message$tab, "sleep")
      ids <- vapply(m$message$flies, function(f) f$id, character(1))
      expect_setequal(ids, c("a", "b", "c"))
      expect_setequal(names(m$message$tips), c("a", "b", "c"))
    }
    bar <- layouts[[which(plots == "summary-plot")]]$message
    expect_equal(bar$kind, "bar")
    expect_equal(bar$tips$a[[5]], list("genotype", "wt"))
    expect_equal(layouts[[which(plots == "latency-plot")]]$message$kind, "point")
    # the lines
    expect_match(output$`summary-window`, "^Sleep from ZT 0 to ZT 48 \\(days 1-2\\), light and dark phases, 3 flies")
    expect_match(output$`summary-window`, "Filters of the plot above: day 1-2.", fixed = TRUE)
    expect_match(output$`summary-groups_window`, "^Sleep from ZT 0 to ZT 48")
    expect_match(output$`latency-window`, "^Nights from lights off at ZT 12, 36 \\(nights of days 1-2")
    # they follow the filters
    plot_rv$code_filters <- filters(quote(day %in% "3"))
    set_dataset(plot_rv, d[day == 3], "my.csv")
    session$setInputs(`summary-period` = "D")
    session$flushReact()
    expect_match(output$`summary-window`, "^Sleep from ZT 60 to ZT 72 \\(day 3\\), dark phases only, 3 flies \\(12 h of data shown per fly\\)")
    expect_match(output$`summary-window`, "Over: dark phase", fixed = TRUE)
    expect_match(output$`latency-window`, "^Nights from lights off at ZT 60 \\(night of day 3")
  })
})

test_that("the browser outlines the fly hovered in every plot of the tab, with a tooltip, in both themes", {
  code <- paste(readLines(system.file("www", "js", "my_javascript.js", package = "fslretho")), collapse = "\n")
  expect_match(code, "Shiny.addCustomMessageHandler('fsl-fly-layout'", fixed = TRUE)
  expect_match(code, "$(document).on('shiny:value'", fixed = TRUE)
  expect_match(code, "if (plots[id].tab === tab) outline(id, flyId);", fixed = TRUE)
  # the texts of the tooltip are escaped
  expect_match(code, "escapeHtml(r[0]) + ':</b> ' + escapeHtml(r[1])", fixed = TRUE)
  css <- paste(readLines(system.file("www", "css", "styles.css", package = "fslretho")), collapse = "\n")
  expect_match(css, ".fsl-fly-mark {", fixed = TRUE)
  expect_match(css, 'html[data-theme="dark"] .fsl-fly-mark {', fixed = TRUE)
  expect_match(css, 'html[data-theme="dark"] .fsl-window {', fixed = TRUE)
  # no round trip to the server when the mouse moves
  ui <- as.character(flySummaryUI("x"))
  expect_false(grepl("data-hover-id", ui, fixed = TRUE))
  expect_match(ui, '<div class="shiny-text-output fsl-window" id="x-window"></div>', fixed = TRUE)
  expect_match(as.character(sleepLatencyUI("y")), 'id="y-window"', fixed = TRUE)
})
