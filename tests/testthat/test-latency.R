context("sleep latency")

# scored data of one fly, one row per minute over `days` days from ZT0
scored <- function(id, asleep_fun, days = 2) {
  t <- seq(0, days * 86400 - 60, by = 60)
  data.table::data.table(id = id, t = t, asleep = asleep_fun(t))
}
meta <- data.table::data.table(id = c("a", "b"), genotype = c("wt", "mut"))

test_that("latency to the first bout, averaged over the nights", {
  # night 1: asleep from ZT13 (60 min); night 2: from ZT14 (120 min)
  a <- scored("a", function(t) (t >= 13 * 3600 & t < 15 * 3600) | (t >= 38 * 3600 & t < 40 * 3600))
  out <- sleep_latency(a, meta, "first")
  expect_equal(out$value, 90)
  expect_equal(out$nights, 2L)
  expect_equal(out$genotype, "wt")
})

test_that("latency to the longest bout", {
  # short bout at ZT12.5, long bout at ZT16
  a <- scored("a", function(t) (t >= 12.5 * 3600 & t < 12.6 * 3600) | (t >= 16 * 3600 & t < 20 * 3600), days = 1)
  expect_equal(sleep_latency(a, meta, "first")$value, 30)
  expect_equal(sleep_latency(a, meta, "longest")$value, 240)
})

test_that("a bout running at lights off does not count; nights without sleep are skipped", {
  b <- scored("b", function(t) (t >= 11 * 3600 & t < 13 * 3600) | (t >= 14 * 3600 & t < 15 * 3600) |
                               (t >= 36 * 3600 & t < 48 * 3600 & FALSE))
  out <- sleep_latency(b, meta, "first")
  expect_equal(out$value, 120)
  expect_equal(out$nights, 1L)
})

test_that("only the nights shown are used", {
  a <- scored("a", function(t) (t >= 13 * 3600 & t < 15 * 3600) | (t >= 38 * 3600 & t < 40 * 3600))
  shown <- data.table::data.table(id = "a", t = seq(86400, 2 * 86400 - 1800, by = 1800))
  out <- sleep_latency(a, meta, "first", shown, 1800)
  expect_equal(out$value, 120)
  expect_null(sleep_latency(a, meta, "first", data.table::data.table(id = "b", t = 0), 1800))
})
