context("light and dark theme")

test_that("the top bar has the theme button next to reload, with a tooltip and both icons", {
  header <- as.character(get_header())
  expect_match(header, '<button id="theme_toggle" type="button" class="btn btn-default fsl-theme-toggle"')
  expect_match(header, 'title="Dark theme: switch it on"')
  expect_match(header, 'aria-pressed="false"')
  expect_match(header, 'fsl-theme-dark-icon.*fa-moon')
  expect_match(header, 'fsl-theme-light-icon.*fa-sun')
  # right after the reload button
  expect_lt(regexpr('id="reload"', header), regexpr('id="theme_toggle"', header))
  expect_lt(regexpr('id="theme_toggle"', header), regexpr('fsl-dataset-name', header))
})

css <- function() paste(readLines(system.file("www", "css", "styles.css", package = "fslretho")), collapse = "\n")
js <- function() paste(readLines(system.file("www", "js", "my_javascript.js", package = "fslretho")), collapse = "\n")

test_that("the dark theme covers every part of the app", {
  dark <- css()
  for (part in c("body", ".main-header .navbar", ".main-sidebar", ".box", ".modal-content", ".dropdown-menu", ".form-control",
                 ".selectize-input", ".selectize-dropdown", ".datepicker", ".irs--shiny", "table.dataTable", ".shiny-notification",
                 ".shiny-notification-warning", ".shiny-notification-error", ".fsl-download-card", ".fsl-thumb", ".container-drag-source",
                 ".box-dad", ".btn-esquisse-controls", ".sw-dropdown-content", ".nav-pills", ".fsl-help-table", ".fsl-problems")) {
    expect_true(grepl(paste0('html[data-theme="dark"] ', part), dark, fixed = TRUE), info = part)
  }
})

test_that("plots are dark only on screen: the plot images are inverted by the dark theme, nothing else", {
  dark <- css()
  rules <- regmatches(dark, gregexpr("[^}]*filter: invert[^}]*}", dark))[[1]]
  expect_length(rules, 1)
  expect_match(rules, 'html\\[data-theme="dark"\\] \\.shiny-plot-output img \\{')
  # not the snapshots (photos)
  expect_false(grepl("snapshot", rules))
  # the plots are made in R as before: nothing in R depends on the theme
  src <- file.path("..", "..", "R")
  skip_if_not(dir.exists(src), "no package sources")
  r <- unlist(lapply(list.files(src, pattern = "[.]R$", full.names = TRUE), readLines))
  expect_false(any(grepl("data-theme|dark_theme|input\\$theme", r)))
})

test_that("light is the default, and the choice is kept in the browser even if its storage is blocked", {
  code <- js()
  expect_match(code, "apply(stored() === 'dark' ? 'dark' : 'light')", fixed = TRUE)
  # every use of the storage is wrapped in try / catch
  uses <- gregexpr("localStorage", code)[[1]]
  expect_length(uses, 2)
  for (u in uses) expect_match(substring(code, u - 40, u), "try \\{ ")
  # no page reload when switching
  expect_false(grepl("location.reload", code, fixed = TRUE))
})
