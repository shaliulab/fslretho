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

test_that("plots are not inverted by the CSS (they are drawn dark by R), nor the snapshots", {
  dark <- css()
  expect_false(grepl("filter: invert", dark, fixed = TRUE))
})

test_that("the browser tells the server the theme shown: when it connects and when the button is pressed", {
  code <- js()
  expect_match(code, "Shiny.setInputValue('fsl_theme', theme)", fixed = TRUE)
  expect_match(code, "$(document).on('shiny:connected', function () { tell(document.documentElement.getAttribute('data-theme')); });",
               fixed = TRUE)
  toggle <- regmatches(code, regexpr("on\\('click', '#theme_toggle'[^}]*\\}", code))
  expect_match(toggle, "tell(theme);", fixed = TRUE)
})

test_that("buttons with a colour (blue, red) keep it in the dark theme: only the plain ones are made dark", {
  dark <- css()
  rules <- regmatches(dark, gregexpr('html\\[data-theme="dark"\\][^{,]*\\.btn-default[^{,]*', dark))[[1]]
  expect_gt(length(rules), 5)
  # (but the white text of the coloured ones, below)
  rules <- rules[!grepl("\\.btn-default\\.btn-", rules)]
  for (r in rules) expect_match(r, ".btn-default:not(.btn-primary):not(.btn-danger)", fixed = TRUE, info = r)
  # with white text (AdminLTE gives them the dark text of btn-default)
  white <- regmatches(dark, regexpr('html\\[data-theme="dark"\\] \\.btn-default\\.btn-primary,[^}]*}', dark))
  expect_match(white, "btn-default.btn-danger", fixed = TRUE)
  expect_match(white, "color: #fff;", fixed = TRUE)
  # on blue and red dark enough for the WCAG AA contrast (4.5) of white text, also when hovered or pressed
  contrast_white <- function(col) {
    rgb <- grDevices::col2rgb(col)[, 1] / 255
    lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
    1.05 / (sum(c(0.2126, 0.7152, 0.0722) * lin) + 0.05)
  }
  for (cls in c("btn-primary", "btn-danger")) {
    blocks <- regmatches(dark, gregexpr(paste0('html\\[data-theme="dark"\\] \\.', cls, '[^{]*\\{[^}]*\\}'), dark))[[1]]
    bgs <- unlist(regmatches(blocks, gregexpr("(?<=background-color: )#[0-9a-f]{6}", blocks, perl = TRUE)))
    expect_gte(length(bgs), 2)
    for (bg in bgs) expect_gt(contrast_white(bg), 4.5, label = paste(cls, bg))
  }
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
