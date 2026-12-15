context("plots kept until the mapping is back after new data (3.17.5)")

reload_data <- function(n = 10, genotype = TRUE) {
  d <- data.frame(t = seq_len(n) * 1800, asleep = stats::runif(n), sex = rep(c("F", "M"), length.out = n))
  if (genotype) d$genotype <- rep(c("a", "b"), length.out = n)
  d
}

test_that("same_mapping compares the variables of each aesthetic, whatever the order or the empty boxes", {
  same <- esquisse:::same_mapping
  expect_true(same(list(xvar = "t", yvar = "asleep", color = "genotype"), list(color = "genotype", yvar = "asleep", xvar = "t")))
  expect_true(same(list(xvar = "t", yvar = "asleep", fill = NULL), list(xvar = "t", yvar = "asleep")))
  expect_false(same(list(xvar = "t", yvar = "asleep"), list(xvar = "t", yvar = "asleep", color = "genotype")))
  expect_false(same(list(xvar = "t", color = "sex"), list(xvar = "t", color = "genotype")))
  expect_true(same(NULL, list()))
})

test_that("new data, same variables: the mapping is kept and nothing is held (the boxes still have it)", {
  rv <- shiny::reactiveValues(data = reload_data(), name = "flies")
  testServer(esquisse::esquisse_server, args = list(data_rv = rv, data_modal = FALSE,
                                                    default_aes = c("fill", "color", "size", "group", "facet")), {
    mapping <- list(xvar = "t", yvar = "asleep", color = "genotype", facet = "sex")
    session$setInputs(dragvars = list(target = mapping), geom = "line")
    # the data reloaded (more rows), under another name: esquisse rebuilds its boxes and puts the mapping back; the
    # browser sends nothing (the boxes end as they were, within the 250 ms debounce), so the plot is drawn at once
    rv$data <- reload_data(12)
    rv$name <- "flies (reloaded)"
    session$flushReact()
    expect_null(globals$restoring)
    expect_true(esquisse:::same_mapping(globals$mapping, mapping))
    expect_true(esquisse:::same_mapping(input$dragvars$target, mapping))
  })
})

test_that("a variable the new data has not is left out of the mapping put back", {
  rv <- shiny::reactiveValues(data = reload_data(), name = "flies")
  testServer(esquisse::esquisse_server, args = list(data_rv = rv, data_modal = FALSE,
                                                    default_aes = c("fill", "color", "size", "group", "facet")), {
    session$setInputs(dragvars = list(target = list(xvar = "t", yvar = "asleep", color = "genotype")), geom = "line")
    rv$data <- reload_data(12, genotype = FALSE)
    rv$name <- "other flies"
    session$flushReact()
    expect_true(esquisse:::same_mapping(globals$restoring, list(xvar = "t", yvar = "asleep")))
    # the boxes emptied on the way: still held
    session$setInputs(dragvars = list(target = list(xvar = NULL, yvar = NULL)))
    expect_true(esquisse:::same_mapping(globals$restoring, list(xvar = "t", yvar = "asleep")))
    session$setInputs(dragvars = list(target = list(xvar = "t", yvar = "asleep")))
    expect_null(globals$restoring)
  })
})

test_that("the first data (nothing mapped before): nothing is held", {
  rv <- shiny::reactiveValues(data = NULL, name = NULL)
  testServer(esquisse::esquisse_server, args = list(data_rv = rv, data_modal = FALSE,
                                                    default_aes = c("fill", "color", "size", "group", "facet")), {
    rv$data <- reload_data()
    rv$name <- "flies"
    session$flushReact()
    expect_null(globals$restoring)
  })
})

test_that("the boxes are rebuilt with the mapping in them, in the same message as the variables", {
  sent <- NULL
  session <- list(ns = function(x) paste0("p-", x), sendInputMessage = function(id, message) sent <<- list(id = id, message = message))
  geom_possible <- shiny::reactiveValues(x = "auto")
  esquisse:::updateDragulaInputData(reload_data(), geom_possible, session, selected = list(xvar = "t", color = "genotype"))
  expect_equal(sent$id, "dragvars")
  boxes <- sent$message$selected
  # the ids of the boxes: the aesthetic in hexadecimal, as dragulaInput makes them
  expect_setequal(names(boxes), c("p-dragvars-target-78766172", "p-dragvars-target-636f6c6f72"))
  expect_match(boxes[["p-dragvars-target-636f6c6f72"]], 'data-value="genotype"', fixed = TRUE)
  expect_match(boxes[["p-dragvars-target-78766172"]], 'data-value="t"', fixed = TRUE)
  for (v in c("t", "asleep", "sex", "genotype")) expect_match(sent$message$choices, sprintf('data-value="%s"', v), fixed = TRUE)
  # nothing mapped before: the variables only
  esquisse:::updateDragulaInputData(reload_data(), geom_possible, session)
  expect_null(sent$message$selected)
})
