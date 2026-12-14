context("reload of a session")

example_results <- function() file.path(scopr::scopr_example_dir(), "ethoscope_results")
reload_params <- reactive(list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10,
                               curate = FALSE, FUN = NULL))
csv <- function(lines) {
  path <- tempfile(fileext = ".csv")
  writeLines(lines, path)
  list(name = basename(path), datapath = path)
}
# two metadata files with different flies
META_A <- c("machine_name,date,region_id,reference_hour,genotype", "E_029,2016-01-25,1,7,a", "E_029,2016-01-25,2,7,a")
META_B <- c("machine_name,date,region_id,reference_hour,genotype", "E_014,2016-02-17,1,7,b", "E_014,2016-02-17,2,7,b")

# The Load tab and the sessions, wired as in server.R; reload is the button of the top bar
reload_app <- function(id, reload, user = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    load <- loadDataServer("load", reload = reload, params = reload_params, parent_session = NULL, user = user)
    shown <- sessionsServer("sessions", load$dataset, user = user, restore_selection = load$restore_selection,
                            use_session = load$use_session)
    list(load = load, shown = shown)
  })
}
machines <- function(rv) sort(unique(as.character(behavr::meta(rv$data)$machine_name)))

# sessions "A" and "B" (flies of META_A and META_B) in a temporary shared folder; the code runs with it
with_sessions <- function(code) {
  shared <- tempfile("sessions")
  dir.create(shared)
  with_conf(list(folders = list(sessions = list(path = shared)), scopr = list(folders = list(results = list(path = example_results())))), {
    testServer(reload_app, args = list(reload = reactive(0)), {
      for (s in list(list("A", META_A), list("B", META_B))) {
        session$setInputs(`load-metadata` = csv(s[[2]]), `load-result_dir` = example_results(), `load-source` = "local")
        session$setInputs(`load-link_load` = runif(1))
        session$setInputs(`sessions-name` = s[[1]], `sessions-save` = runif(1))
      }
    })
    force(code(shared))
  })
}

test_that("the flies of a session are linked again from its own metadata", {
  with_sessions(function(shared) {
    d <- readRDS(file.path(shared, "A.rds"))
    m <- session_metadata(d$data)
    expect_equal(m$problem, "")
    expect_equal(names(m$metadata), c("machine_name", "region_id", "reference_hour", "genotype", "date", "time"))
    expect_equal(m$metadata$date, c("2016-01-25", "2016-01-25"))
    expect_equal(m$metadata$time, c("21:14:55", "21:14:55"))
  })
})

test_that("reload after opening a session loads the session's flies, whatever was loaded before", {
  with_sessions(function(shared) {
    reload <- reactiveVal(0)
    testServer(reload_app, args = list(reload = reload), {
      session$setInputs(`load-result_dir` = example_results(), `load-source` = "local")
      # 1. nothing loaded before: reload used to do nothing
      session$setInputs(`sessions-session` = "shared/A", `sessions-load` = 1)
      expect_equal(machines(shown), "E_029")
      expect_equal(load$dataset$time, NULL)
      reload(1)
      session$flushReact()
      expect_equal(machines(load$dataset), "E_029")
      expect_equal(machines(shown), "E_029")
      expect_equal(nrow(behavr::meta(shown$data)), 2)
      expect_equal(shown$name, readRDS(file.path(shared, "A.rds"))$name)

      # 2. metadata B loaded, then session A: reload used to load B over A
      session$setInputs(`load-metadata` = csv(META_B))
      session$setInputs(`load-link_load` = 1)
      expect_equal(machines(shown), "E_014")
      session$setInputs(`sessions-session` = "shared/A", `sessions-load` = 2)
      expect_equal(machines(shown), "E_029")
      reload(2)
      session$flushReact()
      expect_equal(machines(shown), "E_029")

      # 3. session A, then a new metadata file: that file is the source again
      session$setInputs(`load-metadata` = csv(META_B))
      reload(3)
      session$flushReact()
      session$setInputs(`load-load` = 1)
      expect_equal(machines(shown), "E_014")
      reload(4)
      session$flushReact()
      expect_equal(machines(shown), "E_014")

      # 4. session A, then session B
      session$setInputs(`sessions-session` = "shared/A", `sessions-load` = 3)
      session$setInputs(`sessions-session` = "shared/B", `sessions-load` = 4)
      reload(5)
      session$flushReact()
      expect_equal(machines(shown), "E_014")
    })
  })
})

test_that("a session opened after a selection of the metadata library is what reload loads", {
  with_sessions(function(shared) {
    users <- tempfile("users")
    lib <- library_dir()
    with_conf(list(folders = list(users = list(path = users)), metadata_library = list(path = lib, users = "alice")), {
      reload <- reactiveVal(0)
      testServer(reload_app, args = list(reload = reload, user = reactive("alice")), {
        session$setInputs(`load-result_dir` = example_results(), `load-source` = "local")
        session$flushReact()
        session$setInputs(`load-library-use` = 1)
        expect_equal(load$source()$kind, "library")
        expect_equal(load$dataset$time, NULL)
        session$setInputs(`sessions-session` = "shared/A", `sessions-load` = 1)
        reload(1)
        session$flushReact()
        expect_equal(machines(shown), "E_029")
        expect_equal(machines(load$dataset), "E_029")
      })
    })
  })
})

test_that("old sessions are reloaded with what they have, or say why they cannot be", {
  with_sessions(function(shared) {
    d <- readRDS(file.path(shared, "A.rds"))
    # saved by an old version: no query, user nor time of saving, and no date column (only datetime)
    old <- data.table::copy(d$data)
    behavr::setmeta(old, data.table::as.data.table(behavr::meta(old))[, date := NULL])
    saveRDS(list(data = old, name = "old.csv"), file.path(shared, "old.rds"))
    # without the ethoscope of its flies: it cannot be linked again
    broken <- data.table::copy(d$data)
    behavr::setmeta(broken, data.table::as.data.table(behavr::meta(broken))[, machine_name := NULL])
    saveRDS(list(data = broken, name = "broken.csv"), file.path(shared, "broken.rds"))
    expect_match(session_metadata(broken)$problem, "machine_name")

    reload <- reactiveVal(0)
    testServer(reload_app, args = list(reload = reload), {
      session$setInputs(`load-result_dir` = example_results(), `load-source` = "local")
      session$setInputs(`sessions-session` = "shared/old", `sessions-load` = 1)
      reload(1)
      session$flushReact()
      expect_equal(machines(shown), "E_029")
      expect_equal(nrow(behavr::meta(shown$data)), 2)

      # B loaded, then the broken session: reload does not load B (nor anything else) and says why
      session$setInputs(`load-metadata` = csv(META_B))
      session$setInputs(`load-link_load` = 1)
      session$setInputs(`sessions-session` = "shared/broken", `sessions-load` = 2)
      before <- load$dataset$time
      reload(2)
      session$flushReact()
      expect_equal(load$dataset$time, before)
      expect_null(shown$data$machine_name)
      expect_equal(nrow(behavr::meta(shown$data)), 2)
      expect_false("machine_name" %in% names(behavr::meta(shown$data)))
      expect_match(load$source()$problem, "machine_name")
    })
  })
})

test_that("opening a session fills the nights to keep it was aligned with, and reload aligns it the same way", {
  result_dir <- tempfile("results")
  write_recording(result_dir, "101", "ETHOSCOPE_101", "2023-04-14_09-30-00", 63, "2023-04-16 19:00:00 > 2023-04-16 22:10:00")
  write_recording(result_dir, "102", "ETHOSCOPE_102", "2023-04-14_09-40-00", 63)
  meta <- c("machine_name,date,region_id,reference_hour,genotype",
            "ETHOSCOPE_101,2023-04-14,1,7,sd", "ETHOSCOPE_101,2023-04-14,2,7,sd", "ETHOSCOPE_102,2023-04-14,1,7,control")
  params <- reactive(list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = TRUE,
                          FUN = unname(ANNOTATIONS[c("sleep annotation", "SD in-progress annotation")])))
  app <- function(id, reload) {
    moduleServer(id, function(input, output, session) {
      load <- loadDataServer("load", reload = reload, params = params, parent_session = NULL)
      shown <- sessionsServer("sessions", load$dataset, use_session = load$use_session)
      list(load = load, shown = shown)
    })
  }
  shared <- tempfile("sessions")
  dir.create(shared)
  # what the browser is told to put in the box
  filled <- NULL
  with_conf(list(folders = list(sessions = list(path = shared))), testthat::with_mock(
    `shiny::updateNumericInput` = function(session, inputId, label = NULL, value = NULL, ...) if (inputId == "sd_nights") filled <<- value,
    {
      testServer(app, args = list(reload = reactive(0)), {
        session$setInputs(`load-metadata` = csv(meta), `load-result_dir` = result_dir, `load-source` = "local")
        session$setInputs(`load-sd_nights` = 1)
        session$setInputs(`load-link_load` = 1)
        expect_equal(sd_nights_kept(shown$data), 1)
        session$setInputs(`sessions-name` = "aligned", `sessions-save` = 1)
        session$setInputs(`load-sd_nights` = NA)
        session$setInputs(`load-link_load` = 2)
        expect_null(sd_nights_kept(shown$data))
        session$setInputs(`sessions-name` = "plain", `sessions-save` = 2)
      })
      aligned <- readRDS(file.path(shared, "aligned.rds"))
      plain <- readRDS(file.path(shared, "plain.rds"))
      # saved before the alignment existed: no sd_nights_kept column at all
      old <- data.table::copy(plain$data)
      expect_false("sd_nights_kept" %in% names(behavr::meta(old)))
      saveRDS(list(data = old, name = "old.csv"), file.path(shared, "old.rds"))
      expect_equal(session_nights(aligned$data), 1)
      expect_true(is.na(session_nights(plain$data)))
      expect_true(is.na(session_nights(old)))

      reload <- reactiveVal(0)
      testServer(app, args = list(reload = reload), {
        session$setInputs(`load-result_dir` = result_dir, `load-source` = "local", `load-sd_nights` = 3)
        session$setInputs(`sessions-session` = "shared/aligned", `sessions-load` = 1)
        expect_equal(filled, 1)
        # the browser fills the box; reload uses it
        session$setInputs(`load-sd_nights` = filled)
        reload(1)
        session$flushReact()
        expect_equal(sd_nights_kept(shown$data), 1)
        expect_equal(shown$data, aligned$data)
        expect_equal(behavr::meta(shown$data), behavr::meta(aligned$data))

        session$setInputs(`sessions-session` = "shared/plain", `sessions-load` = 2)
        expect_equal(filled, "")
        session$setInputs(`sessions-session` = "shared/old", `sessions-load` = 3)
        expect_equal(filled, "")
        # what is in the box is used: changed before reloading
        session$setInputs(`load-sd_nights` = 1)
        reload(2)
        session$flushReact()
        expect_equal(sd_nights_kept(shown$data), 1)
      })
    }
  ))
})

test_that("the plot filters of a dataset are not applied to the dataset that replaces it", {
  fly_data <- function(ids, cols) {
    meta <- data.table::data.table(id = ids, key = "id")
    for (col in cols) meta[, (col) := "x"]
    d <- data.table::data.table(id = rep(ids, each = 3), t = rep(1:3, length(ids)), asleep = TRUE, key = "id")
    behavr::behavr(d, meta)
  }
  plotted <- function(b, keep = NULL) {
    dt <- data.table::as.data.table(behavr::rejoin(b))
    if (is.null(keep)) dt else dt[id %in% keep]
  }
  a <- fly_data(c("a1", "a2"), c("sheet", "genotype"))
  b <- fly_data(c("b1", "b2"), "genotype")
  data_rv <- dataset_rv()
  esq_rv <- dataset_rv()
  shown <- capture_messages(testServer(esquisseReplayServer, args = list(data_rv = data_rv, esquisse_rv = esq_rv), {
    session$flushReact()
    set_dataset(data_rv, a, "a.csv")
    set_dataset(esq_rv, plotted(a, "a1"), "a.csv")
    session$flushReact()
    expect_equal(as.character(behavr::meta(output_rv$data)$id), "a1")
    # a session (or a metadata file, the library, a reload) replaces it: esquisse still has the old data
    set_dataset(data_rv, b, "b.csv")
    session$flushReact()
    expect_equal(as.character(behavr::meta(output_rv$data)$id), c("b1", "b2"))
    expect_equal(output_rv$name, "b.csv")
    # then esquisse filters the new data
    set_dataset(esq_rv, plotted(b, "b2"), "b.csv")
    session$flushReact()
    expect_equal(as.character(behavr::meta(output_rv$data)$id), "b2")
    # and back: the new data has more columns than esquisse's
    set_dataset(data_rv, a, "a.csv")
    session$flushReact()
    expect_equal(as.character(behavr::meta(output_rv$data)$id), c("a1", "a2"))
    # the same flies again (a reload): the filters still apply
    set_dataset(esq_rv, plotted(a, "a2"), "a.csv")
    set_dataset(data_rv, a, "a.csv")
    session$flushReact()
    expect_equal(as.character(behavr::meta(output_rv$data)$id), "a2")
  }))
  expect_false(any(grepl("Error while applying the plot filters", shown)))
  expect_true(filtered_from(a, plotted(a, "a1")))
  expect_false(filtered_from(b, plotted(a)))
  expect_false(filtered_from(a, plotted(b)))
})

test_that("a session saved with the Microbehavior and distance annotations opens without them, and says so once (3.16.2)", {
  with_sessions(function(shared) {
    # a copy of the test session A, as if saved with the removed annotations
    d <- readRDS(file.path(shared, "A.rds"))
    dt <- data.table::copy(d$data)
    dt[, `:=`(sum_movement = 1, micromovement = FALSE, microbehavior = FALSE)]
    d$data <- dt
    saveRDS(d, file.path(shared, "M.rds"))
    shown_notes <- character(0)
    testthat::with_mock(
      `shiny::showNotification` = function(ui, ...) { shown_notes <<- c(shown_notes, as.character(ui)); invisible() },
      testServer(reload_app, args = list(reload = reactive(0)), {
        session$setInputs(`load-result_dir` = example_results(), `load-source` = "local")
        session$setInputs(`sessions-session` = "shared/M", `sessions-load` = 1)
        expect_equal(machines(shown), "E_029")
        expect_false(any(c("microbehavior", "micromovement", "sum_movement") %in% names(shown$data)))
        expect_equal(names(shown$data), names(readRDS(file.path(shared, "A.rds"))$data))
        expect_null(attr(shown$data, "fsl_dropped"))
      })
    )
    expect_equal(sum(grepl("removed in 3.16.2", shown_notes)), 1)
    expect_true(any(grepl("Microbehavior annotation and the distance annotation", shown_notes)))
    expect_false(any(grepl("^Error", shown_notes)))
    # the saved file is not changed
    expect_true(all(c("microbehavior", "sum_movement") %in% names(readRDS(file.path(shared, "M.rds"))$data)))
  })
})

test_that("a fly in two flyhostel experiments is one fly in the session and after reload; a real collision stays out (3.17.4)", {
  meta <- c("machine_name,date,region_id,reference_hour,genotype,flyhostel_date,basedir",
            "E_029,2016-01-25,1,7,a,2016-01-27,/fh/b", "E_029,2016-01-25,1,7,a,2016-01-26,/fh/a",
            "E_029,2016-01-25,2,7,a,NONE,NONE", "E_029,2016-01-25,2,7,b,NONE,NONE")
  shared <- tempfile("sessions")
  dir.create(shared)
  with_conf(list(folders = list(sessions = list(path = shared)), scopr = list(folders = list(results = list(path = example_results())))), {
    reload <- reactiveVal(0)
    testServer(reload_app, args = list(reload = reload), {
      session$setInputs(`load-metadata` = csv(meta), `load-result_dir` = example_results(), `load-source` = "local")
      session$setInputs(`load-link_load` = 1)
      check <- function(rv) {
        m <- behavr::meta(rv$data)
        expect_equal(as.integer(m$region_id), 1L)
        expect_equal(m$flyhostel_date, "2016-01-26; 2016-01-27")
        expect_equal(m$basedir, "/fh/a; /fh/b")
      }
      check(shown)
      session$setInputs(`sessions-name` = "FH", `sessions-save` = 1)
      session$setInputs(`sessions-session` = "shared/FH", `sessions-load` = 1)
      check(shown)
      reload(1)
      session$flushReact()
      check(load$dataset)
      check(shown)
    })
  })
})
