context("stop linking or loading")

# Linking and loading run in their own R process (callr) here, as in the app: the tests of the other files run them in
# the session's process (options(fslretho.async = FALSE), see setup-async.R)
with_processes <- function(code) {
  old <- options(fslretho.async = TRUE)
  on.exit(options(old))
  force(code)
}

# Let the session follow its background tasks until cond() is TRUE
wait_for <- function(session, cond, timeout = 120) {
  t0 <- Sys.time()
  while (!isTRUE(cond())) {
    if (difftime(Sys.time(), t0, units = "secs") > timeout) stop("timed out")
    Sys.sleep(0.2)
    session$elapse(300)
  }
}

# A server of ethoscope results (python3): remote/index.txt lists the .db files. stall = "index": the index never comes;
# "db": a .db file starts but never ends; "": everything is served (with the size asked by HEAD)
slow_server <- function(remote, stall) {
  script <- tempfile(fileext = ".py")
  writeLines(c(
    "import http.server, os, socketserver, sys, time",
    "root, stall = sys.argv[1], sys.argv[2]",
    "class H(http.server.SimpleHTTPRequestHandler):",
    "    def translate_path(self, path):",
    "        return os.path.join(root, path.lstrip('/'))",
    "    def log_message(self, *args):",
    "        pass",
    "    def do_GET(self):",
    "        if (stall == 'index' and self.path.endswith('index.txt')) or (stall == 'db' and self.path.endswith('.db')):",
    "            self.send_response(200)",
    "            self.send_header('Content-Length', str(os.path.getsize(self.translate_path(self.path))))",
    "            self.end_headers()",
    "            self.wfile.write(b'SQLite format 3')",
    "            self.wfile.flush()",
    "            time.sleep(600)",
    "            return",
    "        return super().do_GET()",
    "socketserver.TCPServer.allow_reuse_address = True",
    "with socketserver.ThreadingTCPServer(('127.0.0.1', 0), H) as s:",
    "    print(s.server_address[1], flush=True)",
    "    s.serve_forever()"
  ), script)
  p <- processx::process$new("python3", c(script, remote, stall), stdout = "|")
  p$poll_io(10000)
  list(process = p, url = sprintf("http://127.0.0.1:%s", trimws(p$read_output_lines()[1])))
}

remote_results <- function() {
  remote <- tempfile("remote")
  write_recording(remote, "001aaa", "E_001", "2024-01-01_10-00-00", 30)
  writeLines(sub(paste0("^", remote, "/"), "", list.files(remote, pattern = "\\.db$", recursive = TRUE, full.names = TRUE)),
             file.path(remote, "index.txt"))
  remote
}

# Recordings that take a while to load: 4 machines of 2 flies, 10 days each
slow_results <- function() {
  results <- tempfile("results")
  for (i in 1:4) write_recording(results, sprintf("%03dbbb", i), sprintf("E_%03d", i), "2024-01-01_10-00-00", 120)
  # and a short one, quickly loaded
  write_recording(results, "005bbb", "E_005", "2024-01-01_10-00-00", 30)
  results
}

metadata_file <- function(machines, date = "2024-01-01") {
  path <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour", sprintf("%s,%s,%d,7", rep(machines, each = 2), date, 1:2)), path)
  list(name = basename(path), datapath = path)
}

load_params <- reactive(list(velocity_correction_coef = 0.0048, min_time_immobile = 300, time_window_length = 10, curate = FALSE, FUN = NULL))

# R processes of this R session still alive (running a task), other than the spare one (see take_process)
r_children <- function() {
  spare <- if (!is.null(SPARE$process)) SPARE$process$get_pid() else -1
  # a child can end while ps lists the children (an error, then): list them again
  kids <- NULL
  for (i in 1:5) {
    kids <- tryCatch(ps::ps_children(ps::ps_handle(), recursive = TRUE), error = function(e) NULL)
    if (!is.null(kids)) break
    Sys.sleep(0.05)
  }
  kids <- Filter(function(p) tryCatch(ps::ps_status(p) != "zombie" && grepl("^R", ps::ps_name(p)) && ps::ps_pid(p) != spare,
                                      error = function(e) FALSE), kids)
  length(kids)
}

test_that("Stop is enabled only while linking or loading runs; with nothing running it says so", {
  html <- as.character(loadDataUI("load"))
  expect_match(html, '<button[^>]*disabled="disabled"[^>]*id="load-stop"', perl = TRUE)
  testServer(loadDataServer, args = list(reload = reactive(0), params = load_params, parent_session = NULL), {
    expect_silent(session$setInputs(stop = 1))
    expect_false(busy())
  })
})

test_that("stop while loading: the process ends, the data of before stays, and the flies can be loaded again", {
  results <- slow_results()
  with_processes(with_conf(list(scopr = list(folders = list(results = list(path = results)))), {
    testServer(loadDataServer, args = list(reload = reactive(0), params = load_params, parent_session = NULL), {
      session$setInputs(metadata = metadata_file("E_005"), result_dir = results, source = "local")
      # a first dataset, loaded to the end
      session$setInputs(link_load = 1)
      wait_for(session, function() !is.null(output_rv$data))
      before <- output_rv$data
      expect_equal(nrow(behavr::meta(before)), 2)
      expect_false(busy())

      session$setInputs(metadata = metadata_file(sprintf("E_%03d", 1:4)))
      session$setInputs(link_load = 2)
      wait_for(session, function() identical(running$task$what, "Loading"))
      expect_true(busy())
      expect_gt(r_children(), 0)
      t0 <- Sys.time()
      session$setInputs(stop = 1)
      expect_false(busy())
      # the process is gone at once, and no result comes later
      Sys.sleep(1)
      expect_equal(r_children(), 0)
      for (i in 1:10) { Sys.sleep(0.3); session$elapse(300) }
      expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 10)
      expect_identical(output_rv$data, before)

      # loading again works
      session$setInputs(load = 1)
      wait_for(session, function() !identical(output_rv$data, before))
      expect_equal(nrow(behavr::meta(output_rv$data)), 8)
      expect_false(busy())
      expect_equal(r_children(), 0)
    })
  }))
})

test_that("stop while linking (the index of a remote database never comes), then link again", {
  skip_if(Sys.which("python3") == "", "python3 is needed for the test server")
  remote <- remote_results()
  server <- slow_server(remote, "index")
  on.exit(server$process$kill())
  good <- slow_server(remote, "")
  on.exit(good$process$kill(), add = TRUE)
  local <- tempfile("local")
  dir.create(local)
  with_processes(with_conf(list(remote_results = list(index_file = "index.txt")), {
    testServer(loadDataServer, args = list(reload = reactive(0), params = load_params, parent_session = NULL), {
      session$setInputs(metadata = metadata_file("E_001"), result_dir = local, source = "remote", remote_dir = server$url)
      session$setInputs(link = 1)
      wait_for(session, function() identical(running$task$what, "Linking") && r_children() > 0)
      Sys.sleep(2)
      expect_true(busy())
      session$setInputs(stop = 1)
      expect_false(busy())
      Sys.sleep(1)
      expect_equal(r_children(), 0)
      expect_null(linked())

      session$setInputs(remote_dir = good$url)
      session$setInputs(link_load = 1)
      wait_for(session, function() !is.null(output_rv$data))
      expect_equal(nrow(behavr::meta(output_rv$data)), 2)
    })
  }))
})

test_that("stop during a remote download: the .db cut short is removed, and is downloaded again by the next link", {
  skip_if(Sys.which("python3") == "", "python3 is needed for the test server")
  remote <- remote_results()
  server <- slow_server(remote, "db")
  on.exit(server$process$kill())
  good <- slow_server(remote, "")
  on.exit(good$process$kill(), add = TRUE)
  local <- tempfile("local")
  dir.create(local)
  parts <- function() list.files(local, pattern = "\\.part$", recursive = TRUE)
  dbs <- function() list.files(local, pattern = "\\.db$", recursive = TRUE)
  with_processes(with_conf(list(remote_results = list(index_file = "index.txt")), {
    testServer(loadDataServer, args = list(reload = reactive(0), params = load_params, parent_session = NULL), {
      session$setInputs(metadata = metadata_file("E_001"), result_dir = local, source = "remote", remote_dir = server$url)
      session$setInputs(link = 1)
      # the download has started
      wait_for(session, function() length(parts()) == 1)
      session$setInputs(stop = 1)
      Sys.sleep(1)
      expect_equal(parts(), character(0))
      expect_equal(dbs(), character(0))
      expect_equal(r_children(), 0)

      session$setInputs(remote_dir = good$url)
      session$setInputs(link_load = 1)
      wait_for(session, function() !is.null(output_rv$data))
      expect_equal(length(dbs()), 1)
      expect_equal(unname(tools::md5sum(file.path(local, dbs()))), unname(tools::md5sum(file.path(remote, dbs()))))
      expect_equal(nrow(behavr::meta(output_rv$data)), 2)
    })
  }))
})

test_that("a stop removes the files cut short (cache of scopr, downloads, snapshots) and nothing else", {
  cache <- tempfile("cache")
  dir.create(cache)
  # an image being extracted (ethoscope-imager, run by system2), and one extracted before
  snapshots <- tempfile("snapshots")
  dir.create(file.path(snapshots, "IMG_SNAPSHOTS"), recursive = TRUE)
  shot <- file.path(snapshots, "IMG_SNAPSHOTS", "00001_1000.jpg")
  writeBin(raw(10), shot)
  other <- tempfile("other")
  dir.create(other)
  complete <- file.path(cache, "complete")
  ready <- tempfile()
  proc <- callr::r_bg(function(cache, other, complete, ready, snapshots) {
    saveRDS(1:10, complete)
    # as ethoscope_imager: the output read (a shell, then python), here in a child process to go on meanwhile
    partial_shot <- file.path(snapshots, "IMG_SNAPSHOTS", "00002_2000_raw.jpg")
    parallel::mcparallel(system2("python3", c("-c", shQuote(sprintf(
      "import time; f = open('%s', 'wb'); f.write(b'x'); f.flush(); time.sleep(600)", partial_shot))), stdout = TRUE))
    while (!file.exists(partial_shot)) Sys.sleep(0.1)
    # in a child process, as the parallel loading of scopr
    parallel::mcparallel({
      con <- file(file.path(cache, "partial"), "wb")
      writeBin(raw(100), con)
      Sys.sleep(600)
    })
    part <- file(file.path(other, "x.db.part"), "wb")
    log <- file(file.path(other, "app.log"), "a")
    writeLines("x", log)
    Sys.sleep(2)
    file.create(ready)
    Sys.sleep(600)
  }, list(cache = cache, other = other, complete = complete, ready = ready, snapshots = snapshots))
  while (!file.exists(ready)) Sys.sleep(0.2)
  removed <- stop_process(proc, cache = cache, snapshots = snapshots)
  expect_setequal(basename(removed), c("partial", "x.db.part", "00002_2000_raw.jpg"))
  expect_true(file.exists(complete))
  expect_true(file.exists(shot))
  expect_true(file.exists(file.path(other, "app.log")))
  expect_false(proc$is_alive())
  Sys.sleep(0.5)
  expect_equal(r_children(), 0)
})

test_that("two users: the one who stops does not stop the other", {
  results <- slow_results()
  with_processes(with_conf(list(scopr = list(folders = list(results = list(path = results)))), {
    two <- function(id) moduleServer(id, function(input, output, session) {
      list(a = loadDataServer("a", reload = reactive(0), params = load_params, parent_session = NULL),
           b = loadDataServer("b", reload = reactive(0), params = load_params, parent_session = NULL))
    })
    testServer(two, {
      session$setInputs(`a-metadata` = metadata_file(sprintf("E_%03d", 1:4)), `a-result_dir` = results, `a-source` = "local",
                        `b-metadata` = metadata_file(sprintf("E_%03d", 1:4)), `b-result_dir` = results, `b-source` = "local")
      session$setInputs(`a-link_load` = 1, `b-link_load` = 1)
      wait_for(session, function() r_children() >= 2)
      session$setInputs(`a-stop` = 1)
      wait_for(session, function() !is.null(session$getReturned()$b$dataset$data))
      expect_null(session$getReturned()$a$dataset$data)
      expect_equal(nrow(behavr::meta(session$getReturned()$b$dataset$data)), 8)
      expect_equal(r_children(), 0)
    })
  }))
})

# A metadata library (one sheet) with the flies of these machines, and the conf of a user (alice) who has access to it
library_of <- function(machines, date = "2024-01-01") {
  dir <- tempfile("library")
  dir.create(dir)
  writeLines(c("machine_name,date,region_id,reference_hour", sprintf("%s,%s,%d,7", rep(machines, each = 2), date, 1:2)),
             file.path(dir, "workbook - flies.csv"))
  list(metadata_library = list(path = dir, users = "alice"), folders = list(users = list(path = tempfile("users"))))
}

# the messages that enable or disable buttons (fsl-disable), sent to the browser from now on
record_disable <- function(session) {
  sent <- new.env()
  sent$messages <- list()
  # the session of a module is a proxy of the session of the app (a MockShinySession in testServer)
  root <- if (inherits(session, "session_proxy")) .subset2(session, "parent") else session
  root$sendCustomMessage <- function(type, message) {
    if (identical(type, "fsl-disable")) sent$messages[[length(sent$messages) + 1]] <- message
    invisible()
  }
  sent
}
last_state <- function(sent, id) {
  m <- Filter(function(x) identical(x$id, id), sent$messages)
  if (length(m) == 0) NA else m[[length(m)]]$disabled
}

test_that("the metadata library box has a Stop button next to Link & load, enabled only while something runs", {
  with_conf(library_of("E_001"), {
    testServer(libraryServer, args = list(user = reactiveVal("alice"), busy = reactive(FALSE)), {
      session$flushReact()
      html <- output$box$html
      # right after Link & load these flies
      expect_match(html, '(?s)id="proxy1-use_load".*?</button>\\s*<button[^>]*id="proxy1-stop"', perl = TRUE)
      stop_button <- regmatches(html, regexpr('<button[^>]*id="proxy1-stop"[^>]*>', html))
      expect_length(stop_button, 1)
      expect_match(stop_button, 'btn-danger')
      expect_match(stop_button, 'title="Stop the linking or loading that is running"')
      expect_match(stop_button, 'disabled="disabled"')
      expect_null(session$getReturned()$stop())
      session$setInputs(stop = 1)
      expect_equal(session$getReturned()$stop(), 1)
    })
    # drawn while something runs (e.g. the box appears after signing in during a load): enabled
    testServer(libraryServer, args = list(user = reactiveVal("alice"), busy = reactive(TRUE)), {
      session$flushReact()
      html <- output$box$html
      stop_button <- regmatches(html, regexpr('<button[^>]*id="proxy1-stop"[^>]*>', html))
      expect_length(stop_button, 1)
      expect_false(grepl("disabled", stop_button))
    })
  })
})

test_that("both Stop buttons are enabled together, whatever started the task, and either one stops it", {
  results <- slow_results()
  with_processes(with_conf(c(library_of(sprintf("E_%03d", 1:4)), list(scopr = list(folders = list(results = list(path = results))))), {
    testServer(loadDataServer, args = list(reload = reactive(0), params = load_params, parent_session = NULL, user = reactiveVal("alice")), {
      sent <- record_disable(session)
      session$setInputs(result_dir = results, source = "local")
      # started from the Load tab, stopped from the box
      session$setInputs(metadata = metadata_file(sprintf("E_%03d", 1:4)))
      session$setInputs(link_load = 1)
      wait_for(session, function() identical(running$task$what, "Loading"))
      expect_false(last_state(sent, "proxy1-stop"))
      expect_false(last_state(sent, "proxy1-library-stop"))
      session$setInputs(`library-stop` = 1)
      expect_false(busy())
      session$flushReact()
      expect_true(last_state(sent, "proxy1-stop"))
      expect_true(last_state(sent, "proxy1-library-stop"))
      Sys.sleep(1)
      expect_equal(r_children(), 0)
      expect_null(output_rv$data)

      # started from the box (Link & load these flies), stopped from the box while loading
      session$setInputs(`library-use_load` = 1)
      wait_for(session, function() identical(running$task$what, "Loading"))
      expect_identical(metadata_source()$kind, "library")
      expect_false(last_state(sent, "proxy1-stop"))
      expect_false(last_state(sent, "proxy1-library-stop"))
      session$setInputs(`library-stop` = 2)
      expect_false(busy())
      session$flushReact()
      expect_true(last_state(sent, "proxy1-stop"))
      expect_true(last_state(sent, "proxy1-library-stop"))
      Sys.sleep(1)
      expect_equal(r_children(), 0)
      expect_null(output_rv$data)
      # with nothing running, Stop of the box says so
      session$setInputs(`library-stop` = 3)
      expect_false(busy())

      # started from the box, stopped from the Load tab
      session$setInputs(`library-use_load` = 2)
      wait_for(session, function() identical(running$task$what, "Loading"))
      session$setInputs(stop = 1)
      expect_false(busy())
      expect_null(output_rv$data)

      # loading again from the box works, and both buttons are disabled at the end
      session$setInputs(`library-use_load` = 3)
      wait_for(session, function() !is.null(output_rv$data))
      expect_equal(nrow(behavr::meta(output_rv$data)), 8)
      expect_false(busy())
      session$flushReact()
      expect_true(last_state(sent, "proxy1-stop"))
      expect_true(last_state(sent, "proxy1-library-stop"))
      expect_equal(r_children(), 0)
    })
  }))
})

# Period analysis (3.17.5): a run has its own R process, stopped by Stop or when the session ends

# flies with a 24 h rhythm in asleep, every 10 s
rhythm_data <- function(n_flies, days) {
  met <- data.table::data.table(id = sprintf("fly_%02d", seq_len(n_flies)), key = "id")
  t <- seq(0, behavr::days(days) - 10, by = 10)
  d <- data.table::data.table(id = rep(met$id, each = length(t)), t = rep(t, n_flies), key = "id")
  set.seed(1)
  d[, asleep := (sin(2 * pi * t / behavr::hours(24)) + stats::rnorm(.N)) > 0]
  behavr::behavr(d, met)
}

rhythm_input <- function(data) {
  rv <- dataset_rv()
  set_dataset(rv, data, "flies")
  rv
}

periodogram_inputs <- function(session, run = 1) {
  session$setInputs(y = "asleep", algorithm = names(ALGORITHMS$Periodogram)[1], period_range = c(16, 32), alpha = 0.01)
  session$setInputs(button = run)
}

test_that("Period analysis: Stop under Run, disabled until a run starts; with nothing running it says so", {
  for (type in c("Periodogram", "Spectrogram")) {
    html <- as.character(rhythmAnalysisUI("p", type))
    expect_match(html, '<button[^>]*id="p-button"', perl = TRUE)
    expect_match(html, '<button[^>]*disabled="disabled"[^>]*id="p-stop"', perl = TRUE)
  }
  testServer(rhythmAnalysisServer, args = list(input_rv = rhythm_input(rhythm_data(1, 1)), type = "Periodogram"), {
    expect_silent(session$setInputs(stop = 1))
    expect_null(running())
  })
})

test_that("Period analysis: Stop ends the run and its process at once; the previous result stays; Run again works", {
  with_processes({
    testServer(rhythmAnalysisServer, args = list(input_rv = rhythm_input(rhythm_data(2, 2)), type = "Periodogram"), {
      sent <- record_disable(session)
      # a first result, computed to the end
      periodogram_inputs(session, 1)
      wait_for(session, function() !is.null(result$data))
      before <- result$data
      expect_null(running())

      # a long run (30 flies, 4 days: about 15 s), stopped
      input_rv$data <- rhythm_data(30, 4)
      session$setInputs(button = 2)
      expect_true(is.function(running()))
      session$flushReact()
      expect_false(last_state(sent, "proxy1-stop"))
      wait_for(session, function() r_children() > 0)
      # a second Run while it runs is ignored
      session$setInputs(button = 3)
      t0 <- Sys.time()
      session$setInputs(stop = 1)
      expect_null(running())
      session$flushReact()
      expect_true(last_state(sent, "proxy1-stop"))
      Sys.sleep(1)
      expect_equal(r_children(), 0)
      # no result comes later
      for (i in 1:10) { Sys.sleep(0.3); session$elapse(300) }
      expect_lt(as.numeric(difftime(Sys.time(), t0, units = "secs")), 10)
      expect_identical(result$data, before)

      # running again works
      input_rv$data <- rhythm_data(3, 2)
      session$setInputs(button = 4)
      wait_for(session, function() !identical(result$data, before))
      expect_equal(sort(unique(result$data$id)), sprintf("fly_%02d", 1:3))
      expect_null(running())
      expect_equal(r_children(), 0)
    })
  })
})

test_that("Period analysis: the run of a session that ends is stopped", {
  with_processes({
    testServer(rhythmAnalysisServer, args = list(input_rv = rhythm_input(rhythm_data(30, 4)), type = "Periodogram"), {
      periodogram_inputs(session)
      wait_for(session, function() r_children() > 0)
      session$close()
      Sys.sleep(1)
      expect_equal(r_children(), 0)
    })
  })
})

test_that("Period analysis: a run in its own process gives the result of compute_rhythm", {
  data <- rhythm_data(2, 2)
  with_processes({
    for (type in c("Periodogram", "Spectrogram")) {
      testServer(rhythmAnalysisServer, args = list(input_rv = rhythm_input(data), type = type), {
        session$setInputs(y = "asleep", algorithm = names(ALGORITHMS[[type]])[1], period_range = c(16, 32), alpha = 0.01)
        session$setInputs(button = 1)
        wait_for(session, function() !is.null(result$data))
        expected <- compute_rhythm(type, data, "asleep", names(ALGORITHMS[[type]])[1], c(16, 32), 0.01)
        expect_equal(result$data, expected)
        expect_equal(behavr::meta(result$data), behavr::meta(expected))
        expect_equal(result$name, "flies")
        expect_null(running())
        expect_equal(r_children(), 0)
      })
    }
  })
})

# 3.17.5: the other long tasks (Raw tab, snapshot viewer) have their own R process too, killed when the session ends

test_that("the Raw tab and the snapshot viewer run their tasks in their own process (cancellable)", {
  code <- function(f) paste(deparse(body(f)), collapse = "\n")
  for (f in list(rawPlotsServer, snapshotViewerServer)) {
    n_calls <- lengths(regmatches(code(f), gregexpr("in_background(", code(f), fixed = TRUE)))
    n_cancellable <- lengths(regmatches(code(f), gregexpr("cancellable = TRUE", code(f), fixed = TRUE)))
    expect_gt(n_calls, 0)
    expect_equal(n_cancellable, n_calls)
  }
})

test_that("a snapshot being extracted when the session ends: the process is killed and the image cut short removed", {
  skip_if(Sys.which("python3") == "", "python3 is needed for the fake ethoscope-imager")
  shots <- tempfile("snapshots")
  dir.create(shots)
  results <- tempfile("results")
  dbfile <- file.path(results, "001aaa", "E_001", "2024-01-01_10-00-00", "2024-01-01_10-00-00_001aaa.db")
  dir.create(dirname(dbfile), recursive = TRUE)
  file.create(dbfile)
  # writes part of an image, as ethoscope-imager, then never ends
  imager <- tempfile(fileext = ".py")
  writeLines(c(
    "import os, sys, time",
    "folder = os.path.join(os.path.dirname(sys.argv[sys.argv.index('--path') + 1]), 'IMG_SNAPSHOTS')",
    "os.makedirs(folder, exist_ok=True)",
    "f = open(os.path.join(folder, '00001_1000_raw.jpg'), 'wb')",
    "f.write(b'part of an image')",
    "f.flush()",
    "time.sleep(600)"
  ), imager)
  conf <- list(dependencies = list(ethoscope_imager = imager), binaries = list(python = Sys.which("python3")[[1]]),
               folders = list(snapshots = list(path = shots)))
  with_processes(with_conf(conf, {
    done <- FALSE
    module <- function(id) moduleServer(id, function(input, output, session) {
      in_background("ethoscope_imager", list(dbfile = dbfile, ids = 1), context = "extracting the snapshot",
                    on_done = function(files) done <<- TRUE, cancellable = TRUE)
    })
    testServer(module, {
      partial <- file.path(shots, "E_001", "2024-01-01_10-00-00", "IMG_SNAPSHOTS", "00001_1000_raw.jpg")
      wait_for(session, function() file.exists(partial))
      expect_gt(r_children(), 0)
      session$close()
      Sys.sleep(1)
      expect_equal(r_children(), 0)
      expect_false(file.exists(partial))
      expect_false(done)
    })
  }))
})
