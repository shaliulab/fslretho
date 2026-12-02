context("remote result folders")

# A result folder served over http (with python, as on the node) with its index
example_recordings <- function() file.path(scopr::scopr_example_dir(), "ethoscope_results")
example_path <- function(name) {
  grep(name, list.files(example_recordings(), pattern = "\\.db$", recursive = TRUE), value = TRUE)[1]
}

write_index <- function(root) {
  files <- list.files(root, pattern = "\\.db$", recursive = TRUE)
  writeLines(paste(files, file.size(file.path(root, files)), sep = ","), file.path(root, "index.txt"))
}

#' @param paths paths of the recordings of the folder, all of them copies of the same example recording
#' @param larger make them larger, as if they were other copies of the recording
#' @param from example recording copied
make_folder <- function(root, name, paths, larger = FALSE, from = e029) {
  dir <- file.path(root, name, "results")
  for (path in file.path(dir, paths)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(example_recordings(), from), path)
    if (larger) {
      con <- RSQLite::dbConnect(RSQLite::SQLite(), path)
      RSQLite::dbWriteTable(con, "EXTRA", data.frame(x = runif(1e4)))
      RSQLite::dbDisconnect(con)
    }
  }
  write_index(dir)
  dir
}

with_server <- function(root, code) {
  python <- Sys.which("python3")
  testthat::skip_if(python == "", "python3 is not installed")
  port <- httpuv::randomPort()
  pid_file <- tempfile()
  script <- tempfile(fileext = ".sh")
  writeLines(c(sprintf("cd '%s'", root), sprintf("'%s' -m http.server %d --bind 127.0.0.1 > /dev/null 2>&1 &", python, port),
               sprintf("echo $! > '%s'", pid_file)), script)
  system2("sh", script)
  on.exit(tools::pskill(as.integer(readLines(pid_file))))
  url <- sprintf("http://127.0.0.1:%d", port)
  for (i in 1:50) {
    if (!inherits(try(suppressWarnings(readLines(paste0(url, "/"), warn = FALSE)), silent = TRUE), "try-error")) break
    Sys.sleep(0.1)
  }
  code(url)
}

upload_lines <- function(rows) {
  path <- tempfile(fileext = ".csv")
  writeLines(c("machine_name,date,region_id,reference_hour", rows), path)
  path
}

link_remote <- function(remote_dir, lines, result_dir = local_dir()) {
  link_dataset(upload_lines(lines), "remote", remote_dir, result_dir, "")
}
local_dir <- function() {
  dir <- tempfile("local_results")
  dir.create(dir)
  dir
}
linked_paths <- function(l) as.character(sapply(l$linked$file_info, function(x) x$path))

e008 <- example_path("E_008/2021-06-18") # has no tracking data
e029 <- example_path("E_029/2016-01-25")
e014 <- gsub("029", "014", e029)
e029_next_day <- gsub("2016-01-25", "2016-01-26", e029)

test_that("remote folders are read from the configuration or from the text of the Load tab", {
  expect_equal(remote_folders("http://node:8000"), "http://node:8000")
  expect_equal(remote_folders("http://node:8000/"), "http://node:8000")
  expect_equal(remote_folders(c("http://a/results", "http://b/results")), c("http://a/results", "http://b/results"))
  expect_equal(remote_folders("http://a/results\n  http://b/results/ \n\nhttp://a/results"), c("http://a/results", "http://b/results"))
  expect_equal(remote_folders(""), character(0))
  expect_equal(remote_folders(NULL), character(0))
})

test_that("the configuration has one remote folder (as before) or several", {
  read <- function(json) {
    file <- tempfile(fileext = ".conf")
    writeLines(json, file)
    FSLRethoConfiguration$new(file)
  }
  one <- read('{"remote_results": {"path": "http://node:8000", "index_file": "index.txt"}}')$content$remote_results
  expect_equal(one, list(path = "http://node:8000", index_file = "index.txt"))
  conf <- read('{"remote_results": {"path": ["http://node/a", "http://node/b"]}}')
  expect_equal(conf$content$remote_results, list(path = c("http://node/a", "http://node/b"), index_file = "index.txt"))
  # and it survives saving
  file <- tempfile(fileext = ".conf")
  conf$save(file)
  expect_equal(FSLRethoConfiguration$new(file)$content$remote_results, conf$content$remote_results)
})

test_that("every folder is searched, and each recording is downloaded from the folder that has it", {
  root <- tempfile("node"); dir.create(root)
  make_folder(root, "a", e029)
  make_folder(root, "b", e014)
  make_folder(root, "c", e029_next_day)
  with_server(root, function(url) {
    folders <- paste0(url, c("/a/results", "/b/results", "/c/results"))
    local <- local_dir()
    rows <- c("E_029,2016-01-25,1,7", "E_014,2016-01-25,1,7", "E_029,2016-01-26,1,7")
    l <- link_remote(folders, rows, local)
    expect_equal(nrow(l$problems), 0)
    expect_equal(l$flies$status, rep("ok", 3))
    expect_setequal(linked_paths(l), file.path(local, c(e029, e014, e029_next_day)))
    expect_equal(sort(list.files(local, recursive = TRUE)), sort(c(e029, e014, e029_next_day)))
    for (f in folders) expect_match(l$note, paste("1 downloaded from", f), fixed = TRUE)
    # the date of the metadata is kept, and only one time
    expect_equal(as.character(l$linked[order(date), date]), c("2016-01-25", "2016-01-25", "2016-01-26"))

    # nothing is downloaded again
    again <- link_remote(paste(folders, collapse = "\n"), rows, local)
    expect_match(again$note, "0 downloaded, 3 already up to date")
    expect_equal(again$linked, l$linked)

    # check_metadata accepts the folders too
    m <- read_metadata(upload_lines(rows))
    expect_equal(nrow(check_metadata(m, folders, index_file = "index.txt")), 0)
    expect_match(check_metadata(m, folders[1], index_file = "index.txt")$problem, "no ethoscope called 'E_014'|no recording that started on 2016-01-26")
  })
})

test_that("a single remote folder works as before", {
  root <- tempfile("node"); dir.create(root)
  make_folder(root, "a", c(e029, e014))
  with_server(root, function(url) {
    for (folder in paste0(url, c("/a/results", "/a/results/"))) {
      local <- local_dir()
      l <- link_remote(folder, c("E_029,2016-01-25,1,7", "E_029,2016-01-25,2,7"), local)
      expect_equal(nrow(l$problems), 0)
      expect_equal(unique(linked_paths(l)), file.path(local, e029))
      expect_match(l$note, sprintf("1 .db file(s) needed: 1 downloaded from %s/a/results, 0 already up to date", url), fixed = TRUE)
      # same linked metadata as scopr gives for the local copy
      typed <- load_metadata(upload_lines(c("E_029,2016-01-25,1,7", "E_029,2016-01-25,2,7")))
      direct <- suppressWarnings(link_ethoscope_keep_date(typed, result_dir = local))
      expect_equal(l$linked[, names(direct), with = FALSE], direct)
    }
  })
})

test_that("metadata columns with any name are kept", {
  root <- tempfile("node"); dir.create(root)
  make_folder(root, "a", e029)
  with_server(root, function(url) {
    path <- tempfile(fileext = ".csv")
    writeLines(c("machine_name,date,region_id,reference_hour,folder,reason,action,url,size",
                 "E_029,2016-01-25,1,7,f1,r1,a1,u1,s1"), path)
    l <- link_dataset(path, "remote", paste0(url, "/a/results"), local_dir(), "")
    expect_equal(unlist(l$linked[, .(folder, reason, action, url, size)], use.names = FALSE), c("f1", "r1", "a1", "u1", "s1"))
  })
})

test_that("a recording in several folders comes from the first one, with a warning if the copies differ", {
  root <- tempfile("node"); dir.create(root)
  a <- make_folder(root, "a", e029)
  b <- make_folder(root, "b", c(e029, e014), larger = TRUE)
  make_folder(root, "c", e029)
  expect_false(file.size(file.path(a, e029)) == file.size(file.path(b, e029)))
  with_server(root, function(url) {
    folder <- function(x) paste0(url, "/", x, "/results")
    size <- function(root, path) file.size(file.path(root, path))
    local <- local_dir()
    l <- link_remote(folder(c("a", "b")), c("E_029,2016-01-25,1,7", "E_014,2016-01-25,1,7"), local)
    expect_equal(size(local, e029), size(a, e029))
    expect_equal(l$problems$level, "warning")
    expect_match(l$problems$problem, sprintf("is in two folders: %s .* the one used\\) and %s", folder("a"), folder("b")))
    expect_equal(l$problems$row_ids[[1]], 1)
    expect_equal(l$flies$status, c("warning", "ok"))

    # the order of the folders decides, and the local file is the one of the folder used
    l <- link_remote(folder(c("b", "a")), "E_014,2016-01-25,1,7", local)
    expect_equal(nrow(l$problems), 0) # the copies of another recording are not reported
    link_remote(folder(c("b", "a")), "E_029,2016-01-25,1,7", local)
    expect_equal(size(local, e029), size(b, e029))

    # identical copies are not reported
    expect_equal(nrow(link_remote(folder(c("a", "c")), "E_029,2016-01-25,1,7")$problems), 0)
  })
})

test_that("a fly without data says that there is another copy of its recording", {
  root <- tempfile("node"); dir.create(root)
  make_folder(root, "a", e008, from = e008)
  make_folder(root, "b", e008, larger = TRUE)
  with_server(root, function(url) {
    l <- link_remote(paste0(url, c("/a/results", "/b/results")), "E_008,2021-06-18,1,7")
    expect_equal(l$flies$status, "error")
    expect_match(l$flies$message, "No tracking data for this ROI.*is in two folders.*leave only its folder")
    # leaving only that folder, as the message says
    expect_equal(link_remote(paste0(url, "/b/results"), "E_008,2021-06-18,1,7")$flies$status, "ok")
  })
})

test_that("the last recording of the day is used, whatever its folder", {
  root <- tempfile("node"); dir.create(root)
  later <- gsub("2016-01-25_[0-9-]{8}", "2016-01-25_23-59-00", e029)
  make_folder(root, "a", e029)
  make_folder(root, "b", later)
  with_server(root, function(url) {
    local <- local_dir()
    l <- link_remote(paste0(url, c("/a/results", "/b/results")), "E_029,2016-01-25,1,7", local)
    expect_equal(linked_paths(l), file.path(local, later))
    expect_equal(nrow(l$problems), 0)
  })
})

test_that("a folder that cannot be read is reported, and the others are searched", {
  root <- tempfile("node"); dir.create(root)
  make_folder(root, "a", e029)
  b <- make_folder(root, "b", e029, larger = TRUE)
  dir.create(file.path(root, "noindex"))
  with_server(root, function(url) {
    ok <- paste0(url, "/a/results")
    # not served, server down, and no index
    for (missing in c(paste0(url, "/nothing"), sprintf("http://127.0.0.1:%d", httpuv::randomPort()), paste0(url, "/noindex"))) {
      for (folders in list(c(missing, ok), c(ok, missing))) {
        l <- link_remote(folders, c("E_029,2016-01-25,1,7", "E_014,2016-01-25,1,7"))
        expect_equal(l$flies[machine == "E_029", status], "ok")
        warned <- l$problems[level == "warning"]
        expect_match(warned$problem, missing, fixed = TRUE)
        expect_match(warned$problem, "could not be read")
        # the recording not found may be in the folder that was not searched
        expect_match(l$flies[machine == "E_014", message], paste0("may be in a folder that could not be read (", missing, ")"), fixed = TRUE)
      }
    }
    # none can be read
    l <- link_remote(paste0(url, c("/nothing", "/noindex")), "E_029,2016-01-25,1,7")
    expect_null(l$linked)
    expect_equal(l$problems$level, c("error", "error"))

    # the copy of another folder does not replace the local file when the first folder is down
    local <- local_dir()
    link_remote(ok, "E_029,2016-01-25,1,7", local)
    before <- tools::md5sum(file.path(local, e029))
    l <- link_remote(paste0(url, c("/nothing", "/b/results")), "E_029,2016-01-25,1,7", local)
    expect_match(l$note, "1 kept as they were")
    expect_equal(tools::md5sum(file.path(local, e029)), before)
    expect_equal(linked_paths(l), file.path(local, e029))
    # without a local file, it is used
    local <- local_dir()
    link_remote(paste0(url, c("/nothing", "/b/results")), "E_029,2016-01-25,1,7", local)
    expect_equal(file.size(file.path(local, e029)), file.size(file.path(b, e029)))
  })
})

test_that("a recording that cannot be downloaded only excludes its flies", {
  root <- tempfile("node"); dir.create(root)
  make_folder(root, "a", e029)
  b <- make_folder(root, "b", e014)
  unlink(file.path(b, e014)) # still in the index
  with_server(root, function(url) {
    local <- local_dir()
    l <- link_remote(paste0(url, c("/a/results", "/b/results")), c("E_014,2016-01-25,1,7", "E_029,2016-01-25,1,7"), local)
    expect_equal(l$flies$status, c("error", "ok"))
    expect_match(l$flies$message[1], paste0("could not be downloaded from ", url, "/b/results"), fixed = TRUE)
    expect_match(l$note, "1 could not be downloaded")
    expect_equal(list.files(local, recursive = TRUE), e029)
  })
})

test_that("lines of an index that are not recordings are ignored", {
  dir <- tempfile(); dir.create(dir)
  writeLines(c("id/E_001/.2020-05-09_12-00-07/.2020-05-09_12-00-07_id.db,10", "id/E_001/2020-05-09_12-00-07/2020-05-09_12-00-07_id.db,20",
               "id/E_001/2020-05-10_12-00-07/2020-05-10_12-00-07_id.db-journal,5", "somewhere/else.db,1"), file.path(dir, "index.txt"))
  index <- read_remote_index(dir, "index.txt")
  expect_equal(index[, .(machine_name, date, time, size)], data.table::data.table(machine_name = "E_001", date = "2020-05-09", time = "12:00:07", size = 20))
  # hidden files and folders, at any level
  good <- c("id", "E_001", "2020-05-09_12-00-07", "2020-05-09_12-00-07_id.db")
  hidden <- sapply(1:4, function(i) paste(replace(good, i, paste0(".", good[i])), collapse = "/"))
  writeLines(paste0(c(hidden, paste(good, collapse = "/")), ",20"), file.path(dir, "index.txt"))
  expect_equal(read_remote_index(dir, "index.txt")$relative, paste(good, collapse = "/"))
  # an index without sizes
  writeLines("id/E_001/2020-05-09_12-00-07/2020-05-09_12-00-07_id.db", file.path(dir, "index.txt"))
  expect_true(is.na(read_remote_index(dir, "index.txt")$size))
  writeLines(character(0), file.path(dir, "index.txt"))
  expect_error(read_remote_index(dir, "index.txt"), "lists no recordings")
})

test_that("the Load tab shows the folders of the configuration, one per line", {
  html <- as.character(loadDataUI("load"))
  expect_match(html, '<textarea id="load-remote_dir"')
})
