context("logs for the admins (3.16.0)")

logs_dir <- function() {
  dir <- tempfile("logs"); dir.create(dir)
  writeLines(c("Listening on http://127.0.0.1:1234", "Joining, by = c(\"id\")",
               "[E-094512-3fa2] Error without message while summarising the flies: class simpleError",
               "Warning: Error in unit: 'x' and 'units' must have length > 0", "Adjusting X axis"),
             file.path(dir, "shiny-server-shiny-20261211-090000-1.log"))
  old <- file.path(dir, "shiny-server-shiny-20261210-090000-2.log")
  writeLines("old", old)
  Sys.setFileTime(old, Sys.time() - 3600)
  dir
}

test_that("admins: the list of the configuration, or the users named for the metadata library (not *)", {
  expect_equal(admin_users(list(metadata_library = list(users = list("antortjim")))), "antortjim")
  expect_equal(admin_users(list(metadata_library = list(users = list("*", "antortjim")))), "antortjim")
  expect_equal(admin_users(list(metadata_library = list(users = list("*")))), character(0))
  expect_equal(admin_users(list(admins = list("boss"), metadata_library = list(users = list("antortjim")))), "boss")
  expect_equal(admin_users(list(admins = list(), metadata_library = list(users = list("antortjim")))), character(0))
  expect_true(is_admin("antortjim", "antortjim"))
  expect_false(is_admin("someone", "antortjim"))
  expect_false(is_admin(NULL, "antortjim"))
  expect_false(is_admin("", ""))
  expect_false(is_admin(NA_character_, "antortjim"))
})

test_that("the end of a log, its errors, a filter", {
  dir <- logs_dir()
  f <- log_files(dir)
  expect_equal(f$name, c("shiny-server-shiny-20261211-090000-1.log", "shiny-server-shiny-20261210-090000-2.log"))
  lines <- tail_lines(f$path[1], 2)
  expect_equal(lines, c("Warning: Error in unit: 'x' and 'units' must have length > 0", "Adjusting X axis"))
  # read from the middle of the file: the first (cut) line is left out
  expect_equal(tail_lines(f$path[1], 10, max_bytes = 30), "Adjusting X axis")
  all <- tail_lines(f$path[1], 100)
  expect_length(filter_log_lines(all, errors_only = TRUE), 2)
  expect_equal(filter_log_lines(all, "e-094512-3FA2"), all[3])
  expect_equal(filter_log_lines(all, "joining", errors_only = TRUE), character(0))
  expect_equal(filter_log_lines(all, "  "), all)
})

test_that("a user who is not an admin gets no button, no modal, no lines and no file, even sending the inputs", {
  dir <- logs_dir()
  with_conf(list(admins = list("boss"), admin_logs = list(path = dir)), {
    for (who in list(NULL, "someone")) {
      testServer(logsServer, args = list(user = reactive(who)), {
        expect_null(output$button)
        session$setInputs(open = 1, file = "shiny-server-shiny-20261211-090000-1.log", lines = 100, filter = "",
                          errors_only = FALSE)
        expect_error(output$log)
        expect_error(output$summary)
        expect_error(files())
        out <- output$download
        expect_equal(readLines(out), "Only admins can download the logs.")
      })
    }
  })
})

test_that("an admin sees the button, the end of the log chosen, filtered, and downloads it whole", {
  dir <- logs_dir()
  with_conf(list(admins = list("boss"), admin_logs = list(path = dir)), {
    testServer(logsServer, args = list(user = reactive("boss")), {
      expect_match(as.character(output$button$html), "Logs")
      session$setInputs(open = 1, file = "shiny-server-shiny-20261211-090000-1.log", lines = 2, filter = "", errors_only = FALSE)
      expect_equal(output$log, "Warning: Error in unit: 'x' and 'units' must have length > 0\nAdjusting X axis")
      session$setInputs(errors_only = TRUE, lines = 100)
      expect_equal(strsplit(output$log, "\n")[[1]], c(
        "[E-094512-3fa2] Error without message while summarising the flies: class simpleError",
        "Warning: Error in unit: 'x' and 'units' must have length > 0"))
      session$setInputs(errors_only = FALSE, filter = "E-094512-3fa2")
      expect_match(output$summary, "the last 1 line\\(s\\) kept by the filter")
      expect_equal(readLines(output$download), readLines(file.path(dir, "shiny-server-shiny-20261211-090000-1.log")))
      # only the files of the folder: a path sent by hand is not read
      session$setInputs(file = "../../etc/passwd", filter = "")
      expect_error(output$log)
    })
  })
})
