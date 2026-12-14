test_that("the newest version of each sheet is used by default", {
  s <- library_sheets(library_dir())
  expect_equal(s[default == TRUE, file], c("workbook4 - DD.csv", "workbook4 - mutants.csv"))
  expect_equal(s[file == "workbook3 - DD.csv", tab], "DD")
  expect_equal(s[file == "workbook3 - DD.csv", workbook], "workbook3")
  expect_equal(nrow(library_sheets(tempfile())), 0)
})

test_that("sheets with different columns are combined into one table of flies with a recording", {
  s <- library_sheets(library_dir())
  l <- read_library(s[default == TRUE, path])
  f <- l$flies
  # the fly of DD copied in mutants: both rows are kept (3.17.4: the Load tab decides which one is linked)
  expect_equal(nrow(f), 5)
  expect_equal(l$no_recording, 1)
  expect_equal(l$duplicated, 2)
  expect_true(all(c("sheet", "sex", "experimenter") %in% names(f)))
  expect_equal(sort(unique(f$sheet)), c("DD", "mutants"))
  # a column missing from a sheet is empty for its flies
  expect_true(all(is.na(f[sheet == "mutants", sex])))

  # two versions of a tab are told apart by their file name
  both <- read_library(s[tab == "DD", path])
  expect_equal(sort(unique(both$flies$sheet)), c("workbook3 - DD", "workbook4 - DD"))
})

test_that("selections filter by values (empty cells included) and dates", {
  s <- library_sheets(library_dir())
  f <- read_library(s[default == TRUE, path])$flies
  expect_equal(nrow(filter_library(f)), 5)
  expect_equal(filter_library(f, list(genotype = "iso31"))$machine_name, c("ETHOSCOPE_001", "ETHOSCOPE_002", "ETHOSCOPE_001"))
  expect_equal(nrow(filter_library(f, list(genotype = "iso31", sex = "FEM"))), 1)
  expect_equal(nrow(filter_library(f, list(sex = EMPTY_VALUE))), 3)
  expect_equal(nrow(filter_library(f, list(genotype = character(0)))), 5)
  expect_equal(nrow(filter_library(f, list(not_a_column = "x"))), 0)
  expect_equal(filter_library(f, dates = c("2024-01-15", "2024-02-28"))$genotype, "orco")
  expect_equal(nrow(filter_library(f, dates = c("2024-02-01", NA))), 2)

  q <- list(filters = list(genotype = c("iso31", "per01"), sex = character(0)), dates = c("2024-01-01", "2024-02-01"))
  expect_equal(describe_selection(q), "genotype iso31 | per01, 2024-01-01 to 2024-02-01")
  expect_equal(describe_selection(list(filters = list())), "all flies")
  expect_equal(selection_dataset_name(c(q, name = "my flies")), "library_my_flies.csv")
})

test_that("the flies selected make a metadata that the Load tab can read", {
  s <- library_sheets(library_dir())
  f <- filter_library(read_library(s[default == TRUE, path])$flies, list(genotype = "iso31", sheet = "DD"))
  m <- read_metadata(write_selection(f))
  expect_equal(nrow(m), 2)
  expect_equal(metadata_monitor(m), "ethoscope")
  expect_equal(m$date, c("2024-01-01", "2024-03-01"))
  # columns of other sheets, empty for these flies, are dropped; other empty cells get a placeholder
  expect_false("experimenter" %in% names(m))
  expect_equal(m$sex, c("FEM", "NONE"))
  expect_equal(nrow(check_metadata(m)[level == "error" & grepl("empty", problem)]), 0)

  # empty cells of the columns needed to link are reported
  f$region_id[1] <- NA
  m <- read_metadata(write_selection(f))
  expect_equal(check_metadata(m)[grepl("empty", problem), row_ids][[1]], 1L)
})

test_that("access to the library is for the users listed", {
  dir <- library_dir()
  conf <- list(path = dir, users = "alice")
  expect_true(library_access("alice", conf))
  expect_false(library_access("bob", conf))
  expect_false(library_access(NULL, conf))
  expect_true(library_access("bob", list(path = dir, users = "*")))
  expect_false(library_access(NULL, list(path = dir, users = "*")))
  expect_false(library_access("alice", list(path = "", users = "alice")))
  expect_false(library_access("alice", list(path = tempfile(), users = "alice")))
})

test_that("selections are saved per user and read back", {
  users <- tempfile("users")
  with_conf(list(folders = list(users = list(path = users))), {
    create_account("alice", "secret1", dir = users)
    q <- list(sheets = c("a.csv", "b.csv"), filters = list(genotype = "iso31", sex = c("FEM", "MAL")), dates = NULL)
    expect_equal(save_selection("alice", "iso31 females!", q), "iso31_females_")
    expect_equal(list_selections("alice"), "iso31_females_")
    r <- read_selection("alice", "iso31_females_")
    expect_equal(r$sheets, q$sheets)
    expect_equal(r$filters, q$filters)
    expect_null(r$dates)
    expect_equal(r$name, "iso31_females_")
    expect_equal(list_selections("bob"), character(0))
  })
})

test_that("the default dates are the last day of the library and the two days before it", {
  dates <- function(..., today = "2026-12-05") library_dates(data.table::data.table(date = c(...)), today)
  expect_equal(dates("2026-11-25", "2023-05-30", " 2026-11-24"),
               list(range = c("2023-05-30", "2026-11-25"), default = c("2026-11-23", "2026-11-25"), last = "2026-12-05"))
  expect_equal(dates("2024-03-01")$default, c("2024-02-28", "2024-03-01"))
  expect_equal(library_dates(data.table::data.table()), list(range = NULL, default = NULL, last = NULL))

  # empty and unreadable dates are left out when the sheets are read
  dir <- tempfile("library")
  dir.create(dir)
  f <- write_sheet(dir, "a.csv", c("machine_name,date,region_id", "E1,2024-01-10,1", "E1,NONE,2", "E1,,3", "E1,31/12/2025,4", "E1,2025-13-45,5"))
  expect_equal(library_dates(read_library(f)$flies)$default, c("2024-01-08", "2024-01-10"))
  f <- write_sheet(dir, "b.csv", c("machine_name,date,region_id", "E1,NONE,1", "E1,2025/01/01,2"))
  expect_null(library_dates(read_library(f)$flies)$default)
})

#' Run code in the library box of a user with access
test_library <- function(dir, code) {
  code <- substitute(code)
  with_conf(
    list(metadata_library = list(path = dir, users = "alice"), folders = list(users = list(path = tempfile("users")))),
    eval(bquote(testServer(libraryServer, args = list(user = reactiveVal("alice")), .(code))), parent.frame())
  )
}

test_that("one button selects all the sheets, or none if they all are selected", {
  dir <- library_dir()
  test_library(dir, {
    session$flushReact()
    all <- sheets()$file
    expect_length(all, 3)
    # by default, only the newest version of each sheet
    expect_equal(all_sheets_label(), "Select all")
    expect_match(output$sheets_ui$html, "Select all")
    session$setInputs(all_sheets = 1)
    expect_setequal(state$sheets, all)
    expect_equal(all_sheets_label(), "Deselect all")
    # the browser answers with the sheets ticked
    session$setInputs(sheets = all)
    expect_setequal(state$sheets, all)
    # the label follows the sheets ticked by hand
    session$setInputs(sheets = all[1])
    expect_equal(all_sheets_label(), "Select all")
    session$setInputs(sheets = all)
    expect_equal(all_sheets_label(), "Deselect all")

    session$setInputs(all_sheets = 2)
    session$setInputs(sheets = NULL)
    expect_length(state$sheets, 0)
    expect_equal(all_sheets_label(), "Select all")
    expect_match(output$filters_ui$html, "No sheets selected")
    expect_match(output$summary$html, "0 of 0 flies selected")
    expect_null(output$preview)
    session$setInputs(use = 1)
    expect_null(chosen())
    session$setInputs(all_sheets = 3)
    expect_setequal(state$sheets, all)
    expect_match(output$filters_ui$html, "Recordings started between")
  })
})

test_that("the sheets are read once, whichever are selected", {
  dir <- library_dir()
  read <- 0
  testthat::with_mock(
    read_sheets = function(files) {
      read <<- read + length(files)
      lapply(files, data.table::fread, colClasses = "character", na.strings = "")
    },
    test_library(dir, {
      session$flushReact()
      output$summary
      expect_equal(read, 3)
      session$setInputs(all_sheets = 1)
      output$summary
      session$setInputs(all_sheets = 2)
      output$summary
      expect_equal(read, 3)
      session$setInputs(refresh = 1)
      output$summary
      expect_equal(read, 6)
    }),
    .env = "fslretho"
  )
})

test_that("the default dates come from every sheet, and never replace those chosen", {
  dir <- library_dir()
  test_library(dir, {
    session$flushReact()
    default <- c("2024-02-28", "2024-03-01")
    expect_equal(query()$dates, default)
    expect_equal(selected_flies()$machine_name, "ETHOSCOPE_002")
    # the browser sends the dates drawn: they are still the default
    session$setInputs(dates = as.Date(default))
    expect_false(state$dates_chosen)
    # the last day is in a sheet that is not selected
    session$setInputs(sheets = "workbook4 - mutants.csv")
    expect_equal(query()$dates, default)
    expect_equal(nrow(selected_flies()), 0)
    expect_match(output$filters_ui$html, "2024-02-28")

    # the sheets are downloaded again, with a later recording
    write_sheet(dir, "workbook4 - mutants.csv", c("machine_name,date,region_id,reference_hour", "ETHOSCOPE_005,2024-04-10,3,12"))
    session$setInputs(refresh = 1)
    expect_equal(query()$dates, c("2024-04-08", "2024-04-10"))
    expect_equal(nrow(selected_flies()), 1)
    session$setInputs(dates = as.Date(c("2024-04-08", "2024-04-10")))
    expect_false(state$dates_chosen)

    # chosen by hand: kept when sheets are selected or read again
    session$setInputs(dates = as.Date(c("2023-01-02", "2024-01-31")))
    session$setInputs(all_sheets = 1)
    session$setInputs(sheets = sheets()$file)
    session$setInputs(all_sheets = 2)
    session$setInputs(sheets = "workbook4 - DD.csv")
    session$setInputs(refresh = 2)
    expect_equal(query()$dates, c("2023-01-02", "2024-01-31"))
    expect_match(output$filters_ui$html, "2023-01-02")
    # the whole range is no limit
    session$setInputs(dates = as.Date(c("2023-01-01", "2024-04-10")))
    expect_null(query()$dates)
    session$setInputs(sheets = sheets()$file)
    expect_null(query()$dates)

    # a selection saved with other dates, or with none, keeps them
    session$getReturned()$restore(list(sheets = "workbook4 - DD.csv", filters = list(), dates = NULL))
    expect_null(query()$dates)
    session$getReturned()$restore(list(sheets = "workbook4 - DD.csv", filters = list(), dates = c("2024-01-01", "2024-01-02")))
    expect_equal(query()$dates, c("2024-01-01", "2024-01-02"))

    # signing out and in starts again
    user(NULL); session$flushReact()
    user("alice"); session$flushReact()
    expect_equal(query()$dates, c("2024-04-08", "2024-04-10"))
  })
})

test_that("a library without readable dates works as before", {
  dir <- tempfile("library")
  dir.create(dir)
  write_sheet(dir, "a.csv", c("machine_name,date,region_id", "E1,NONE,1"))
  test_library(dir, {
    session$flushReact()
    expect_null(query()$dates)
    expect_match(output$filters_ui$html, "No flies with an ethoscope recording")
    expect_match(output$summary$html, "0 of 0 flies selected")
  })
})

test_that("the .csv of a selection without flies can be written", {
  expect_true(file.exists(suppressWarnings(write_selection(read_library(character(0))$flies))))
  expect_true(file.exists(suppressWarnings(write_selection(data.table::data.table()))))
})

test_that("dates can be chosen up to today in the lab, or to the last date of the sheets if it is later", {
  dates <- function(..., today) library_dates(data.table::data.table(date = c(...)), today)
  # the sheets end before today: today, the default does not change
  d <- dates("2026-12-01", "2026-12-04", today = "2026-12-05")
  expect_equal(d$last, "2026-12-05")
  expect_equal(d$default, c("2026-12-02", "2026-12-04"))
  # a sheet with a later date (e.g. in the future by mistake)
  expect_equal(dates("2026-12-01", "2027-01-03", today = "2026-12-05")$last, "2027-01-03")
  expect_equal(dates("2026-12-05", today = "2026-12-05")$last, "2026-12-05")

  # today is the date in Brussels, not in UTC nor in the time zone of the server
  utc <- function(x) as.POSIXct(x, tz = "UTC")
  expect_equal(lab_today(utc("2026-12-05 22:59:59")), "2026-12-05") # 23:59:59 in Brussels (winter, UTC+1)
  expect_equal(lab_today(utc("2026-12-05 23:00:00")), "2026-12-06") # midnight in Brussels, still the 5th in UTC
  expect_equal(lab_today(utc("2026-07-05 21:59:59")), "2026-07-05") # summer, UTC+2
  expect_equal(lab_today(utc("2026-07-05 22:00:00")), "2026-07-06")
  expect_equal(lab_today(as.POSIXct("2026-12-06 08:00:00", tz = "America/Los_Angeles")), "2026-12-06") # 17:00 in Brussels
  old <- Sys.getenv("TZ")
  on.exit(Sys.setenv(TZ = old))
  Sys.setenv(TZ = "Pacific/Auckland")
  expect_equal(lab_today(utc("2026-12-05 12:00:00")), "2026-12-05")
})
