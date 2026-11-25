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
  expect_equal(nrow(f), 4)
  expect_equal(l$no_recording, 1)
  expect_equal(l$duplicated, 1)
  expect_true(all(c("sheet", "sex", "experimenter") %in% names(f)))
  expect_equal(sort(unique(f$sheet)), c("DD", "mutants"))
  # a column missing from a sheet is empty for its flies
  expect_true(is.na(f[sheet == "mutants", sex]))

  # two versions of a tab are told apart by their file name
  both <- read_library(s[tab == "DD", path])
  expect_equal(sort(unique(both$flies$sheet)), c("workbook3 - DD", "workbook4 - DD"))
})

test_that("selections filter by values (empty cells included) and dates", {
  s <- library_sheets(library_dir())
  f <- read_library(s[default == TRUE, path])$flies
  expect_equal(nrow(filter_library(f)), 4)
  expect_equal(filter_library(f, list(genotype = "iso31"))$machine_name, c("ETHOSCOPE_001", "ETHOSCOPE_002"))
  expect_equal(nrow(filter_library(f, list(genotype = "iso31", sex = "FEM"))), 1)
  expect_equal(nrow(filter_library(f, list(sex = EMPTY_VALUE))), 2)
  expect_equal(nrow(filter_library(f, list(genotype = character(0)))), 4)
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
  f <- filter_library(read_library(s[default == TRUE, path])$flies, list(genotype = "iso31"))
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
