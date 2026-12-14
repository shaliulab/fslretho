# The Shiny modules of accounts, the metadata library and sessions, driven with testServer

test_that("an account can be created, signed out of and signed in again", {
  users <- tempfile("users")
  with_conf(list(folders = list(users = list(path = users))), {
    testServer(accountServer, {
      expect_null(user())
      session$setInputs(token = "")
      expect_null(user())
      session$setInputs(new_username = "Alice", new_password = "secret1", new_password2 = "secret1", create_confirm = 1)
      expect_equal(user(), "alice")
      t <- token()
      expect_equal(token_user(t), "alice")

      session$setInputs(sign_out = 1)
      expect_null(user())
      expect_null(token_user(t))

      session$setInputs(username = "alice", password = "wrong11", sign_in = 1)
      expect_null(user())
      session$setInputs(username = "ALICE", password = "secret1", sign_in = 1)
      expect_equal(user(), "alice")
    })
    # a browser that was signed in
    t <- new_login_token("alice", dir = users)
    testServer(accountServer, {
      session$setInputs(token = t)
      expect_equal(user(), "alice")
    })
  })
})

test_that("the library lets the users listed select flies and keeps the selection", {
  users <- tempfile("users")
  lib <- library_dir()
  with_conf(list(folders = list(users = list(path = users)), metadata_library = list(path = lib, users = "alice")), {
    create_account("alice", "secret1", dir = users)
    who <- reactiveVal(NULL)
    testServer(libraryServer, args = list(user = who), {
      expect_false(access())
      who("bob")
      session$flushReact()
      expect_false(access())

      who("alice")
      session$flushReact()
      expect_true(access())
      expect_equal(state$sheets, c("workbook4 - DD.csv", "workbook4 - mutants.csv"))
      # the last days by default, then every date
      expect_equal(nrow(selected_flies()), 1)
      # dates up to today can be chosen, though the sheets end before: no flies, no error
      expect_match(output$filters_ui$html, sprintf('data-max-date="%s"', lab_today()), fixed = TRUE)
      session$setInputs(dates = as.Date(c(lab_today(), lab_today())))
      expect_equal(nrow(selected_flies()), 0)
      session$setInputs(dates = as.Date(c("2023-01-01", "2024-03-01")))
      # 5: the library keeps both rows of the fly described in both sheets (Link & load decides)
      expect_equal(nrow(selected_flies()), 5)

      session$setInputs(columns = c("genotype", "sex"))
      session$setInputs(value_genotype = "iso31")
      expect_equal(nrow(selected_flies()), 3)
      session$setInputs(value_sex = "FEM")
      expect_equal(nrow(selected_flies()), 1)
      # clearing a box keeps every value
      session$setInputs(value_sex = NULL)
      expect_equal(nrow(selected_flies()), 3)

      session$setInputs(use_load = 1)
      ch <- chosen()
      expect_true(ch$load)
      expect_equal(nrow(read_metadata(ch$path)), 3)
      expect_equal(ch$query$filters$genotype, "iso31")

      session$setInputs(save_name = "iso31 flies", save_confirm = 1)
      expect_equal(list_selections("alice"), "iso31_flies")

      # another selection, then the saved one again
      session$setInputs(value_genotype = "orco")
      expect_equal(nrow(selected_flies()), 1)
      session$setInputs(saved = "iso31_flies", open_saved = 1)
      expect_equal(state$filters$genotype, "iso31")
      expect_equal(nrow(selected_flies()), 3)

      # signing out hides the library and forgets the selection
      who(NULL)
      session$flushReact()
      expect_false(access())
      expect_equal(length(state$filters), 0)
    })
  })
})

test_that("sessions are saved for the user or shared, and keep the library selection", {
  users <- tempfile("users")
  shared <- tempfile("sessions")
  dir.create(shared)
  with_conf(list(folders = list(users = list(path = users), sessions = list(path = shared))), {
    create_account("alice", "secret1", dir = users)
    # no sessions yet: no groups
    expect_equal(length(session_choices("alice")), 0)
    who <- reactiveVal("alice")
    loaded <- dataset_rv()
    restored <- NULL
    q <- list(sheets = "a.csv", filters = list(genotype = "iso31"), dates = NULL)
    testServer(sessionsServer, args = list(loaded = loaded, user = who, restore_selection = function(query) restored <<- query), {
      set_dataset(loaded, data.table::data.table(x = 1:3), "library_iso31.csv", q)
      session$flushReact()
      expect_equal(output_rv$query, q)

      session$setInputs(name = "mine1", where = "mine", save = 1)
      expect_true(file.exists(file.path(users, "alice", "sessions", "mine1.rds")))
      session$setInputs(name = "shared1", where = "shared", save = 2)
      expect_true(file.exists(file.path(shared, "shared1.rds")))
      expect_equal(names(session_choices("alice")), c("My sessions", "Shared"))
      expect_equal(names(session_choices(NULL)), "Shared")

      set_dataset(loaded, data.table::data.table(x = 1), "other.csv")
      session$flushReact()
      session$setInputs(session = "mine/mine1", load = 1)
      expect_equal(output_rv$name, "library_iso31.csv")
      expect_equal(nrow(output_rv$data), 3)
      expect_equal(restored, q)

      # signed out: own sessions cannot be opened
      who(NULL)
      session$flushReact()
      session$setInputs(name = "anonymous", save = 3)
      expect_true(file.exists(file.path(shared, "anonymous.rds")))
      expect_error(sessions_dir("mine", NULL), "sign in")

      who("alice")
      session$flushReact()
      session$setInputs(session = "mine/mine1", delete_confirm = 1)
      expect_false(file.exists(file.path(users, "alice", "sessions", "mine1.rds")))
    })
  })
  expect_error(parse_session_value("other/x"), "unknown")
  # a session name never leaves its folder
  expect_false(grepl("/", parse_session_value("mine/../../x")$name))
})
