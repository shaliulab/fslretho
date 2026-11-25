test_that("accounts are created once, and only the right password signs in", {
  dir <- tempfile("users")
  expect_equal(create_account(" Alice ", "secret1", dir = dir), "alice")
  expect_error(create_account("alice", "another1", dir = dir), "already taken")
  expect_error(create_account("ALICE", "another1", dir = dir), "already taken")
  expect_error(create_account("b", "secret1", dir = dir), "2 to 32 characters")
  expect_error(create_account("../etc", "secret1", dir = dir), "2 to 32 characters")
  expect_error(create_account("bob", "short", dir = dir), "at least")

  expect_equal(check_password("alice", "secret1", dir = dir), "alice")
  expect_equal(check_password("Alice", "secret1", dir = dir), "alice")
  expect_null(check_password("alice", "secret2", dir = dir))
  expect_null(check_password("nobody", "secret1", dir = dir))
  # the password is not stored
  expect_false(grepl("secret1", paste(readLines(file.path(dir, "alice", "account.json")), collapse = "")))
})

test_that("login tokens keep a browser signed in until revoked, expired or the password changes", {
  dir <- tempfile("users")
  create_account("alice", "secret1", dir = dir)
  t1 <- new_login_token("alice", dir = dir)
  t2 <- new_login_token("alice", dir = dir)
  expect_equal(token_user(t1, dir = dir), "alice")
  expect_equal(token_user(t2, dir = dir), "alice")
  expect_null(token_user("alice:wrong", dir = dir))
  expect_null(token_user(sub("^alice", "bob", t1), dir = dir))
  expect_null(token_user("", dir = dir))
  expect_null(token_user(NULL, dir = dir))

  revoke_token(t1, dir = dir)
  expect_null(token_user(t1, dir = dir))
  expect_equal(token_user(t2, dir = dir), "alice")

  expect_error(change_password("alice", "wrong11", "newpass1", dir = dir), "not correct")
  change_password("alice", "secret1", "newpass1", dir = dir)
  expect_null(token_user(t2, dir = dir))
  expect_null(check_password("alice", "secret1", dir = dir))
  expect_equal(check_password("alice", "newpass1", dir = dir), "alice")

  # expired tokens are not accepted
  t3 <- new_login_token("alice", dir = dir)
  a <- read_account("alice", dir)
  a$tokens$expires <- as.numeric(Sys.time()) - 1
  write_account(a, dir)
  expect_null(token_user(t3, dir = dir))
})

test_that("the number of tokens kept per user is limited", {
  dir <- tempfile("users")
  create_account("alice", "secret1", dir = dir)
  tokens <- vapply(seq_len(MAX_TOKENS + 2), function(i) new_login_token("alice", dir = dir), character(1))
  expect_equal(nrow(read_account("alice", dir)$tokens), MAX_TOKENS)
  expect_null(token_user(tokens[1], dir = dir))
  expect_equal(token_user(tokens[MAX_TOKENS + 2], dir = dir), "alice")
})
