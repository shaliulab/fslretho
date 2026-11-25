#' User accounts
#'
#' Signing in is optional: without an account the app works as before, and everything saved is
#' shared by all users. With an account, users can keep sessions and metadata selections of their own,
#' and use the metadata library (see library.R) if the configuration lets them.
#'
#' Every user has a folder <users folder>/<username>/ with
#' * account.json: the password hash and the tokens that keep the user signed in in a browser
#' * sessions/: the sessions saved by the user (see sessions.R)
#' * selections/: the metadata library selections saved by the user (see library.R)
#'
#' Passwords are stored as bcrypt_pbkdf hashes, with a random salt per user.
#' Anybody can create an account; an account is removed by deleting its folder on the server.
#' @noRd
NULL

#' How many bcrypt rounds the password hash takes (about 0.25 s)
#' @noRd
PASSWORD_ROUNDS <- 64L
PASSWORD_MIN_LENGTH <- 6
#' How long a browser stays signed in, in days
#' @noRd
LOGIN_DAYS <- 60
#' Tokens kept per user (one per browser), the oldest are forgotten first
#' @noRd
MAX_TOKENS <- 20

users_folder <- function() fslretho_conf()$folders$users$path

#' A username in canonical form (lower case, no spaces around), or NA if it is not valid
#' @noRd
normalise_username <- function(username) {
  if (is.null(username) || length(username) != 1 || is.na(username)) return(NA_character_)
  x <- tolower(trimws(username))
  if (grepl("^[a-z0-9][a-z0-9_.-]{1,31}$", x)) x else NA_character_
}

#' Folder of a user, or one of its subfolders (created if missing)
#' @noRd
user_folder <- function(username, sub = NULL, dir = users_folder()) {
  username <- normalise_username(username)
  if (is.na(username)) stop("invalid username")
  path <- if (is.null(sub)) file.path(dir, username) else file.path(dir, username, sub)
  if (!is.null(sub)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
  path
}

account_file <- function(username, dir) file.path(dir, username, "account.json")

read_account <- function(username, dir) {
  path <- account_file(username, dir)
  if (!file.exists(path)) return(NULL)
  a <- jsonlite::read_json(path, simplifyVector = TRUE)
  if (is.null(a$tokens) || length(a$tokens) == 0) {
    a$tokens <- data.frame(hash = character(0), expires = numeric(0), stringsAsFactors = FALSE)
  }
  a
}

#' Write the account file atomically, so a crash never leaves it half written
#' @noRd
write_account <- function(account, dir) {
  path <- account_file(account$username, dir)
  tmp <- tempfile(pattern = "account", tmpdir = dirname(path), fileext = ".tmp")
  jsonlite::write_json(account, tmp, auto_unbox = TRUE, digits = NA, pretty = TRUE)
  Sys.chmod(tmp, mode = "0600")
  if (!file.rename(tmp, path)) {
    unlink(tmp)
    stop("could not save the account")
  }
  invisible(account)
}

hex_to_raw <- function(hex) as.raw(strtoi(substring(hex, seq(1, nchar(hex), 2), seq(2, nchar(hex), 2)), 16L))

hash_password <- function(password, salt, rounds = PASSWORD_ROUNDS) {
  hash <- openssl::bcrypt_pbkdf(charToRaw(enc2utf8(password)), hex_to_raw(salt), rounds = as.integer(rounds), size = 32L)
  paste(as.character(hash), collapse = "")
}

random_hex <- function(bytes) paste(as.character(openssl::rand_bytes(bytes)), collapse = "")

#' Create an account
#' @return the username (normalised); stops with a message for the user if it cannot be created
#' @noRd
create_account <- function(username, password, dir = users_folder()) {
  name <- normalise_username(username)
  if (is.na(name)) {
    stop("The username must have 2 to 32 characters: letters, digits, '.', '_' or '-', starting with a letter or a digit.", call. = FALSE)
  }
  if (is.null(password) || nchar(password) < PASSWORD_MIN_LENGTH) {
    stop(sprintf("The password must have at least %d characters.", PASSWORD_MIN_LENGTH), call. = FALSE)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  # dir.create fails if the folder exists: two users cannot take the same name at the same time
  if (!dir.create(file.path(dir, name), showWarnings = FALSE)) {
    stop(sprintf("The username '%s' is already taken.", name), call. = FALSE)
  }
  salt <- random_hex(16)
  write_account(list(
    username = name, salt = salt, rounds = PASSWORD_ROUNDS, hash = hash_password(password, salt),
    created = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"), tokens = list()
  ), dir)
  name
}

#' Is this the password of the user?
#' @return the username (normalised) if so, NULL otherwise
#' @noRd
check_password <- function(username, password, dir = users_folder()) {
  name <- normalise_username(username)
  if (is.na(name) || is.null(password)) return(NULL)
  a <- read_account(name, dir)
  if (is.null(a)) return(NULL)
  if (identical(hash_password(password, a$salt, a$rounds), a$hash)) name else NULL
}

change_password <- function(username, old, new, dir = users_folder()) {
  name <- check_password(username, old, dir)
  if (is.null(name)) stop("The current password is not correct.", call. = FALSE)
  if (is.null(new) || nchar(new) < PASSWORD_MIN_LENGTH) {
    stop(sprintf("The password must have at least %d characters.", PASSWORD_MIN_LENGTH), call. = FALSE)
  }
  a <- read_account(name, dir)
  a$salt <- random_hex(16)
  a$rounds <- PASSWORD_ROUNDS
  a$hash <- hash_password(new, a$salt)
  # every browser has to sign in again with the new password
  a$tokens <- list()
  write_account(a, dir)
  invisible(name)
}

hash_token <- function(secret) as.character(openssl::sha256(secret))

#' A new token that keeps a browser signed in (stored in the browser, see accountUI)
#' @return "<username>:<secret>"; only a hash of the secret is kept on the server
#' @noRd
new_login_token <- function(username, dir = users_folder()) {
  a <- read_account(normalise_username(username), dir)
  if (is.null(a)) stop("unknown user")
  secret <- random_hex(32)
  now <- as.numeric(Sys.time())
  tokens <- a$tokens[a$tokens$expires > now, , drop = FALSE]
  tokens <- rbind(tokens, data.frame(hash = hash_token(secret), expires = now + LOGIN_DAYS * 86400, stringsAsFactors = FALSE))
  a$tokens <- utils::tail(tokens, MAX_TOKENS)
  write_account(a, dir)
  paste(a$username, secret, sep = ":")
}

split_token <- function(token) {
  if (is.null(token) || length(token) != 1 || is.na(token) || !grepl(":", token, fixed = TRUE)) return(NULL)
  list(username = normalise_username(sub(":.*$", "", token)), secret = sub("^[^:]*:", "", token))
}

#' The user a token belongs to, or NULL if it is unknown or expired
#' @noRd
token_user <- function(token, dir = users_folder()) {
  t <- split_token(token)
  if (is.null(t) || is.na(t$username)) return(NULL)
  a <- read_account(t$username, dir)
  if (is.null(a)) return(NULL)
  ok <- a$tokens$hash == hash_token(t$secret) & a$tokens$expires > as.numeric(Sys.time())
  if (any(ok)) a$username else NULL
}

revoke_token <- function(token, dir = users_folder()) {
  t <- split_token(token)
  if (is.null(t) || is.na(t$username)) return(invisible(NULL))
  a <- read_account(t$username, dir)
  if (is.null(a)) return(invisible(NULL))
  a$tokens <- a$tokens[a$tokens$hash != hash_token(t$secret), , drop = FALSE]
  write_account(a, dir)
  invisible(NULL)
}

# Module ----

accountUI <- function(id) {
  ns <- NS(id)
  div(
    class = "fsl-account",
    uiOutput(ns("panel")),
    # The token that keeps this browser signed in lives in localStorage. It is sent to the server
    # when the page connects, and saved or forgotten when the server says so
    tags$script(HTML(sprintf(
      "(function() {
        var key = 'fslretho_login';
        $(document).on('shiny:connected', function() {
          var token = '';
          try { token = localStorage.getItem(key) || ''; } catch (e) {}
          Shiny.setInputValue('%1$s', token, {priority: 'event'});
        });
        Shiny.addCustomMessageHandler('fslretho-login-token', function(m) {
          try { if (m.token) localStorage.setItem(key, m.token); else localStorage.removeItem(key); } catch (e) {}
        });
        // Enter in a password box presses the button next to it
        $(document).on('keydown', '.fsl-account-form input', function(e) {
          if (e.key !== 'Enter') return;
          e.preventDefault();
          $(this).closest('.fsl-account-form').find('.fsl-account-submit').click();
        });
      })();",
      ns("token")
    )))
  )
}

#' @return reactiveVal with the username of the user signed in, NULL if nobody is
#' @noRd
accountServer <- function(id) {
  moduleServer(
    id,
    function(input, output, session) {
      ns <- session$ns
      user <- reactiveVal(NULL)
      token <- reactiveVal(NULL)

      sign_in <- function(name, remember = TRUE) {
        user(name)
        if (remember) {
          t <- tryCatch(new_login_token(name), error = function(e) NULL)
          token(t)
          if (!is.null(t)) session$sendCustomMessage("fslretho-login-token", list(token = t))
        }
      }

      # a browser that was signed in before
      observeEvent(input$token, once = TRUE, {
        name <- tryCatch(token_user(input$token), error = function(e) NULL)
        if (!is.null(name)) {
          token(input$token)
          user(name)
        } else if (nzchar(input$token)) {
          session$sendCustomMessage("fslretho-login-token", list(token = ""))
        }
      })

      output$panel <- renderUI({
        name <- user()
        if (is.null(name)) {
          return(div(
            class = "fsl-account-form",
            tags$p("Not signed in. FSLRetho works without an account; with one, you can keep sessions and selections of your own."),
            textInput(ns("username"), "Username", width = "100%"),
            passwordInput(ns("password"), "Password", width = "100%"),
            actionButton(ns("sign_in"), "Sign in", icon = icon("sign-in-alt"), class = "btn-primary btn-block fsl-account-submit"),
            tags$p(class = "fsl-account-links", actionLink(ns("create"), "Create an account"))
          ))
        }
        div(
          tags$p("Signed in as ", tags$b(name)),
          actionButton(ns("change_password"), "Change password", icon = icon("key"), class = "btn-block"),
          actionButton(ns("sign_out"), "Sign out", icon = icon("sign-out-alt"), class = "btn-block")
        )
      })

      observeEvent(input$sign_in, {
        safely(context = "signing in", {
          name <- check_password(input$username, input$password)
          if (is.null(name)) {
            # slows down password guessing
            Sys.sleep(1)
            showNotification("Wrong username or password.", type = "error")
            return()
          }
          sign_in(name)
          showNotification(sprintf("Signed in as %s", name), type = "message")
        })
      })

      observeEvent(input$sign_out, {
        if (!is.null(token())) tryCatch(revoke_token(token()), error = function(e) NULL)
        token(NULL)
        session$sendCustomMessage("fslretho-login-token", list(token = ""))
        user(NULL)
        showNotification("Signed out", type = "message")
      })

      observeEvent(input$create, {
        showModal(modalDialog(
          title = "Create an account",
          div(
            class = "fsl-account-form",
            textInput(ns("new_username"), "Username", value = isolate(input$username), width = "100%"),
            helpText("2 to 32 characters: letters, digits, '.', '_' or '-'. Not case sensitive."),
            passwordInput(ns("new_password"), sprintf("Password (at least %d characters)", PASSWORD_MIN_LENGTH), width = "100%"),
            passwordInput(ns("new_password2"), "Password again", width = "100%"),
            helpText("Choose a password you don't use anywhere else: the connection to FSLRetho is not encrypted."),
            tags$button(class = "fsl-account-submit", style = "display: none;", onclick = sprintf("$('#%s').click()", ns("create_confirm")))
          ),
          footer = tagList(modalButton("Cancel"), actionButton(ns("create_confirm"), "Create", class = "btn-primary")),
          easyClose = TRUE
        ))
      })

      observeEvent(input$create_confirm, {
        if (!identical(input$new_password, input$new_password2)) {
          showNotification("The two passwords are different.", type = "error")
          return()
        }
        safely(context = "creating the account", {
          name <- create_account(input$new_username, input$new_password)
          removeModal()
          sign_in(name)
          showNotification(sprintf("Account %s created. You are signed in.", name), type = "message")
        })
      })

      observeEvent(input$change_password, {
        showModal(modalDialog(
          title = "Change password",
          div(
            class = "fsl-account-form",
            passwordInput(ns("old_password"), "Current password", width = "100%"),
            passwordInput(ns("changed_password"), sprintf("New password (at least %d characters)", PASSWORD_MIN_LENGTH), width = "100%"),
            passwordInput(ns("changed_password2"), "New password again", width = "100%"),
            tags$button(class = "fsl-account-submit", style = "display: none;", onclick = sprintf("$('#%s').click()", ns("change_confirm")))
          ),
          footer = tagList(modalButton("Cancel"), actionButton(ns("change_confirm"), "Change", class = "btn-primary")),
          easyClose = TRUE
        ))
      })

      observeEvent(input$change_confirm, {
        if (!identical(input$changed_password, input$changed_password2)) {
          showNotification("The two new passwords are different.", type = "error")
          return()
        }
        safely(context = "changing the password", {
          change_password(user(), input$old_password, input$changed_password)
          removeModal()
          # the other browsers are signed out; this one stays signed in
          sign_in(user())
          showNotification("Password changed. Other browsers have to sign in again.", type = "message")
        })
      })

      user
    }
  )
}
