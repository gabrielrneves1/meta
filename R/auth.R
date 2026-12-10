# Accounts: e-mail and password. Plain functions, no Shiny (tests/test_auth.R).
#
# The accounts are kept in <projects>/.users.json, one record per e-mail: name, folder, salt and the password hash.
# The password itself is never stored or logged: only bcrypt-pbkdf(password, 16-byte random salt), from the openssl package.
# Each account has its own folder of reviews. Before accounts existed (the demo login) the folder was the e-mail turned
# into a slug, so "a.b@x.com" and "a-b@x.com" shared one folder; new accounts add a hash of the e-mail to the slug.
# The first account made for an e-mail whose old demo folder exists takes that folder, so no review is lost.
# Use the app over HTTPS when it is online: the password travels from the browser to the server in the Shiny connection.

AUTH_FILE <- ".users.json"
AUTH_ROUNDS <- 64L          # bcrypt-pbkdf rounds: about 0.3 s per check, which slows down guessing
AUTH_MIN_PASS <- 8L
AUTH_MAX_PASS <- 200L
AUTH_MAX_FAILS <- 5L        # failed logins for one e-mail before it is locked for a while
AUTH_LOCK_SECS <- 60
AUTH_BAD_LOGIN <- "The email or the password is not correct."

auth_slug <- function(x) { x <- gsub("[^a-z0-9]+", "-", tolower(x %||% "")); x <- gsub("^-|-$", "", x); if (nzchar(x)) x else "user" }
auth_norm_email <- function(x) { x <- as.character(x %||% "")[1]; if (is.na(x)) "" else tolower(trimws(x)) }
auth_valid_email <- function(e) length(e) == 1 && !is.na(e) && nchar(e) <= 254 && grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", e)

.auth_hex <- function(r) paste(as.character(r), collapse = "")
.auth_raw <- function(h) as.raw(strtoi(substring(h, seq(1, nchar(h), 2), seq(2, nchar(h), 2)), 16L))
auth_hash <- function(pass, salt_hex, rounds = AUTH_ROUNDS) .auth_hex(openssl::bcrypt_pbkdf(enc2utf8(pass), .auth_raw(salt_hex), as.integer(rounds), 32L))

auth_read <- function(root) {
  f <- file.path(root, AUTH_FILE)
  if (!file.exists(f)) return(list())
  u <- jsonlite::fromJSON(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), simplifyVector = FALSE)
  if (is.null(u)) list() else u
}
auth_write <- function(root, users) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  f <- file.path(root, AUTH_FILE); tmp <- paste0(f, ".tmp")
  writeLines(as.character(jsonlite::toJSON(users, auto_unbox = TRUE, null = "null")), tmp, useBytes = TRUE)
  Sys.chmod(tmp, "600")
  if (!file.rename(tmp, f)) { ok <- file.copy(tmp, f, overwrite = TRUE); unlink(tmp); if (!ok) stop("the accounts file could not be written") }
  invisible(TRUE)
}

# The folder of a new account: the old demo folder when it exists and no account has it yet, otherwise slug + hash
auth_new_dir <- function(root, email, users) {
  legacy <- auth_slug(email)
  taken <- vapply(users, function(u) u$dir %||% "", "")
  if (dir.exists(file.path(root, legacy)) && !legacy %in% taken) return(legacy)
  paste0(legacy, "-", substr(as.character(openssl::sha256(email)), 1, 10))
}

auth_public <- function(u) list(name = u$name, email = u$email, dir = u$dir)

auth_signup <- function(root, email, name, pass) {
  email <- auth_norm_email(email); pass <- as.character(pass %||% "")[1]; if (is.na(pass)) pass <- ""
  if (!auth_valid_email(email)) return(list(ok = FALSE, error = "Enter a valid email."))
  if (nchar(pass) < AUTH_MIN_PASS) return(list(ok = FALSE, error = sprintf("The password needs at least %d characters.", AUTH_MIN_PASS)))
  if (nchar(pass) > AUTH_MAX_PASS) return(list(ok = FALSE, error = sprintf("The password can have at most %d characters.", AUTH_MAX_PASS)))
  users <- auth_read(root)
  if (!is.null(users[[email]])) return(list(ok = FALSE, error = "There is already an account with this email. Log in instead."))
  name <- substr(trimws(gsub("[\r\n\t]+", " ", as.character(name %||% "")[1])), 1, 80)
  if (is.na(name) || !nzchar(name)) name <- tools::toTitleCase(gsub("[._-]+", " ", sub("@.*", "", email)))
  salt <- .auth_hex(openssl::rand_bytes(16))
  u <- list(email = email, name = name, dir = auth_new_dir(root, email, users), salt = salt, rounds = AUTH_ROUNDS,
            hash = auth_hash(pass, salt), created = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  users[[email]] <- u
  auth_write(root, users)
  list(ok = TRUE, user = auth_public(u))
}

auth_login <- function(root, email, pass) {
  email <- auth_norm_email(email); pass <- as.character(pass %||% "")[1]; if (is.na(pass)) pass <- ""
  u <- if (auth_valid_email(email) && nzchar(pass) && nchar(pass) <= AUTH_MAX_PASS) auth_read(root)[[email]] else NULL   # bcrypt fails on an empty password
  if (is.null(u)) { auth_hash("x", strrep("00", 16)); return(list(ok = FALSE, error = AUTH_BAD_LOGIN)) }   # same time as a real check
  if (!identical(auth_hash(pass, u$salt, u$rounds %||% AUTH_ROUNDS), u$hash)) return(list(ok = FALSE, error = AUTH_BAD_LOGIN))
  list(ok = TRUE, user = auth_public(u))
}

# Failed logins per e-mail, shared by every session of this R process
.auth_fails <- new.env()
auth_locked <- function(email, now = Sys.time()) {
  f <- .auth_fails[[auth_norm_email(email)]]
  !is.null(f) && f$n >= AUTH_MAX_FAILS && as.numeric(difftime(now, f$at, units = "secs")) < AUTH_LOCK_SECS
}
auth_note <- function(email, ok, now = Sys.time()) {
  e <- auth_norm_email(email); if (!nzchar(e)) return(invisible())
  if (ok) { if (exists(e, envir = .auth_fails, inherits = FALSE)) rm(list = e, envir = .auth_fails); return(invisible()) }
  f <- .auth_fails[[e]]
  if (is.null(f) || as.numeric(difftime(now, f$at, units = "secs")) >= AUTH_LOCK_SECS) f <- list(n = 0L, at = now)
  .auth_fails[[e]] <- list(n = f$n + 1L, at = now)
  invisible()
}
