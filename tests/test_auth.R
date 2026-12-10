# Accounts (R/auth.R) and saving the review (R/screen_module.R): passwords, folders, lockout, and a failed save
# that must be logged and shown, never dropped. Run: Rscript tests/run_all.R auth
suppressMessages({ library(shiny); library(meta) })
n_ok <- 0L
ok <- function(cond, msg) { if (!isTRUE(cond)) { cat("FAIL", msg, "\n"); quit(save = "no", status = 1) }; n_ok <<- n_ok + 1L; cat("OK  ", msg, "\n") }
source("R/helpers.R"); source("R/auth.R")
root <- file.path(tempfile("proj_")); dir.create(root)

# ---- sign up and log in
r <- auth_signup(root, " Ana.Silva@Uni.edu ", "Ana Silva", "correct horse")
ok(isTRUE(r$ok) && r$user$email == "ana.silva@uni.edu" && r$user$name == "Ana Silva", "sign up (e-mail trimmed and lower-cased)")
raw <- paste(readLines(file.path(root, AUTH_FILE)), collapse = "")
ok(!grepl("correct horse", raw, fixed = TRUE) && grepl("\"hash\"", raw) && grepl("\"salt\"", raw), "the password is stored only as a salted hash")
if (.Platform$OS.type == "unix") ok(format(file.mode(file.path(root, AUTH_FILE))) == "600", "the accounts file is readable by the server user only")
ok(isTRUE(auth_login(root, "ANA.SILVA@uni.edu", "correct horse")$ok), "log in with the right password")
ok(identical(auth_login(root, "ana.silva@uni.edu", "wrong horse")$error, AUTH_BAD_LOGIN), "wrong password is refused")
ok(identical(auth_login(root, "nobody@uni.edu", "correct horse")$error, AUTH_BAD_LOGIN), "unknown e-mail gets the same message (no account discovery)")
ok(!isTRUE(auth_login(root, "ana.silva@uni.edu", "")$ok) && !isTRUE(auth_login(root, "ana.silva@uni.edu", NULL)$ok), "empty password is refused")
ok(grepl("already an account", auth_signup(root, "ana.silva@uni.edu", "", "another one!")$error), "one account per e-mail")
ok(grepl("at least 8", auth_signup(root, "b@uni.edu", "", "short")$error), "password of at least 8 characters")
ok(grepl("at most", auth_signup(root, "b@uni.edu", "", strrep("x", 201))$error), "very long password is refused")
ok(grepl("valid email", auth_signup(root, "not-an-email", "", "long enough")$error) && grepl("valid email", auth_signup(root, "a@b", "", "long enough")$error), "invalid e-mails are refused")
s1 <- auth_read(root)[["ana.silva@uni.edu"]]$salt; auth_signup(root, "c@uni.edu", "", "correct horse"); s2 <- auth_read(root)[["c@uni.edu"]]$salt
ok(s1 != s2 && auth_read(root)[["ana.silva@uni.edu"]]$hash != auth_read(root)[["c@uni.edu"]]$hash, "same password, different salt and hash")
ok(auth_signup(root, "carla.souza@uni.edu", "  ", "correct horse")$user$name == "Carla Souza", "the name defaults to the e-mail")

# ---- folders: the demo login put a.b@x.com and a-b@x.com in one folder
u1 <- auth_signup(root, "a.b@x.com", "", "password1")$user; u2 <- auth_signup(root, "a-b@x.com", "", "password2")$user
ok(u1$dir != u2$dir, "e-mails with the same slug get different folders")
dir.create(file.path(root, "old-user-org-com"))   # a review saved by the demo login
u3 <- auth_signup(root, "old.user@org.com", "", "password3")$user
ok(identical(u3$dir, "old-user-org-com"), "the first account of an e-mail takes its old demo folder (no review lost)")
u4 <- auth_signup(root, "old.user@org.com", "", "password4")$user
ok(!identical(u4$dir, "old-user-org-com"), "a second e-mail with the same slug cannot take that folder")

# ---- lockout after repeated failures
for (i in seq_len(AUTH_MAX_FAILS)) auth_note("x@uni.edu", FALSE)
ok(auth_locked("x@uni.edu") && !auth_locked("y@uni.edu"), "an e-mail is locked after repeated failures, only that one")
ok(!auth_locked("x@uni.edu", now = Sys.time() + AUTH_LOCK_SECS + 1), "the lock ends after a minute")
auth_note("x@uni.edu", TRUE); ok(!auth_locked("x@uni.edu"), "a successful login clears the count")

# ---- the server: login through input$login_go, a failed save, and leaving the review
owd <- getwd()   # the app runs in a temporary copy, so its "projects" folder is not the repository's
app_root <- tempfile("app_"); dir.create(app_root)
for (f in c("app.R", "R", "www")) file.symlink(normalizePath(f), file.path(app_root, f))
setwd(app_root); on.exit(setwd(owd), add = TRUE)
app <- shinyAppDir(".")
msgs <- character(0)
testServer(app, {
  st <- function() session$userData$scr_state()
  sent <- list(); session$sendCustomMessage <- function(type, message) sent[[length(sent) + 1]] <<- list(type = type, message = message)
  session$setInputs(login_go = list(kind = "up", email = "dr.who@uni.edu", name = "Dr Who", pass = "tardis1963"))
  ok(identical(st()$user$email, "dr.who@uni.edu") && identical(st()$stage, "hub"), "server: sign up opens Basecamp")
  session$setInputs(logout = 1)
  ok(is.null(st()$user) && identical(st()$stage, "site"), "server: log out")
  session$setInputs(login_go = list(kind = "in", email = "dr.who@uni.edu", pass = "wrong-password"))
  ok(is.null(st()$user) && any(vapply(sent, function(m) identical(m$type, "login_fail"), TRUE)), "server: wrong password stays on the site and tells the page")
  session$setInputs(login_go = list(kind = "in", email = "dr.who@uni.edu", pass = "tardis1963"))
  ok(identical(st()$user$name, "Dr Who") && grepl("^dr-who-uni-edu-", st()$user$dir), "server: log in with the password")

  session$setInputs(hub_create = list(name = "Review A", desc = "", q = list()))
  f <- st()$file; ok(!is.null(f) && file.exists(f) && identical(st()$stage, "project"), "server: a new review is written to its folder")
  # make the save fail: the folder of the account becomes read-only (as with a full or read-only disk)
  Sys.chmod(dirname(f), "555")
  msgs <<- capture.output(type = "message", { res <- tryCatch(session$userData$save_project(), error = function(e) conditionMessage(e)) })
  ok(!isTRUE(res) && is.character(res) && nzchar(res), "server: a failed save is reported to the caller, not dropped")
  ok(any(grepl("saving the review failed", msgs)), "server: a failed save is written to the server log")
  ok(!is.null(st()$save_err), "server: the error is kept for the notification")
  session$setInputs(to_hub = 1)
  ok(identical(st()$stage, "project") && !is.null(st()$file), "server: leaving the review after a failed save is blocked (work kept on screen)")
  Sys.chmod(dirname(f), "755")
  ok(isTRUE(session$userData$save_project()) && is.null(st()$save_err) && file.exists(f), "server: the next save works and clears the error")
  session$setInputs(to_hub = 2)
  ok(identical(st()$stage, "hub"), "server: leaving works once the review is saved")
})

cat(sprintf("\nAUTH TESTS PASSED (%d checks)\n", n_ok))
