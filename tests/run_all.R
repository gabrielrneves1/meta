# Runs every R test script in tests/ (each in its own Rscript process, so one
# failure or leaked state cannot affect the others) and prints a summary.
#
#   Rscript tests/run_all.R                 # all tests
#   Rscript tests/run_all.R engine km_      # only files whose name matches a pattern
#
# Environment:
#   TEST_TIMEOUT   seconds per file (default 600)
#   OUT_DIR        where tests write plots and scripts (default tests/out)
# Exit status is 1 when any file fails, so CI can use it directly.
args <- commandArgs(trailingOnly = TRUE)
if (!file.exists("app.R")) stop("Run from the repository root: Rscript tests/run_all.R", call. = FALSE)
files <- sort(list.files("tests", pattern = "^test_.*\\.R$", full.names = TRUE))
if (length(args)) files <- files[Reduce(`|`, lapply(args, grepl, x = basename(files)))]
if (!length(files)) stop("No test files match.", call. = FALSE)
timeout <- as.numeric(Sys.getenv("TEST_TIMEOUT", "600"))
Sys.setenv(OUT_DIR = Sys.getenv("OUT_DIR", "tests/out"))
dir.create(Sys.getenv("OUT_DIR"), showWarnings = FALSE, recursive = TRUE)
rs <- file.path(R.home("bin"), "Rscript")

res <- data.frame(file = basename(files), status = NA_character_, secs = NA_real_, stringsAsFactors = FALSE)
for (i in seq_along(files)) {
  t0 <- Sys.time()
  out <- suppressWarnings(system2(rs, files[i], stdout = TRUE, stderr = TRUE, timeout = timeout))
  st <- attr(out, "status"); if (is.null(st)) st <- 0L
  secs <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  skipped <- any(grepl("^SKIPPED", out))
  res$status[i] <- if (st == 124) "TIMEOUT" else if (st != 0) "FAIL" else if (skipped) "SKIP" else "PASS"
  res$secs[i] <- secs
  cat(sprintf("%-8s %-28s %6.1fs\n", res$status[i], res$file[i], secs))
  if (res$status[i] %in% c("FAIL", "TIMEOUT")) cat(paste0("    | ", tail(out, 20)), sep = "\n")
}
cat(sprintf("\n%d passed, %d failed, %d skipped, %.0fs total\n",
            sum(res$status == "PASS"), sum(res$status %in% c("FAIL", "TIMEOUT")),
            sum(res$status == "SKIP"), sum(res$secs)))
quit(save = "no", status = if (any(res$status %in% c("FAIL", "TIMEOUT"))) 1L else 0L)
