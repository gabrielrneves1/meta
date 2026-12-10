# One-time install of the packages the app needs.
# Keep this list and `need` in run_app.R the same (tests/test_audit.R checks that every package the code calls is here).
pkgs <- c("shiny", "bslib", "DT", "htmltools", "meta", "metafor", "metadat", "svglite", "ragg",
          "survival", "IPDfromKM",   # survival and IPDfromKM are for Kaplan-Meier mode
          "estmeansd",   # skewed-data methods in the median-to-mean calculator
          "lme4",        # GLMM for single proportions (logit); without it the app falls back to inverse variance
          "officer", "openxlsx", "xml2", "zip",   # .docx and .xlsx exports (Evidence, GRADE, Writing)
          "robvis", "ggplot2",   # risk-of-bias figures
          "openssl",   # accounts: password hashes (R/auth.R)
          "httr2", "jsonlite", "curl", "mirai", "promises", "pdftools", "jpeg")   # optional AI features (Claude) and the searches
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
# a CRAN mirror when none is set (Rscript and CI have none, and install.packages() would stop)
if (identical(getOption("repos")[["CRAN"]], "@CRAN@") || is.null(getOption("repos")[["CRAN"]])) options(repos = c(CRAN = "https://cloud.r-project.org"))
if (length(missing)) install.packages(missing)
cat("meta version:", as.character(packageVersion("meta")), "(8.0 or later is required)\n")

