# report_year.R - the one place the chapter's report year is decided.
#
# Sourced by _common.r (for the chapters) and by every get_*.R data pull, so the
# data and the text always describe the same year. Precedence:
#
#   1. the RPT_YR environment variable - run_all.R sets it for every step it runs;
#      set it yourself to run one script for a particular year
#   2. report_year.txt at the repository root - written by run_all.R, so an
#      interactive render in RStudio uses the year the data were last pulled for
#   3. auto(), when the caller supplies one - the ERDDAP pulls pass "the latest
#      complete year of my dataset", so they still run on their own
#
# There is no year written into any script. To change it, run
# `Rscript run_all.R <year>`, or edit report_year.txt.

report_year <- function(root, auto = NULL) {
  env <- Sys.getenv("RPT_YR")
  if (nzchar(env)) {
    yr <- suppressWarnings(as.integer(env))
    if (is.na(yr)) stop("RPT_YR must be a year, got '", env, "'", call. = FALSE)
    return(yr)
  }
  f <- file.path(root, "report_year.txt")
  if (file.exists(f)) {
    yr <- suppressWarnings(as.integer(trimws(readLines(f, n = 1, warn = FALSE))))
    if (!is.na(yr)) return(yr)
    stop(f, " does not hold a year", call. = FALSE)
  }
  if (!is.null(auto)) return(auto())
  stop("No report year is set. Run `Rscript run_all.R` (latest complete year), ",
       "`Rscript run_all.R 2025`, or set the RPT_YR environment variable.", call. = FALSE)
}
