# run_all.R - push-button build of the Pelagic Ocean and Climate Indicators chapter.
#
#   Rscript run_all.R                   # report year = latest complete year on the ERDDAP sources
#   Rscript run_all.R 2025              # a particular report year
#   Rscript run_all.R 2025 --no-render  # pull the data only
#   Rscript run_all.R --no-pull         # render and export from the data already pulled
#   Rscript run_all.R --refresh         # ignore the download caches and pull everything again
#   Rscript run_all.R --no-export       # render the book only, without the exports in step 5
#
# 1. Decides the report year and writes it to report_year.txt, which the chapters
#    (_common.r) and every data pull read. "Latest" means the latest COMPLETE
#    calendar year that all the monthly ERDDAP sources have: an annual mean of part
#    of a year is biased by the seasonal cycle.
# 2. Runs every automated data pull with RPT_YR set. Each pull's output goes to
#    _logs/<script>.log; a failure does not stop the others.
# 3. Checks the inputs that are still made by hand, then renders the book to Word
#    (_build/) if every pull succeeded and nothing is missing.
# 4. While rendering, the chapters also write their exports (CLIMATE_EXPORT=1):
#    the portal CSVs in PelagicClimate_<year>/, the Indicator Dashboard's
#    per-indicator CSVs and the standalone figures.
# 5. Builds the Indicator Dashboard's two input files from them,
#    Indicator_Dashboard/Data/Dashboard_Data_<year>.csv and
#    Dashboard_Map_Data_<year>.csv, and points the dashboard's resource_files at
#    them, then lists every export written.
# 6. Copies what goes into the SAFE report into SAFE_outputs/<year>/, in the same
#    layout as the PS pipeline's: the chapter in Word and its figures as PNG, taken
#    from the Word file and named by their figure numbers (R/safe_outputs.R).
#
# Re-runs are quick: each pull caches what it downloaded and checks the cache
# against the server.
#
# From RStudio, with no terminal: open this file, check the settings below and
# click Source (Cmd+Shift+S on a Mac, Ctrl+Shift+S on Windows). Not Run, which
# runs one line. Progress prints in the Console.

# ---- Settings ---------------------------------------------------------------------
# Used when no options are typed on a command line; options typed there
# (Rscript run_all.R 2025 --no-render) take precedence.
settings <- list(
  report_year     = NA,     # NA = the latest complete year on the ERDDAP sources, or a year such as 2025
  render          = TRUE,   # FALSE = pull the data only
  pull            = TRUE,   # FALSE = skip the data pulls; render and export from the data already pulled
  export          = TRUE,   # FALSE = render the book without the exports
  refresh         = FALSE,  # TRUE  = ignore the download caches and pull everything again
  install_missing = TRUE    # install any missing R packages from CRAN first
)

# ---- Nothing below needs editing ------------------------------------------------------
script_dir <- NULL
for (fr in sys.frames()) if (!is.null(fr$ofile)) script_dir <- dirname(normalizePath(fr$ofile))
sourced <- !is.null(script_dir)   # TRUE when run with RStudio's Source button
if (is.null(script_dir)) {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  f <- gsub("~+~", " ", f, fixed = TRUE)   # Rscript writes each space in the path as ~+~
  script_dir <- if (length(f)) dirname(normalizePath(f)) else getwd()
}
root <- script_dir

# R packages: the data pulls, the dashboard files, and the chapters. _common.r would
# install its own set during the render; installing them here shows progress first.
# pak is listed because _common.r installs it during the render, where R has no CRAN
# mirror set and the install fails. ggplot2, tidyr and the rest of the tidyverse are
# listed one by one because the chapters call them directly, and a tidyverse install
# that is missing one of them still counts as installed.
needed_pk <- c("knitr", "rmarkdown", "pacman", "pak", "ncdf4", "httr2", "seacarb", "dplyr", "readr", "lubridate",
               "english", "maps", "raster", "plotly", "rnaturalearthdata",
               "tidyverse", "ggplot2", "tidyr", "purrr", "tibble", "forcats", "broom", "rvest", "xml2", "vroom",
               "here", "gridExtra", "stringr", "geomtextpath", "scales", "terra", "tidyterra",
               "metR", "sf", "rnaturalearth")
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
# Each package is loaded in a fresh R session, as the render loads it, so one that is
# missing, half installed or too old for another shows up here. Otherwise the chapters'
# pacman::p_load() only warns, and the render stops partway through on an error such as
# 'could not find function "theme_minimal"'. Returns the packages that fail, with why.
pk_problems <- function(pk) {
  f <- tempfile(fileext = ".R"); on.exit(unlink(f))
  writeLines(c(paste0("pk <- c(", paste0('"', pk, '"', collapse = ", "), ")"),
               "for (p in pk) {",
               "  e <- tryCatch({ suppressPackageStartupMessages(library(p, character.only = TRUE)); NULL },",
               "                error = function(e) conditionMessage(e))",
               "  if (!is.null(e)) cat('PKGFAIL', p, gsub('\\\\s+', ' ', e), '\\n', sep = '\\t')",
               "}",
               "cat('PKGDONE\\n')"), f)
  out <- suppressWarnings(system2(rscript, shQuote(f), stdout = TRUE, stderr = TRUE))
  if (!any(out == "PKGDONE"))
    stop("Could not check the R packages:\n", paste(tail(out, 10), collapse = "\n"), call. = FALSE)
  out <- strsplit(grep("^PKGFAIL\t", out, value = TRUE), "\t")
  setNames(vapply(out, `[`, "", 3), vapply(out, `[`, "", 2))
}
cat("Checking R packages ... "); utils::flush.console()
bad <- pk_problems(needed_pk)
cat(if (length(bad)) "\n" else "ok\n\n")
if (length(bad)) {
  broken <- vapply(names(bad), function(p) nzchar(system.file(package = p)), logical(1))
  if (any(broken))
    cat("Installed but will not load:\n", paste0("  ", names(bad)[broken], ": ", bad[broken], "\n"), sep = "")
  if (!isTRUE(settings$install_missing))
    stop("R packages to install: ", paste(names(bad), collapse = ", "),
         ". Set install_missing = TRUE, or install them from RStudio's Packages pane.", call. = FALSE)
  cat("Installing ", length(bad), " R package(s) from CRAN: ", paste(names(bad), collapse = ", "), "\n", sep = "")
  utils::install.packages(names(bad), repos = "https://cloud.r-project.org")
  bad <- pk_problems(names(bad))
  if (length(bad))
    stop("These R packages still will not load:\n", paste0("  ", names(bad), ": ", bad, collapse = "\n"),
         "\nUpdating the packages named in the message (RStudio's Packages pane, Update) usually fixes it.",
         call. = FALSE)
}
source(file.path(root, "R", "erddap.R"))

# The book finds this folder with here::here(), which stops at the nearest folder that
# holds a .here file, an .Rproj file or .git. This folder's .here keeps it here when
# the folder sits inside another project (beside run_ps_pipeline.R, say) and has no
# .git of its own, as in a zip download. Checked now, in a fresh R started here as
# the render starts it, rather than when the render begins hours later.
here_root <- function() {
  owd <- setwd(root); on.exit(setwd(owd))
  out <- suppressWarnings(system2(rscript, c("-e", shQuote("cat(here::here())")), stdout = TRUE, stderr = FALSE))
  if (length(out)) normalizePath(utils::tail(out, 1), mustWork = FALSE) else ""
}
if (!identical(here_root(), normalizePath(root))) {
  if (!file.exists(file.path(root, ".here"))) {
    file.create(file.path(root, ".here"))
    cat("Added an empty .here file to this folder, so the book finds its files here.\n\n")
  }
  if (!identical(here_root(), normalizePath(root)))
    stop("here::here() finds ", here_root(), ", not this folder, so the book would not find its files. ",
         "Is there a .here file here?", call. = FALSE)
}

args   <- commandArgs(trailingOnly = TRUE)
if (!length(args))   # no command-line options: take them from the settings above
  args <- as.character(c(if (!is.na(settings$report_year)) settings$report_year,
            if (!isTRUE(settings$render)) "--no-render",
            if (!isTRUE(settings$pull)) "--no-pull",
            if (!isTRUE(settings$export)) "--no-export",
            if (isTRUE(settings$refresh)) "--refresh"))
flags  <- args[startsWith(args, "--")]
yr_arg <- args[!startsWith(args, "--")]
unknown <- setdiff(flags, c("--no-render", "--no-pull", "--refresh", "--no-export"))
pull    <- !("--no-pull" %in% flags)
if (!pull && "--no-render" %in% flags) stop("--no-pull with --no-render leaves nothing to do.", call. = FALSE)
if (length(unknown)) stop("Unknown option(s): ", paste(unknown, collapse = " "), call. = FALSE)

# ---- 1. Report year -----------------------------------------------------------
cat("Pelagic ocean and climate indicators\n")
if (length(yr_arg)) {
  rpt_yr <- suppressWarnings(as.integer(yr_arg[1]))
  if (is.na(rpt_yr)) stop("The report year must be a number, got '", yr_arg[1], "'", call. = FALSE)
  cat("Report year ", rpt_yr, " (given on the command line)\n", sep = "")
} else if (!pull) {
  # no pull: the year the data on disk were pulled for
  rpt_yr <- suppressWarnings(as.integer(readLines(file.path(root, "report_year.txt"), n = 1, warn = FALSE)))
  if (!length(rpt_yr) || is.na(rpt_yr))
    stop("--no-pull needs the year the data were pulled for: report_year.txt has none. ",
         "Give it, as in Rscript run_all.R 2025 --no-pull.", call. = FALSE)
  cat("Report year ", rpt_yr, " (from report_year.txt, the year the data were pulled for)\n", sep = "")
} else {
  sources <- c("Sea surface temperature"   = "CRW_sst_v3_1_monthly",
               "Chlorophyll-a"             = "esa-cci-chla-monthly-v6-0",
               "Median phytoplankton size" = newest_versioned("md50_exp_"))
  latest <- vapply(sources, latest_complete_year, 1L)
  for (i in seq_along(sources))
    cat(sprintf("  %-26s %-27s latest complete year %d (latest month %s)\n", names(sources)[i],
                sources[i], latest[i], format(max(erddap_times(sources[i])), "%Y-%m")))
  rpt_yr <- min(latest)
  cat("Report year ", rpt_yr, " (the latest complete year all of them have)\n", sep = "")
}
writeLines(as.character(rpt_yr), file.path(root, "report_year.txt"))
Sys.setenv(RPT_YR = rpt_yr)
if ("--refresh" %in% flags) Sys.setenv(ERDDAP_REFRESH = "1")
export <- !("--no-export" %in% flags)
Sys.setenv(CLIMATE_EXPORT = if (export) "1" else "0")

# ---- 2. Data pulls ------------------------------------------------------------
steps <- c(
  "Sea surface temperature"      = "Sea_Surface_Temperature/get_sst_data.R",
  "Ocean color (chlorophyll-a)"  = "Ocean_Color/get_chl_data.R",
  "Median phytoplankton size"    = "Median_Phytoplankton_Size/get_medphyto_ts.R",
  "Temperature at depth"         = "Temperature_at_Depth/get_tatd_data.R",
  "Ocean pH"                     = "Oceanic_pH/get_ph_data.R",
  "Fronts (STF and TZCF)"        = "Fronts/get_fronts_data.R",
  "Bigeye forecast, MD50 input"  = "Bigeye_Forecast/get_bigeye_forecast_data.R"
)
log_dir <- file.path(root, "_logs")
dir.create(log_dir, showWarnings = FALSE)
ok <- logical(0)
if (!pull) {
  cat("\nSkipping the data pulls (--no-pull): rendering from the data already pulled.\n")
  steps <- steps[0]
} else cat("\nData pulls (logs in _logs/):\n")
for (nm in names(steps)) {
  log <- file.path(log_dir, sub("\\.R$", ".log", basename(steps[[nm]])))
  t0 <- Sys.time()
  status <- system2(rscript, shQuote(file.path(root, steps[[nm]])), stdout = log, stderr = log)
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  ok[nm] <- identical(as.integer(status), 0L)
  cat(sprintf("  %-4s %-29s %5.1f min\n", if (ok[nm]) "OK" else "FAIL", nm, mins))
  if (!ok[nm]) {
    tail_lines <- utils::tail(readLines(log, warn = FALSE), 6)
    cat(paste0("         | ", tail_lines, collapse = "\n"), "\n")
  }
}

# ---- 3. Inputs still made by hand ------------------------------------------------
manual <- list(
  "Indicator summary figures (index.qmd): made by hand" =
    paste0("StoryLines_and_Tables/", c(sprintf("Indicator-Table-%d_newFont.png", rpt_yr),
                                       "StoryLines_NaturalVariability_rev.png",
                                       "StoryLines_AnthropogenicChange_rev.png"))
)
missing <- lapply(manual, function(f) f[!file.exists(file.path(root, f))])
missing <- missing[lengths(missing) > 0]
if (length(missing)) {
  cat("\nStill needed before the book can render:\n")
  for (what in names(missing)) cat("  ", what, ":\n", paste0("     ", missing[[what]], "\n"), sep = "")
}
cat("\nNot automated (not in the book yet): chapters 12-15, which need PIFSC Oracle credentials\n",
    "  (Fisheries_Indicators/SAFE_LogDeal_DataDownload.Rmd).\n", sep = "")

# ---- 4. Render ------------------------------------------------------------------
# R started from RStudio or Positron does not always see the shell's PATH, so
# look in the usual install places too.
find_quarto <- function() {
  q <- Sys.getenv("QUARTO_PATH"); if (nzchar(q) && file.exists(q)) return(q)
  q <- Sys.which("quarto")
  if (nzchar(q)) return(unname(q))
  win <- function(...) file.path(...)
  for (q in c("/usr/local/bin/quarto", "/opt/homebrew/bin/quarto", "/Applications/quarto/bin/quarto",
              "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
              "/Applications/Positron.app/Contents/Resources/app/quarto/bin/quarto",
              win(Sys.getenv("ProgramFiles"), "Quarto", "bin", "quarto.exe"),
              win(Sys.getenv("LOCALAPPDATA"), "Programs", "Quarto", "bin", "quarto.exe"),
              win(Sys.getenv("ProgramFiles"), "RStudio", "resources", "app", "bin", "quarto", "bin", "quarto.exe")))
    if (nzchar(q) && file.exists(q)) return(q)
  ""
}
quarto <- find_quarto()
Sys.setenv(QUARTO_R = R.home("bin"))   # Quarto runs the chapters with this same R, whatever the PATH says
rendered <- FALSE                       # (a second Source in the same session must not see the last run's value)
if ("--no-render" %in% flags) {
  cat("\nSkipping the render (--no-render).\n")
} else if (!all(ok) || length(missing)) {
  cat("\nNot rendering: ", if (!all(ok)) "a data pull failed" else "inputs are missing (above)", ".\n", sep = "")
} else if (!nzchar(quarto)) {
  cat("\nNot rendering: Quarto was not found. Install it from https://quarto.org, or run `quarto render` yourself.\n")
} else {
  cat("\nRendering the book (quarto render) ...\n")
  log <- file.path(log_dir, "render.log")
  render_start <- Sys.time()
  status <- system2(quarto, c("render", shQuote(root)), stdout = log, stderr = log)
  rendered <- identical(as.integer(status), 0L)
  if (rendered) cat("Rendered to _build/ (log: _logs/render.log)\n") else {
    cat("Render failed; the end of _logs/render.log:\n")
    cat(paste0("  | ", utils::tail(readLines(log, warn = FALSE), 10), collapse = "\n"), "\n")
  }
}

# ---- 5. Exports -------------------------------------------------------------------
# The chapters wrote their exports during the render. Here the dashboard's two
# input files are built from them, exactly as Johanna's two scripts do.
exports_ok <- TRUE
if (!export) {
  cat("\nSkipping the exports (--no-export).\n")
} else if (!isTRUE(rendered)) {
  cat("\nNo exports: they are written while the book renders.\n")
  exports_ok <- FALSE
} else {
  cat("\nExports:\n")
  run_step <- function(label, script, logname) {
    log <- file.path(log_dir, logname)
    owd <- setwd(root); on.exit(setwd(owd))
    status <- system2(rscript, shQuote(script), stdout = log, stderr = log)
    good <- identical(as.integer(status), 0L)
    cat(sprintf("  %-4s %s\n", if (good) "OK" else "FAIL", label))
    if (!good) cat(paste0("         | ", utils::tail(readLines(log, warn = FALSE), 6), collapse = "\n"), "\n")
    good
  }
  agg_r <- file.path(log_dir, "Aggregate_Dashboard_Data.R")   # the Rmd's code, run without knitting a page
  knitr::purl(file.path(root, "Indicator_Dashboard", "Data", "Aggregate_Dashboard_Data.Rmd"),
              output = agg_r, quiet = TRUE)
  had_rplots <- file.exists(file.path(root, "Rplots.pdf"))
  exports_ok <- run_step("Dashboard_Data (Aggregate_Dashboard_Data.Rmd)", agg_r, "dashboard_data.log") &
    run_step("Dashboard_Map_Data (map_data_for_dashboard.R)",
             file.path(root, "Indicator_Dashboard", "PreProcessing", "map_data_for_dashboard.R"), "dashboard_map_data.log")
  if (!had_rplots) unlink(file.path(root, "Rplots.pdf"))   # the map script opens R's default plot device

  # point the dashboard's deployment file list at this year's files
  dash <- file.path(root, "Indicator_Dashboard", "IndicatorDashboard.Rmd")
  y <- readLines(dash, warn = FALSE)
  y <- sub('^(\\s*- "Data/Dashboard_Data_)\\d{4}(\\.csv")', paste0("\\1", rpt_yr, "\\2"), y)
  y <- sub('^(\\s*- "Data/Dashboard_Map_Data_)\\d{4}(\\.csv")', paste0("\\1", rpt_yr, "\\2"), y)
  writeLines(y, dash)

  # what was written, and what is missing
  portal <- file.path(root, paste0("PelagicClimate_", rpt_yr),
                      paste0(c("AtmosphericCO2", "pH", "SST", "SSTanomaly", "Tat200to300m", "CHL", "CHLanomaly",
                               "MedianPhytoSize", "MedianPhytoSizeAnomaly", "StormCounts", "ACEindex"), "_", rpt_yr, ".csv"))
  dash_files <- file.path(root, "Indicator_Dashboard", "Data",
                          c(paste0(c("CO2", "pH", "ENSO", "PDO", "NPGO", "TatD", "SST", "Chl", "MD50"),
                                   "_Dashboard_Data_", rpt_yr, ".csv"),
                            paste0("Dashboard_Data_", rpt_yr, ".csv"), paste0("Dashboard_Map_Data_", rpt_yr, ".csv")))
  fresh <- function(f) file.exists(f) & file.mtime(f) >= render_start
  figs <- list.files(root, pattern = "\\.(pdf|png)$", recursive = TRUE, full.names = TRUE)
  figs <- figs[file.mtime(figs) >= render_start &
                 !grepl("/_build/|/_logs/|/\\.quarto/|/STFfigures/|/TZCFfigures/|/Rplots\\.pdf$", figs)]
  cat(sprintf("  Portal CSVs      %2d of %2d in PelagicClimate_%d/\n", sum(fresh(portal)), length(portal), rpt_yr))
  cat(sprintf("  Dashboard files  %2d of %2d in Indicator_Dashboard/Data/\n", sum(fresh(dash_files)), length(dash_files)))
  cat(sprintf("  Figures          %2d PDF/PNG files in the indicator folders\n", length(figs)))
  gone <- c(portal, dash_files)[!fresh(c(portal, dash_files))]
  if (length(gone)) {
    exports_ok <- FALSE
    cat("  Not written this run:\n", paste0("     ", sub(paste0(root, "/"), "", gone, fixed = TRUE), "\n"), sep = "")
  }
}
# ---- 6. SAFE_outputs -----------------------------------------------------------------
# Copies of what goes into the SAFE report, in the same layout as the PS pipeline's
# (R/safe_outputs.R). Only after a render: the copies come from the Word file.
if (isTRUE(rendered)) {
  source(file.path(root, "R", "safe_outputs.R"))
  docx <- list.files(file.path(root, "_build"), pattern = "\\.docx$", full.names = TRUE)
  docx <- docx[which.max(file.mtime(docx))]   # named after the folder, so not fixed
  so <- tryCatch(safe_collect(root, rpt_yr, "Pelagic ocean and climate indicators chapter",
                              docx = docx, made_by = "run_all.R",
                              note = c("", "The chapter has no Word tables: its indicator summary table is a picture,",
                                       "the first figure. Not here: the data series, which are in",
                                       paste0("PelagicClimate_", rpt_yr, "/ and Indicator_Dashboard/Data/."))),
                 error = function(e) { cat("\nCould not fill SAFE_outputs: ", conditionMessage(e), "\n", sep = ""); NULL })
  if (!is.null(so)) cat(sprintf("\nSAFE_outputs: %d file(s) copied into %s\n", length(so$written), so$dir))
}

if (!all(ok) || !exports_ok) {
  if (sourced) stop("Finished with problems: see the FAIL lines above and the logs in _logs/.", call. = FALSE)
  quit(status = 1)   # from a terminal: a non-zero exit status
}
cat("\nFinished.\n")
