# run_all.R - push-button build of the Pelagic Ocean and Climate Indicators chapter.
#
#   Rscript run_all.R                   # report year = latest complete year on the ERDDAP sources
#   Rscript run_all.R 2025              # a particular report year
#   Rscript run_all.R 2025 --no-render  # pull the data only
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
needed_pk <- c("knitr", "rmarkdown", "pacman", "ncdf4", "httr2", "seacarb", "dplyr", "readr", "lubridate",
               "english", "maps", "raster", "plotly", "rnaturalearthdata",
               "tidyverse", "here", "gridExtra", "stringr", "geomtextpath", "scales", "terra", "tidyterra",
               "metR", "sf", "rnaturalearth")
missing_pk <- needed_pk[!vapply(needed_pk, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_pk)) {
  if (!isTRUE(settings$install_missing))
    stop("Missing R packages: ", paste(missing_pk, collapse = ", "),
         ". Set install_missing = TRUE, or install them from RStudio's Packages pane.", call. = FALSE)
  cat("Installing ", length(missing_pk), " R package(s) from CRAN: ", paste(missing_pk, collapse = ", "), "\n", sep = "")
  utils::install.packages(missing_pk, repos = "https://cloud.r-project.org")
  still <- missing_pk[!vapply(missing_pk, requireNamespace, logical(1), quietly = TRUE)]
  if (length(still)) stop("These packages did not install: ", paste(still, collapse = ", "), call. = FALSE)
}
source(file.path(root, "R", "erddap.R"))

args   <- commandArgs(trailingOnly = TRUE)
if (!length(args))   # no command-line options: take them from the settings above
  args <- as.character(c(if (!is.na(settings$report_year)) settings$report_year,
            if (!isTRUE(settings$render)) "--no-render",
            if (!isTRUE(settings$export)) "--no-export",
            if (isTRUE(settings$refresh)) "--refresh"))
flags  <- args[startsWith(args, "--")]
yr_arg <- args[!startsWith(args, "--")]
unknown <- setdiff(flags, c("--no-render", "--refresh", "--no-export"))
if (length(unknown)) stop("Unknown option(s): ", paste(unknown, collapse = " "), call. = FALSE)

# ---- 1. Report year -----------------------------------------------------------
cat("Pelagic ocean and climate indicators\n")
if (length(yr_arg)) {
  rpt_yr <- suppressWarnings(as.integer(yr_arg[1]))
  if (is.na(rpt_yr)) stop("The report year must be a number, got '", yr_arg[1], "'", call. = FALSE)
  cat("Report year ", rpt_yr, " (given on the command line)\n", sep = "")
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
rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
ok <- logical(0)
cat("\nData pulls (logs in _logs/):\n")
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
if (!all(ok) || !exports_ok) {
  if (sourced) stop("Finished with problems: see the FAIL lines above and the logs in _logs/.", call. = FALSE)
  quit(status = 1)   # from a terminal: a non-zero exit status
}
cat("\nFinished.\n")
