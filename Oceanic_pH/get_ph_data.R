# Replaces the manual HOT-DOGS download, pH_prep.Rmd, and the Matlab csysUI.m step
# that produce the inputs of 02-Oceanic-pH.qmd, all in R.
#
# 1. Queries HOT-DOGS (bottle time series) for total alkalinity and dissolved
#    inorganic carbon at station ALOHA (station 2), 5 m, as the notes in the .qmd
#    describe, and writes TA_<rpt_yr>.csv and DIC_<rpt_yr>.csv.
# 2. Matches the two by cruise, date and julian day (as pH_prep.Rmd does) and writes
#    TA_DIC_<rpt_yr>_withDate.csv and TA_DIC_<rpt_yr>.csv.
# 3. Computes total-scale pH with seacarb using the csysUI.m settings: Mehrbach
#    constants as refit by Lueker et al. (2000), T = 25 C, S = 35, P = 5 bar, from
#    alkalinity and DIC. Writes pH_<rpt_yr>.dat (8 columns in csysUI order; the .qmd
#    uses "pH Total").
#
# seacarb is not the same code as Zeebe's csysUI.m. The two should agree closely,
# but other constants (e.g. total boron, KHSO4, Kw) may differ slightly, so values
# can differ from earlier reports by a small constant offset.
#
# Note the HOT-DOGS form accepts years up to 2024; there is a one-year lag.
# Output is written to the folder containing this script.

library(dplyr)
library(readr)
library(httr2)
library(lubridate)
library(seacarb)

# Output goes next to this script (works with source() or Rscript)
script_dir <- NULL
for (fr in sys.frames()) {
  if (!is.null(fr$ofile)) script_dir <- dirname(normalizePath(fr$ofile))
}
if (is.null(script_dir)) {
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  f <- gsub("~+~", " ", f, fixed = TRUE)   # Rscript writes each space in the path as ~+~
  script_dir <- if (length(f)) dirname(normalizePath(f)) else getwd()
}
Dir <- script_dir

# The report year: RPT_YR, else report_year.txt (see R/report_year.R)
source(file.path(dirname(Dir), "R", "report_year.R"))
rpt_yr <- report_year(dirname(Dir))
message("Ocean pH, report year ", rpt_yr)

# ---- 1. HOT-DOGS download ----------------------------------------------------
# `ov` is the position of the variable in the form's drop-down list:
# 10 = Dissolved Inorganic Carbon, 12 = Alkalinity.
hot_query <- function(op, ov, tries = 3) {
  for (k in seq_len(tries)) {
    out <- tryCatch({
      request("https://hahana.soest.hawaii.edu/hd-cgi-bin/mymatweb2.php") |>
        req_body_form(mlmfile = "bseries", hdm = "18", date = "none", ipn = "none",
                      trackv = "none", year = "", op = op, ov = as.character(ov),
                      station = "2", funcgrp = "Depth", fgv = "1",
                      func = "Horizon", fv = "3", val = "5",   # Horizon at 5 m
                      grp = "(none)", gv = "1", otype = "text", otv = "2") |>
        req_timeout(120) |>
        req_perform() |>
        resp_body_string()
    }, error = function(e) NULL)
    if (!is.null(out) && grepl("^crn,", gsub("<[^>]*>", "", out), perl = TRUE, useBytes = TRUE) ||
        (!is.null(out) && any(grepl("^crn,", strsplit(gsub("<[^>]*>", "", out), "\n")[[1]])))) {
      return(out)
    }
    Sys.sleep(5 * k)
  }
  stop("HOT-DOGS query failed for ", op)
}

# Returns a data frame with the same single-line header the original CSVs used:
# "crn #", "date mmddyy", "julian day", "<variable> <units>"
parse_hot <- function(txt) {
  x <- strsplit(gsub("<[^>]*>", "", txt), "\n")[[1]]
  i <- grep("^crn,", x)
  stopifnot(length(i) == 1)
  nm <- trimws(strsplit(x[i], ",")[[1]])
  un <- trimws(strsplit(x[i + 1], ",")[[1]])
  d <- x[(i + 2):length(x)]
  d <- d[grepl("^\\s*[0-9]+\\s*,", d)]
  out <- read.csv(text = d, header = FALSE, strip.white = TRUE)
  names(out) <- paste(nm, un)
  out
}

ta  <- parse_hot(hot_query("Alkalinity", 12))
dic <- parse_hot(hot_query("Dissolved Inorganic Carbon", 10))
names(ta)[1:3] <- names(dic)[1:3] <- c("crn #", "date mmddyy", "julian day")
write_csv(ta,  file.path(Dir, sprintf("TA_%d.csv", rpt_yr)))
write_csv(dic, file.path(Dir, sprintf("DIC_%d.csv", rpt_yr)))
message(nrow(ta), " alkalinity and ", nrow(dic), " DIC samples downloaded")

# ---- 2. Match by date (as in pH_prep.Rmd) -----------------------------------
TA_DIC_match <- inner_join(ta, dic, by = c("crn #", "date mmddyy", "julian day"))
stopifnot(nrow(TA_DIC_match) > 0, ncol(TA_DIC_match) == 5)
# Dates are m(m)ddyy numbers; check they parse to plausible years (1988 on)
yrs <- year(mdy(TA_DIC_match$`date mmddyy`))
stopifnot(!anyNA(yrs), all(yrs >= 1988 & yrs < rpt_yr), !is.unsorted(yrs))
write_csv(TA_DIC_match, file.path(Dir, sprintf("TA_DIC_%d_withDate.csv", rpt_yr)))
write_csv(TA_DIC_match[, 4:5], file.path(Dir, sprintf("TA_DIC_%d.csv", rpt_yr)),
          col_names = FALSE)

# ---- 3. Carbonate system (replaces csysUI.m) --------------------------------
alk <- TA_DIC_match[[4]]    # umol/kg
dic <- TA_DIC_match[[5]]    # umol/kg
carb_args <- list(flag = 15, var1 = alk * 1e-6, var2 = dic * 1e-6, S = 35, T = 25,
                  Patm = 1, P = 5, Pt = 0, Sit = 0, k1k2 = "l")  # "l" = Lueker et al. 2000
tot  <- do.call(carb, c(carb_args, pHscale = "T"))
free <- do.call(carb, c(carb_args, pHscale = "F"))

out <- data.frame(
  CO2 = tot$CO2 * 1e6, `HCO3-` = tot$HCO3 * 1e6, `CO3--` = tot$CO3 * 1e6,
  DIC = tot$DIC * 1e6, ALK = tot$ALK * 1e6, pCO2 = tot$pCO2,
  `pH Total` = tot$pH, `pH Free` = free$pH, check.names = FALSE
)
write_csv(out, file.path(Dir, sprintf("pH_%d.dat", rpt_yr)))
message("Wrote pH_", rpt_yr, ".dat (", nrow(out), " rows; pH Total ",
        sprintf("%.3f-%.3f", min(out$`pH Total`), max(out$`pH Total`)), ") to ", Dir)
