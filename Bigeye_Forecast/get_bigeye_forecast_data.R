# Replaces BigeyeForecast_access.jnl (PyFerret) with R.
#
#   Rscript Bigeye_Forecast/get_bigeye_forecast_data.R   # usually run by run_all.R
#   RPT_YR=2025 Rscript Bigeye_Forecast/get_bigeye_forecast_data.R
#   ERDDAP_REFRESH=1 ...                                 # ignore the yearly cache
#
# For each year Jan 1998 - Dec <rpt_yr>, takes the monthly estimated median
# phytoplankton size (the newest md50_exp_<year> dataset on OceanWatch ERDDAP) over
# the forecast area defined by Forecast_area.nc, averages over space, then over the
# year, and writes the six MedPhyto_Bigeye_Forecast_ts_*.dat files that
# 15-Bigeye-Forecast.qmd reads (5 header lines, then "DD-MON-YYYY HH:MM,value", one
# row per year).
#
# Nothing in this script changes from year to year. The report year comes from
# R/report_year.R; months are found on the dataset's time axis. MD50 is re-issued
# under a new dataset ID each year with every year reprocessed; yearly results are
# cached per dataset ID, so a new ID is pulled in full and a re-run of the same
# one is quick.
#
# 15-Bigeye-Forecast.qmd also needs CPUEWPUE_<rpt_yr>.csv, which is written by
# 14-Bigeye_recruitment_index.qmd (it needs the fisheries database); this script
# does not make it.
#
# Method: what the .jnl's `md50_regrid[i=@ave, j=@ave, gt=tann@ave]` computes, checked
# against PyFerret 7.6.3 on 2026-11-27 (within 0.001 um for 1998, 1999, 2024, 2025;
# the earlier row-mean version of this script was 0.03-0.06 um higher).
# - Forecast_area.nc is on a 0.1 degree grid (180-235E, 0-40N); its points coincide
#   with every 2nd point of the 0.05 degree md50 grid, so Ferret's linear regridding
#   reduces to taking every 2nd cell. Cells where Area is missing or <= 0 are masked.
# - Time first (Ferret regrids before it averages): each cell's annual mean over its
#   months with data, each month weighted by the part of its time cell (midpoint to
#   midpoint between stamps) inside the calendar year. MD50 is stamped on the 1st, so
#   January counts for 15.5 days, February-December in full, and the next January
#   for 15.5 days (its cell starts on 16 December).
# - Then space: the cos(latitude)-weighted mean of those annual values, as Ferret's
#   @ave over x and y together computes (not a mean of latitude-row means).
# A residual of up to 0.001 um against PyFerret is not explained.
# Output is written to the folder containing this script.

library(ncdf4)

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
Dir  <- script_dir
root <- dirname(Dir)
source(file.path(root, "R", "erddap.R"))
source(file.path(root, "R", "report_year.R"))

first_yr <- 1998
dataset  <- newest_versioned("md50_exp_")
var      <- "MD50"
rpt_yr   <- report_year(root, auto = function() latest_complete_year(dataset))
message("Bigeye forecast MD50 series, report year ", rpt_yr, ", from ", dataset)

# Same six file chunks as the .jnl script; the last one runs to the report year.
# 15-Bigeye-Forecast.qmd reads these six names explicitly.
chunks <- list(
  "9802" = 1998:2002, "0307" = 2003:2007, "0812" = 2008:2012,
  "1317" = 2013:2017, "1822" = 2018:2022, "2325" = 2023:rpt_yr
)

# ---- Forecast area mask ------------------------------------------------------
nc <- nc_open(file.path(Dir, "Forecast_area.nc"))
area  <- ncvar_get(nc, "Area")                    # lon x lat, sq km
lon_a <- as.numeric(ncvar_get(nc, "Lon"))
lat_a <- as.numeric(ncvar_get(nc, "Lat"))
nc_close(nc)
mask <- !is.na(area) & area > 0
coslat <- cos(lat_a * pi / 180)

# Ferret's time cells on the dataset's whole time axis (midpoint to midpoint; the
# first and last cells are symmetric about their stamps).
tt <- as.numeric(erddap_times(dataset)); nt <- length(tt)
cell_lo <- c(tt[1] - (tt[2] - tt[1]) / 2, (tt[-1] + tt[-nt]) / 2)
cell_hi <- c((tt[-1] + tt[-nt]) / 2, tt[nt] + (tt[nt] - tt[nt - 1]) / 2)

# Annual value for one year: per-cell weighted annual mean, then cos(lat) area mean.
annual_value <- function(yr) {
  a <- as.numeric(as.POSIXct(sprintf("%d-01-01", yr), tz = "UTC"))
  b <- as.numeric(as.POSIXct(sprintf("%d-01-01", yr + 1), tz = "UTC"))
  w <- pmax(0, pmin(b, cell_hi) - pmax(a, cell_lo))
  k <- which(w > 0)                               # this year's months and the next January
  stopifnot(all(diff(k) == 1), sum(format(as.POSIXct(tt[k], origin = "1970-01-01", tz = "UTC"), "%Y") == yr) == 12)
  url <- sprintf("%s%s.nc?%s[%d:1:%d][(%g):2:(%g)][(%g):2:(%g)]",
                 ERDDAP_GRIDDAP, dataset, var, min(k) - 1, max(k) - 1,
                 min(lat_a), max(lat_a), min(lon_a), max(lon_a))
  f <- erddap_fetch(url)
  on.exit(unlink(f))
  nc <- nc_open(f)
  on.exit(nc_close(nc), add = TRUE, after = FALSE)
  v    <- ncvar_get(nc, var, collapse_degen = FALSE)   # lon x lat x time
  lon  <- as.numeric(ncvar_get(nc, "longitude"))
  lat  <- as.numeric(ncvar_get(nc, "latitude"))
  tim  <- as.numeric(ncvar_get(nc, "time"))
  # The ERDDAP grid must match the forecast-area grid and the requested months
  stopifnot(dim(v)[1:2] == dim(area), length(tim) == length(k), max(abs(tim - tt[k])) < 1,
            max(abs(lon - lon_a)) < 1e-6, max(abs(lat - lat_a)) < 1e-6)
  num <- den <- 0
  for (j in seq_along(k)) {
    x <- v[, , j]; x[is.nan(x)] <- NA
    ok <- !is.na(x)
    num <- num + ifelse(ok, x * w[k[j]], 0)
    den <- den + ok * w[k[j]]
  }
  ann <- num / den
  ann[den == 0 | !mask] <- NA
  ok <- !is.na(ann)
  W <- matrix(coslat, nrow(ann), ncol(ann), byrow = TRUE)
  sum(ann[ok] * W[ok]) / sum(W[ok])
}

# ---- Annual means, cached per dataset ID and year -----------------------------
# The dataset's last year is always recomputed: its value would change if a following
# January were added under the same ID.
METHOD <- "ferret: per-cell tann@ave, then cos(lat) area mean"
years <- first_yr:rpt_yr
cache_file <- file.path(Dir, ".bigeye_yearly_cache.rds")
cache <- if (file.exists(cache_file) && !nzchar(Sys.getenv("ERDDAP_REFRESH"))) readRDS(cache_file) else NULL
if (is.null(cache) || !identical(names(cache), c("dataset", "year", "value", "method")))
  cache <- data.frame(dataset = character(), year = integer(), value = numeric(), method = character(),
                      stringsAsFactors = FALSE)
last_yr <- as.integer(format(as.POSIXct(tt[nt], origin = "1970-01-01", tz = "UTC"), "%Y"))
cache <- cache[cache$dataset == dataset & cache$method == METHOD & cache$year != last_yr, ]
for (yr in setdiff(years, cache$year)) {
  cache <- rbind(cache, data.frame(dataset = dataset, year = yr, value = annual_value(yr), method = METHOD,
                                   stringsAsFactors = FALSE))
  saveRDS(cache, cache_file)
  message("Year ", yr, " done")
}
ann <- cache[cache$year %in% years, ]
ann <- ann[order(ann$year), ]
stopifnot(identical(ann$year, years))

# ---- Write the six files ----------------------------------------------------
for (nm in names(chunks)) {
  rows <- ann[ann$year %in% chunks[[nm]], ]
  header <- c(
    sprintf("VARIABLE : annual mean median phytoplankton size (um ESD), from %s", dataset),
    "FILENAME : written by get_bigeye_forecast_data.R",
    "SUBSET   : forecast area from Forecast_area.nc; per-cell annual mean (Ferret tann@ave), then cos(lat) area mean",
    sprintf("TIME     : %d points", nrow(rows)),
    "FORMAT   : comma-separated; first column is date (mid-year), second is value"
  )
  writeLines(c(header, sprintf("01-JUL-%d 12:00,%.6f", rows$year, rows$value)),
             file.path(Dir, sprintf("MedPhyto_Bigeye_Forecast_ts_%s.dat", nm)))
}
message("Wrote ", length(chunks), " MedPhyto_Bigeye_Forecast_ts_*.dat files to ", Dir)
