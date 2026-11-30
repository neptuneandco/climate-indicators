# Replaces TatDepth_access.jnl (PyFerret) and the TatD part of
# Indicator_Dashboard/PreProcessing/map_data_for_dashboard.R with R.
#
# The jnl read NCEP GODAS potential temperature from the APDRC OPeNDAP server,
# which is no longer available. This script uses the same GODAS product from
# NOAA PSL (yearly pottmp.YYYY.nc files), read over OPeNDAP so that only the 7
# levels used (20-26) are transferred: about 5 s per year. The NetCDF Subset
# Service, used before, can only return all 40 levels (~47 MB per year over the
# map region), and PSL dropped or rate-limited those requests (2026-11-25/26). The
# two routes give the same values (checked against cached years on 2026-11-26).
# The APDRC and PSL products were not compared numerically.
#
# Part 1: 195-303 m (GODAS levels 20-26) temperature averaged over 15-45N,
#   180-120W for every month Jan 1980 - Dec <rpt_yr>; writes T_at_200300_ts.dat
#   (9 header lines, then "DD-MON-YYYY HH:MM,value"), as 08-Temperature-at-Depth.qmd
#   reads it (skip = 9).
# Part 2: writes T_at_200300_climo_1980thru2009.nc and T_at_200300_yr<rpt_yr>.nc
#   (depth-averaged, native 1 x 1/3 deg grid, 120E-100W, 0-55N).
# Part 3: writes TempAtDepth_map_data_<rpt_yr>.csv (annual map + anomaly).
#
# Averaging, as Ferret's @ave (checked against PyFerret on the same PSL files,
# 2026-11-27): horizontal weights are cos(latitude), vertical weights are layer
# thickness with layer bounds at the midpoints between GODAS levels, and the
# report-year and climatology maps weight each month by its time cell (midway to
# the previous month's time stamp to midway to the next: January 31 days,
# February 29.5, ...), not equally. At the very end of a record Ferret extends the
# last cell by half the previous gap instead; that is not copied (it shifts a
# value by ~1e-4 degC at most).
# The climatology is rebuilt only if its file is missing or was made before the
# month weighting was added.
# Output is written to the folder containing this script.

library(ncdf4)
library(dplyr)

first_yr     <- 1980
climo_years  <- 1980:2009
lev_idx      <- 20:26                 # 1-based GODAS levels: 195, ..., 303 m
ts_lat  <- c(15, 45);  ts_lon  <- c(180, 240)   # 180E to 120W
map_lat <- c(0, 55);   map_lon <- c(120, 260)   # 120E to 100W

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
Dir        <- script_dir
# The report year: RPT_YR, else report_year.txt (see R/report_year.R)
source(file.path(dirname(Dir), "R", "report_year.R"))
rpt_yr     <- report_year(dirname(Dir))
message("Temperature at depth, report year ", rpt_yr)
cache      <- file.path(Dir, ".tatd_yearly_cache.rds")
climo_file <- file.path(Dir, "T_at_200300_climo_1980thru2009.nc")
yr_file    <- file.path(Dir, sprintf("T_at_200300_yr%d.nc", rpt_yr))
# Set build_climo <- FALSE before sourcing to skip the 30 large downloads for the
# 1980-2009 climatology (the time series and report-year grid are still written;
# the anomaly map data are not, since they need the climatology).
if (!exists("build_climo")) build_climo <- TRUE
MAP_WEIGHTING <- "months weighted by time-cell length (Ferret l=@ave)"
climo_current <- function(file) {
  if (!file.exists(file)) return(FALSE)
  nc <- nc_open(file); on.exit(nc_close(nc))
  identical(ncatt_get(nc, 0, "time_weighting")$value, MAP_WEIGHTING)
}
rebuild_climo <- build_climo && !climo_current(climo_file)

psl_opendap <- function(yr) sprintf("https://psl.noaa.gov/thredds/dodsC/Datasets/godas/pottmp.%d.nc", yr)
# Boxes padded by one degree so all cell centers inside the target ranges are kept
box_ts  <- list(north = ts_lat[2] + 1,  south = ts_lat[1] - 1,
                west = ts_lon[1] - 1,   east = ts_lon[2] + 1)
box_map <- list(north = map_lat[2] + 1, south = map_lat[1] - 1,
                west = map_lon[1] - 1,  east = map_lon[2] + 1)

# Reads levels `lev_idx` of one year over a box. The PSL server intermittently
# refuses requests (502/503, and 429 Too Many Requests in bursts), so a failure is
# retried after waits that double up to 15 minutes, and each successful read is
# followed by a short pause so the limit is less likely to trip in the first place.
read_godas_once <- function(yr, box) {
  nc <- nc_open(psl_opendap(yr))
  on.exit(nc_close(nc))
  dn <- vapply(nc$var[["pottmp"]]$dim, function(x) x$name, "")
  stopifnot(identical(dn, c("lon", "lat", "level", "time")))
  lon <- as.numeric(ncvar_get(nc, "lon"))
  lat <- as.numeric(ncvar_get(nc, "lat"))
  lev <- as.numeric(ncvar_get(nc, "level"))
  tim <- as.numeric(ncvar_get(nc, "time"))       # days since 1800-01-01
  ix <- which(lon >= box$west & lon <= box$east)
  iy <- which(lat >= box$south & lat <= box$north)
  stopifnot(all(diff(ix) == 1), all(diff(iy) == 1), length(lev) == 40, length(tim) == 12)
  v <- ncvar_get(nc, "pottmp", start = c(min(ix), min(iy), min(lev_idx), 1),
                 count = c(length(ix), length(iy), length(lev_idx), length(tim)))
  list(v = v - 273.15, lon = lon[ix], lat = lat[iy], lev = lev, tim = tim)       # degC
}
read_godas <- function(yr, box, tries = 8, pause_between = 2) {
  for (k in seq_len(tries)) {
    r <- tryCatch(read_godas_once(yr, box), error = function(e) e)
    if (!inherits(r, "error")) {
      Sys.sleep(pause_between)
      return(r)
    }
    if (k == tries) break
    wait <- min(30 * 2^(k - 1), 900)
    message(sprintf("  %d: read attempt %d/%d failed (%s); waiting %d s", yr, k, tries,
                    conditionMessage(r), wait))
    Sys.sleep(wait)
  }
  stop("Could not read GODAS ", yr, " from ", psl_opendap(yr), " after ", tries, " tries")
}

# Ferret's time-cell length of each monthly stamp, in days: from midway after the
# previous month's stamp to midway before the next month's. GODAS stamps are the
# 1st of each month.
month_weights <- function(day) {
  d <- as.Date(day, origin = "1800-01-01")
  stopifnot(all(format(d, "%d") == "01"))
  nxt <- as.Date(vapply(d, function(x) seq(x, by = "1 month", length.out = 2)[2], 0), origin = "1970-01-01")
  prv <- as.Date(vapply(d, function(x) seq(x, by = "-1 month", length.out = 2)[2], 0), origin = "1970-01-01")
  as.numeric(nxt - prv) / 2
}

# Layer thickness from midpoints between levels (Ferret's default box bounds)
layer_thickness <- function(lev) {
  n <- length(lev)
  mid <- (lev[-1] + lev[-n]) / 2
  lower <- c(lev[1] - (mid[1] - lev[1]), mid)
  upper <- c(mid, lev[n] + (lev[n] - mid[n - 1]))
  upper - lower
}

process_year <- function(yr, need_map) {
  g <- read_godas(yr, if (need_map) box_map else box_ts)
  lon <- g$lon; lat <- g$lat; tim <- g$tim
  v <- g$v                                     # lon x lat x level (the 7 in lev_idx) x time, degC
  thick <- layer_thickness(g$lev)[lev_idx]     # bounds from all 40 levels, as before

  # Regional mean: one combined weighted average over x, y and the 7 levels
  il <- which(lon >= ts_lon[1] & lon <= ts_lon[2])
  ia <- which(lat >= ts_lat[1] & lat <= ts_lat[2])
  W <- outer(outer(rep(1, length(il)), cos(lat[ia] * pi / 180)), thick)
  value <- vapply(seq_along(tim), function(t) {
    x <- v[il, ia, , t]
    ok <- !is.na(x)
    sum(x[ok] * W[ok]) / sum(W[ok])
  }, numeric(1))
  out <- list(ts = data.frame(day = tim, value = value), has_map = need_map)

  if (need_map) {
    # Depth-averaged field per cell and month; keep per-year sums for time means
    jl <- which(lon >= map_lon[1] & lon <= map_lon[2])
    ja <- which(lat >= map_lat[1] & lat <= map_lat[2])
    num <- 0; den <- 0
    for (k in seq_along(lev_idx)) {
      x <- v[jl, ja, k, , drop = FALSE]
      ok <- !is.na(x)
      num <- num + ifelse(ok, x * thick[k], 0)
      den <- den + ifelse(ok, thick[k], 0)
    }
    da <- num / den; da[den == 0] <- NA        # lon x lat x 1 x time
    # Per-year sums for the time means, each month weighted by its time cell
    w <- month_weights(tim)
    out$mapsum <- apply(sweep(ifelse(is.na(da), 0, da), 4, w, `*`), c(1, 2), sum)
    out$mapw   <- apply(sweep(1 * !is.na(da), 4, w, `*`), c(1, 2), sum)
    out$map_weighting <- MAP_WEIGHTING
    out$lon <- lon[jl]; out$lat <- lat[ja]
  }
  out
}

# ---- Part 1 and map accumulation -------------------------------------------
years <- first_yr:rpt_yr
res <- if (file.exists(cache)) readRDS(cache) else list()
for (yr in years) {
  key <- as.character(yr)
  need_map <- (rebuild_climo && yr %in% climo_years) || yr == rpt_yr
  if (is.null(res[[key]]) || (need_map && !identical(res[[key]]$map_weighting, MAP_WEIGHTING))) {
    res[[key]] <- process_year(yr, need_map)
    saveRDS(res, cache)
    message(sprintf("Year %d done%s", yr, if (need_map) " (with map region)" else ""))
  }
}

ts <- do.call(rbind, lapply(res[as.character(years)], `[[`, "ts"))
dt <- as.Date(ts$day, origin = "1800-01-01")
# Guard against missing or duplicated months
stopifnot(nrow(ts) == length(years) * 12,
          format(dt[1], "%Y-%m") == sprintf("%d-01", first_yr),
          format(dt[nrow(ts)], "%Y-%m") == sprintf("%d-12", rpt_yr),
          !anyDuplicated(format(dt, "%Y-%m")))
ts$date <- sprintf("%02d-%s-%d 00:00", as.integer(format(dt, "%d")),
                   toupper(month.abb[as.integer(format(dt, "%m"))]),
                   as.integer(format(dt, "%Y")))

header <- c(
  "VARIABLE : potential temperature (degC), GODAS, averaged over levels 20-26 (195-303 m)",
  "FILENAME : written by get_tatd_data.R",
  "DATA SET : NCEP GODAS pottmp, NOAA PSL",
  "SUBSET   : spatial and depth mean; cos(lat) and layer-thickness weighted",
  sprintf("LATITUDE : %gN to %gN", ts_lat[1], ts_lat[2]),
  sprintf("LONGITUDE: %gE to %gE", ts_lon[1], ts_lon[2]),
  sprintf("TIME     : %d points", nrow(ts)),
  "FORMAT   : comma-separated; first column is date, second is value",
  "---"
)
writeLines(c(header, sprintf("%s,%.6f", ts$date, ts$value)),
           file.path(Dir, "T_at_200300_ts.dat"))
message("Wrote T_at_200300_ts.dat to ", Dir)

# ---- Part 2: climatology and report-year grids ------------------------------
write_grid <- function(g, file, varname) {
  xd <- ncdim_def("longitude", "degrees_east", g$lon)
  yd <- ncdim_def("latitude", "degrees_north", g$lat)
  vd <- ncvar_def(varname, "degC", list(xd, yd), missval = 1e35, prec = "double")
  nc <- nc_create(file, vd)
  # ncvar_put() overwrites NA with the missing value in place, so pass a copy
  ncvar_put(nc, vd, g$v + 0)
  ncatt_put(nc, 0, "time_weighting", MAP_WEIGHTING)
  nc_close(nc)
}
time_mean <- function(entries) {
  s <- Reduce(`+`, lapply(entries, `[[`, "mapsum"))
  w <- Reduce(`+`, lapply(entries, `[[`, "mapw"))
  v <- s / w; v[w == 0] <- NA
  list(v = v, lon = entries[[1]]$lon, lat = entries[[1]]$lat)
}

g_yr <- time_mean(res[as.character(rpt_yr)])
write_grid(g_yr, yr_file, sprintf("TATD_%d", rpt_yr))
if (rebuild_climo) {
  g_climo <- time_mean(res[as.character(climo_years)])
  write_grid(g_climo, climo_file, "TATD_CLIMO")
} else if (file.exists(climo_file)) {
  nc <- nc_open(climo_file)
  g_climo <- list(v = ncvar_get(nc, "TATD_CLIMO"), lon = as.numeric(ncvar_get(nc, "longitude")),
                  lat = as.numeric(ncvar_get(nc, "latitude")))
  nc_close(nc)
  g_climo$v[g_climo$v > 1e30] <- NA
} else {
  g_climo <- NULL
  message("Climatology skipped (build_climo = FALSE) and ", basename(climo_file),
          " does not exist; skipping the anomaly map data.")
}
message("Wrote report-year .nc file", if (!is.null(g_climo)) " and climatology", " to ", Dir)

# ---- Part 3: map data (native resolution) -----------------------------------
# Mirrors prep_map_data() in map_data_for_dashboard.R for the TatD layer.
to_points <- function(v, lon, lat) {
  d <- expand.grid(x = lon, y = lat)
  d$layer <- as.vector(v)
  d[!is.na(d$layer), ]
}
prep_points <- function(d, id, anomaly) {
  d <- d |>
    mutate(x_180 = ifelse(x > 180, x - 360, x)) |>
    rename(x_disp = x, x = x_180)
  if (anomaly) {
    d |> mutate(layer_disp = layer,
                labels = paste0(signif(x, 3), ", ", signif(y, 3),
                                "<br>", id, " Anomaly: ", signif(layer, 3)),
                ID = paste0(id, "_anom"))
  } else {
    d |> mutate(labels = paste0(signif(x, 3), ", ", signif(y, 3),
                                "<br>", id, ": ", signif(layer, 3)),
                ID = id)
  }
}

if (!is.null(g_climo)) {
  map_data <- bind_rows(
    prep_points(to_points(g_yr$v, g_yr$lon, g_yr$lat), "TatD", anomaly = FALSE),
    prep_points(to_points(g_yr$v - g_climo$v, g_yr$lon, g_yr$lat), "TatD", anomaly = TRUE)
  )
  write.csv(map_data, file.path(Dir, sprintf("TempAtDepth_map_data_%d.csv", rpt_yr)))
  message("Wrote TempAtDepth_map_data_", rpt_yr, ".csv to ", Dir)
}
