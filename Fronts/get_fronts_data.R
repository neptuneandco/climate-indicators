# Replaces SAFE_clim_data_download.jnl (PyFerret) with R.
#
#   Rscript Fronts/get_fronts_data.R           # usually run by run_all.R
#   RPT_YR=2025 Rscript Fronts/get_fronts_data.R
#   ERDDAP_REFRESH=1 ...                       # recompute every year and both climatologies
#
# Writes the inputs of the fronts chapter (10-North_Pacific_Subtropical_Front...qmd):
#   SAFE_SST_Q1ave_<yr>.nc          Jan-Mar SST, one layer per year 1985-<yr>, native 0.05 deg
#   SAFE_SST_Q1ave1_<yr>.nc         the same on a 1 deg grid (the 18 degC front index)
#   SAFE_SST_Q1_clim_1985_2009.nc   Jan-Mar SST climatology 1985-2009, native grid
#   SAFE_CHL_Q1ave_<yr>.nc          Jan-Mar chlorophyll-a, one layer per year 1998-<yr>, native 1/24 deg
#   SAFE_CHL_Q1ave025_<yr>.nc, SAFE_CHL_Q1ave050_<yr>.nc, SAFE_CHL_Q1ave1_<yr>.nc
#                                   the same on 0.25, 0.5 and 1 deg grids (1 deg: the 0.2 mg m-3 front index)
#   SAFE_CHL_Q1_clim_1998_2009_050deg.nc   Jan-Mar chlorophyll-a climatology 1998-2009, 0.5 deg
#   longline-front-<yr+1>-add-clim.csv     the TZCF index, downloaded from OceanWatch's
#                                   longline indicators page (see the end of this script)
# Region 180-240E, 5-45N, from OceanWatch ERDDAP (CRW_sst_v3_1_monthly,
# esa-cci-chla-monthly-v6-0). A 0.1 deg margin is downloaded and then dropped, so the
# native files hold the grid cells whose centres are in the region, as the .jnl's
# x=180:240, y=5:45 subset does. The 1, 0.5 and 0.25 deg grids are interpolated from
# those cells only, so, as in PyFerret, their outer lines (180E, 240E, 5N, 45N) are
# missing. (PyFerret's SST subset also takes the row at 45.025N, so its 1 deg SST grid
# has values on 45N; this script leaves 45N missing for both products.)
#
# Nothing in this script changes from year to year: the report year comes from
# R/report_year.R and months are found on each dataset's time axis.
#
# ---- How the Jan-Mar fields are made (Q1_METHOD) ----------------------------
# "ferret" (the default) reproduces what the .jnl computed. In PyFerret,
#   var[t=1-jan-YYYY:1-mar-YYYY@ave]   (chlorophyll; months stamped on the 1st)
#   var[t=31-jan-YYYY:31-mar-YYYY@ave] (SST; months stamped at month end)
# is an average in which each month is weighted by the part of its time cell
# (midpoint to midpoint) that lies between the two dates. So the "Jan-Mar average"
# is close to 1/4 January + 1/2 February + 1/4 March; the exact weights are
# computed from the time axis and printed for each year.
# "equal" is the plain mean of the January, February and March fields.
#
# The climatologies are plain (unweighted) means of monthly fields, as the .jnl's
# seasonal_reg@MOD regridding computes, but which months depends on Q1_METHOD:
# "ferret" takes the months PyFerret puts in seasonal_reg's first ("JFM") cell. That
# cell is days 0-91.311 of a 365.2425-day year counted from 1 January of year 0, so
# with these datasets' time stamps it holds every January, February and March, plus
#   - every 1 April chlorophyll field (1998-2009), and
#   - the 31 December SST fields of the years in which the calendar runs ahead of
#     the 365.2425-day year (9 of 1985-2009: 1988, 1992, 1996, 2000, 2001, 2004,
#     2005, 2008, 2009).
# Checked against PyFerret 7.6.3 on 2026-11-27: this reproduces its climatologies
# exactly; a plain January-March mean is 0.25 degC colder (SST) and 0.013 mg m-3
# higher (chlorophyll) on average. "equal" takes January, February and March only.
#
# Regridding is bilinear, like Ferret's default. (Reading back the native SST file it
# wrote, PyFerret rebuilds the longitude axis with a spacing of 0.04999 instead of
# 0.05, so its 1 deg SST values are interpolated up to 0.015 deg west of where they
# should be: up to 0.03 degC different where the gradient is steep. That is not
# reproduced.)
#
# Output files use 0-360 longitudes, ascending latitude and a standard time axis
# (15 February of each year), and record the dataset and method in their global
# attributes. Re-runs reuse the years already in an earlier output file made from the
# same dataset with the same method (its newest year is recomputed and compared, so a
# dataset reprocessed on the server is caught); a climatology is rebuilt only if its
# file is missing or was made from a different dataset or with different months.
# Output is written to the folder containing this script.

library(ncdf4)

Q1_METHOD <- "ferret"           # "ferret" (as PyFerret computed it) or "equal" (plain Jan-Mar mean)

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

stopifnot(Q1_METHOD %in% c("ferret", "equal"))
lon_rng <- c(180, 240); lat_rng <- c(5, 45); pad <- 0.1
box <- sprintf("[(%g):1:(%g)][(%g):1:(%g)]", lat_rng[1] - pad, lat_rng[2] + pad,
               lon_rng[1] - pad, lon_rng[2] + pad)

products <- list(
  SST = list(dataset = "CRW_sst_v3_1_monthly", var = "sea_surface_temperature", units = "degC",
             first_yr = 1985, clim_years = 1985:2009, window = c("01-31", "03-31"),
             regrid = c(`1` = 1), clim_file = "SAFE_SST_Q1_clim_1985_2009.nc", clim_res = NA),
  CHL = list(dataset = "esa-cci-chla-monthly-v6-0", var = "chlor_a", units = "mg m-3",
             first_yr = 1998, clim_years = 1998:2009, window = c("01-01", "03-01"),
             regrid = c(`025` = 0.25, `050` = 0.5, `1` = 1),
             clim_file = "SAFE_CHL_Q1_clim_1998_2009_050deg.nc", clim_res = 0.5)
)

rpt_yr <- report_year(root, auto = function()
  min(vapply(products, function(p) latest_complete_year(p$dataset), 1L)))
message("Fronts (STF and TZCF), report year ", rpt_yr, ", Jan-Mar method: ", Q1_METHOD)

# ---- Months and weights -------------------------------------------------------------
# Time cells run midpoint to midpoint between stamps (the first and last are
# symmetric), as in Ferret. A month's "ferret" weight is the length of its cell inside
# the window; "equal" gives the January-March stamps a third each.
q1_months <- function(p, year) {
  t <- erddap_times(p$dataset)
  if (Q1_METHOD == "equal") {
    m <- erddap_months(p$dataset, year)
    m <- m[as.integer(substr(m$ym, 6, 7)) %in% 1:3, ]
    m$w <- 1 / 3
    return(m)
  }
  tt <- as.numeric(t); n <- length(tt)
  mid <- (tt[-1] + tt[-n]) / 2
  lo_b <- c(tt[1] - (tt[2] - tt[1]) / 2, mid)
  hi_b <- c(mid, tt[n] + (tt[n] - tt[n - 1]) / 2)
  lo <- as.numeric(as.POSIXct(paste0(year, "-", p$window[1]), tz = "UTC"))
  hi <- as.numeric(as.POSIXct(paste0(year, "-", p$window[2]), tz = "UTC"))
  w <- pmax(0, pmin(hi, hi_b) - pmax(lo, lo_b))
  i <- which(w > 0)
  if (abs(sum(w) - (hi - lo)) > 1)
    stop(sprintf("%s does not cover %d-%s to %d-%s yet (latest month %s)", p$dataset, year, p$window[1],
                 year, p$window[2], format(max(t), "%Y-%m")), call. = FALSE)
  data.frame(i0 = i - 1L, time = tt[i], ym = format(t[i], "%Y-%m"), w = w[i] / sum(w[i]),
             stringsAsFactors = FALSE)
}

# Months of `year` that go into the climatology (see "How the Jan-Mar fields are made").
# "ferret": stamps in the first cell of Ferret's seasonal_reg axis (climatological_axes:
# 0 to 2191.455 hours from 0000-01-01, modulo 365.2425 days); "equal": January-March.
FERRET_JFM_DAYS <- 2191.455 / 24
ferret_mod_day <- function(sec) (sec / 86400 + 719528) %% 365.2425   # 719528 days from 0000-01-01 to 1970-01-01
clim_months <- function(p, year) {
  mm <- erddap_months(p$dataset, year)
  keep <- if (Q1_METHOD == "ferret") ferret_mod_day(mm$time) < FERRET_JFM_DAYS else
    as.integer(substr(mm$ym, 6, 7)) %in% 1:3
  mm[keep, ]
}
CLIM_MONTHS <- if (Q1_METHOD == "ferret") "PyFerret seasonal_reg JFM cell (days 0-91.311 of a 365.2425-day year)" else
  "January, February, March"

# ---- Grids --------------------------------------------------------------------------
ascending <- function(g) {
  o <- order(g$lat)
  list(v = g$v[, o, drop = FALSE], lon = g$lon, lat = g$lat[o])
}
# The cells whose centres are in the region (the download has a margin).
crop_region <- function(v, lon, lat) {
  ix <- which(lon >= lon_rng[1] & lon <= lon_rng[2]); iy <- which(lat >= lat_rng[1] & lat <= lat_rng[2])
  v <- if (length(dim(v)) == 3) v[ix, iy, , drop = FALSE] else v[ix, iy, drop = FALSE]
  list(v = v, lon = lon[ix], lat = lat[iy])
}

# Bilinear interpolation onto target axes (Ferret's default regridding): missing if a
# contributing neighbour is missing; a target that coincides with a source point takes
# that point's value; targets outside the source are missing.
interp_idx <- function(src, tgt) {
  i <- findInterval(tgt, src, rightmost.closed = TRUE)
  inside <- i >= 1 & i < length(src)
  i[!inside] <- 1L
  f <- (tgt - src[i]) / (src[i + 1] - src[i])
  f[abs(f) < 1e-9] <- 0
  f[abs(f - 1) < 1e-9] <- 1
  list(i = i, f = f, inside = inside)
}
regrid_bilinear <- function(v, lon, lat, lon_t, lat_t) {      # v: lon x lat, lat ascending
  blend <- function(A, B, f) {                               # rows of A and B weighted (1-f), f
    A[f == 1, ] <- 0
    B[f == 0, ] <- 0
    (1 - f) * A + f * B
  }
  ix <- interp_idx(lon, lon_t)
  a <- blend(v[ix$i, , drop = FALSE], v[ix$i + 1, , drop = FALSE], ix$f)
  iy <- interp_idx(lat, lat_t)
  b <- t(blend(t(a)[iy$i, , drop = FALSE], t(a)[iy$i + 1, , drop = FALSE], iy$f))
  b[!ix$inside, ] <- NA
  b[, !iy$inside] <- NA
  b
}

# ---- netCDF in and out ---------------------------------------------------------------
write_nc <- function(file, v, lon, lat, years, name, units, attrs) {
  dims <- list(ncdim_def("longitude", "degrees_east", lon), ncdim_def("latitude", "degrees_north", lat))
  if (!is.null(years))
    dims[[3]] <- ncdim_def("time", "days since 1970-01-01", as.numeric(as.Date(sprintf("%d-02-15", years))),
                           calendar = "gregorian")
  vd <- ncvar_def(name, units, dims, missval = -9999, longname = attrs$title, prec = "float", compression = 4)
  tmp <- paste0(file, ".part")
  nc <- nc_create(tmp, vd, force_v4 = TRUE)
  ncvar_put(nc, vd, v + 0)            # ncvar_put() overwrites NA in place; pass a copy
  for (a in names(attrs)) ncatt_put(nc, 0, a, as.character(attrs[[a]]))
  nc_close(nc)
  file.rename(tmp, file)
}
global_att <- function(file, att) {
  if (!file.exists(file)) return(NA)
  nc <- tryCatch(nc_open(file), error = function(e) NULL)
  if (is.null(nc)) return(NA)
  on.exit(nc_close(nc))
  a <- ncatt_get(nc, 0, att)
  if (isTRUE(a$hasatt)) a$value else NA
}
read_q1_file <- function(file) {
  nc <- nc_open(file)
  on.exit(nc_close(nc))
  list(v = ncvar_get(nc, names(nc$var)[1], collapse_degen = FALSE),
       lon = as.numeric(ncvar_get(nc, "longitude")), lat = as.numeric(ncvar_get(nc, "latitude")),
       years = as.integer(format(as.Date(ncvar_get(nc, "time"), origin = "1970-01-01"), "%Y")))
}

# ---- One product ----------------------------------------------------------------------
build <- function(key, p, refresh) {
  years     <- p$first_yr:rpt_yr
  clim_file <- file.path(Dir, p$clim_file)

  # Years already computed: the earlier output (any report year) with the most of
  # them, made from this dataset with this method.
  cached <- NULL
  if (!refresh) {
    for (f in list.files(Dir, sprintf("^SAFE_%s_Q1ave_\\d{4}\\.nc$", key), full.names = TRUE)) {
      if (!identical(global_att(f, "source_dataset"), p$dataset) ||
          !identical(global_att(f, "q1_method"), Q1_METHOD)) next
      x <- tryCatch(read_q1_file(f), error = function(e) NULL)
      if (!is.null(x)) x[c("v", "lon", "lat")] <- crop_region(x$v, x$lon, x$lat)   # older files kept a margin
      if (!is.null(x) && (is.null(cached) || length(x$years) > length(cached$years))) cached <- x
    }
  }
  need_clim <- refresh || !identical(global_att(clim_file, "source_dataset"), p$dataset) ||
    !identical(global_att(clim_file, "clim_months"), CLIM_MONTHS)

  # The newest reused year is recomputed and compared; then only missing years (and
  # the base years, if the climatology is being rebuilt) are downloaded.
  reuse    <- if (is.null(cached)) integer(0) else intersect(years, cached$years)
  check_yr <- if (length(reuse)) max(reuse) else NA_integer_
  todo     <- sort(unique(c(setdiff(years, reuse), check_yr[!is.na(check_yr)],
                            if (need_clim) p$clim_years)))
  message(sprintf("%s: %d of %d years reused; downloading %d year(s)%s", key, length(reuse),
                  length(years), length(todo),
                  if (need_clim) sprintf(", rebuilding the %d-%d climatology", min(p$clim_years),
                                         max(p$clim_years)) else ""))

  grid <- NULL; q1 <- NULL; csum <- ccnt <- NULL; check_field <- NULL
  for (yr in todo) {
    m <- q1_months(p, yr)
    clim_i <- if (need_clim && yr %in% p$clim_years) clim_months(p, yr)$i0 else integer(0)
    s <- ws <- NULL
    for (i in sort(unique(c(m$i0, clim_i)))) {
      g <- ascending(erddap_grid(p$dataset, p$var, sprintf("[%d:1:%d]", i, i), box))
      g <- crop_region(g$v, g$lon, g$lat)
      if (is.null(grid)) {
        grid <- g[c("lon", "lat")]
        q1 <- array(NA_real_, c(length(grid$lon), length(grid$lat), length(years)))
      }
      stopifnot(identical(dim(g$v), dim(q1)[1:2]))
      ok <- !is.na(g$v)
      if (i %in% m$i0) {
        if (is.null(s)) s <- ws <- matrix(0, nrow(g$v), ncol(g$v))
        w <- m$w[m$i0 == i]
        s[ok] <- s[ok] + w * g$v[ok]; ws[ok] <- ws[ok] + w
      }
      if (i %in% clim_i) {
        if (is.null(csum)) csum <- ccnt <- matrix(0, nrow(g$v), ncol(g$v))
        csum[ok] <- csum[ok] + g$v[ok]; ccnt[ok] <- ccnt[ok] + 1
      }
    }
    v <- s / ws; v[ws == 0] <- NA
    if (yr %in% years) q1[, , which(years == yr)] <- v
    if (identical(yr, check_yr)) check_field <- v
    message(sprintf("  %d: %s", yr, paste(sprintf("%s x %.3f", m$ym, m$w), collapse = ", ")))
  }

  if (!is.na(check_yr)) {
    old <- cached$v[, , which(cached$years == check_yr)]
    same <- identical(dim(old), dim(check_field)) &&
      isTRUE(all.equal(cached$lon, grid$lon, tolerance = 1e-6)) &&
      isTRUE(all.equal(cached$lat, grid$lat, tolerance = 1e-6)) &&
      identical(is.na(old), is.na(check_field)) &&
      max(abs(old - check_field), na.rm = TRUE) < 1e-4 * max(1, max(abs(check_field), na.rm = TRUE))
    if (!same) {
      message(sprintf("  %d no longer matches the earlier output (%s changed?): recomputing every year",
                      check_yr, p$dataset))
      return(build(key, p, refresh = TRUE))
    }
    message(sprintf("  %d matches the earlier output", check_yr))
    for (yr in setdiff(reuse, todo)) q1[, , which(years == yr)] <- cached$v[, , which(cached$years == yr)]
  }
  stopifnot(!any(apply(q1, 3, function(x) all(is.na(x)))))

  attrs <- list(title = sprintf("Jan-Mar %s, %d-%d", p$var, min(years), max(years)),
                source_dataset = p$dataset, source = "https://oceanwatch.pifsc.noaa.gov/erddap",
                q1_method = Q1_METHOD, q1_window = paste(p$window, collapse = " to "),
                region = sprintf("%g-%gE, %g-%gN", min(grid$lon), max(grid$lon), min(grid$lat), max(grid$lat)),
                history = paste("Fronts/get_fronts_data.R,", format(Sys.time(), "%Y-%m-%d %H:%M %Z")))
  name <- tolower(paste0(key, "_q1"))
  write_nc(file.path(Dir, sprintf("SAFE_%s_Q1ave_%d.nc", key, rpt_yr)), q1, grid$lon, grid$lat, years,
           name, p$units, attrs)

  for (r in names(p$regrid)) {
    res <- p$regrid[[r]]
    lon_t <- seq(lon_rng[1], lon_rng[2], by = res); lat_t <- seq(lat_rng[1], lat_rng[2], by = res)
    out <- array(NA_real_, c(length(lon_t), length(lat_t), length(years)))
    for (k in seq_along(years)) out[, , k] <- regrid_bilinear(q1[, , k], grid$lon, grid$lat, lon_t, lat_t)
    a <- attrs; a$title <- paste(attrs$title, "on a", res, "deg grid"); a$region <- "180-240E, 5-45N"
    write_nc(file.path(Dir, sprintf("SAFE_%s_Q1ave%s_%d.nc", key, r, rpt_yr)), out, lon_t, lat_t, years,
             paste0(name, "_", r), p$units, a)
  }

  if (need_clim) {
    clim <- csum / ccnt; clim[ccnt == 0] <- NA
    a <- list(title = sprintf("Jan-Mar %s climatology %d-%d (mean of monthly fields; months: %s)", p$var,
                              min(p$clim_years), max(p$clim_years), CLIM_MONTHS),
              source_dataset = p$dataset, source = attrs$source, clim_months = CLIM_MONTHS,
              clim_n_months = sum(vapply(p$clim_years, function(y) nrow(clim_months(p, y)), 1L)),
              history = attrs$history)
    if (is.na(p$clim_res)) {
      a$region <- attrs$region
      write_nc(clim_file, clim, grid$lon, grid$lat, NULL, paste0(name, "_clim"), p$units, a)
    } else {
      lon_t <- seq(lon_rng[1], lon_rng[2], by = p$clim_res); lat_t <- seq(lat_rng[1], lat_rng[2], by = p$clim_res)
      a$region <- "180-240E, 5-45N"
      write_nc(clim_file, regrid_bilinear(clim, grid$lon, grid$lat, lon_t, lat_t), lon_t, lat_t, NULL,
               paste0(name, "_clim"), p$units, a)
    }
    message("  wrote ", basename(clim_file))
  }
  message(sprintf("  wrote SAFE_%s_Q1ave*_%d.nc (%d years, %d-%d)", key, rpt_yr, length(years),
                  min(years), max(years)))
}

for (key in names(products)) build(key, products[[key]], refresh = nzchar(Sys.getenv("ERDDAP_REFRESH")))

# ---- TZCF index from OceanWatch ---------------------------------------------------------
# Chapter 10 takes the TZCF index from OceanWatch's longline indicators page
# (https://oceanwatch.pifsc.noaa.gov/indicators-longline.html). The file is named
# for the year after the data end (data through Dec 2025 = longline-front-2026-...),
# and only the current edition stays online, so a copy already in Fronts/ is kept
# if the download fails.
tzcf_name <- sprintf("longline-front-%d-add-clim.csv", rpt_yr + 1)
tzcf_url  <- paste0("https://oceanwatch.pifsc.noaa.gov/files/", tzcf_name)
tzcf_file <- file.path(Dir, tzcf_name)
tmp <- tempfile(fileext = ".csv")
got <- tryCatch({ utils::download.file(tzcf_url, tmp, quiet = TRUE, mode = "wb"); TRUE },
                error = function(e) FALSE, warning = function(w) FALSE)
if (got) {
  x <- utils::read.csv(tmp)
  stopifnot(all(c("Date", "Lat", "Lat_clim") %in% names(x)))
  d <- as.Date(x$Date, format = "%m/%d/%Y")
  q1 <- unique(as.integer(format(d[format(d, "%Y") == rpt_yr], "%m")))
  if (!all(1:3 %in% q1))
    stop(tzcf_name, " has no January-March ", rpt_yr, " values yet (latest ", format(max(d), "%Y-%m"), ")",
         call. = FALSE)
  file.copy(tmp, tzcf_file, overwrite = TRUE)
  message(sprintf("TZCF index: wrote %s (%s to %s)", tzcf_name, format(min(d), "%Y-%m"), format(max(d), "%Y-%m")))
} else if (file.exists(tzcf_file)) {
  message("TZCF index: could not download ", tzcf_name, "; keeping the copy already in Fronts/")
} else {
  stop("Could not download ", tzcf_url, ". OceanWatch may not have published it yet; check ",
       "https://oceanwatch.pifsc.noaa.gov/indicators-longline.html", call. = FALSE)
}
