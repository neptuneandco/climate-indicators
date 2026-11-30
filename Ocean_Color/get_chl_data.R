# Replaces CHLaccess.jnl (PyFerret) and the Chl part of
# Indicator_Dashboard/PreProcessing/map_data_for_dashboard.R with R.
#
#   Rscript Ocean_Color/get_chl_data.R     # usually run by run_all.R
#   RPT_YR=2025 Rscript Ocean_Color/get_chl_data.R
#   ERDDAP_REFRESH=1 ...                   # ignore the monthly cache
#
# Nothing in this script changes from year to year. The report year comes from
# R/report_year.R (RPT_YR, else report_year.txt, else the latest complete year of
# the monthly dataset); months are found on the dataset's time axis.
#
# Part 1: for each month Jan 1998 - Dec <rpt_yr> of esa-cci-chla-monthly-v6-0
#   (OceanWatch ERDDAP), takes the area mean over the study region (15-45N,
#   180-120W) the way Ferret's @ave does (R/erddap.R), and writes the chl_ts_*.dat
#   files that 09-Ocean-Color.qmd reads (8 header lines, then
#   "DD-MON-YYYY HH:MM,value").
#   The dataset is reprocessed from time to time; the cache is spot-checked against
#   the server on every run and re-pulled if it has changed.
# Part 2: writes chl_climo.nc and chl_yr<rpt_yr>.nc (0.25 deg) and
#   chl_climo_dashboard.nc and chl_yr<rpt_yr>_dashboard.nc (0.5 deg), bilinearly
#   interpolated from the 1/24 deg source like Ferret's default regridding. The
#   report-year grid is the mean of that year's 12 monthly grids (OceanWatch's
#   pre-made <year>-clim grid is used when it exists and matches).
# Part 3: writes Chl_map_data_<rpt_yr>.csv (annual map + anomaly).
# Output is written to the folder containing this script.

library(ncdf4)
library(dplyr)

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

dataset      <- "esa-cci-chla-monthly-v6-0"
clim_dataset <- "esa-cci-chla-1998-2009-clim-v6-0"   # fixed baseline, 1998-2009
var          <- "chlor_a"
first_yr     <- 1998
lat_rng      <- c(15, 45)
lon_rng      <- c(180, 240)                           # 180E to 120W, in degrees east
rpt_yr       <- report_year(root, auto = function() latest_complete_year(dataset))
message("Chlorophyll-a, report year ", rpt_yr)

# ---- Part 1: regional time series -------------------------------------------
ts <- monthly_series(dataset, var, first_yr:rpt_yr, lon_rng, lat_rng,
                     cache_file = file.path(Dir, ".chl_monthly_cache.rds"))
n_files <- write_ts_chunks(ts, Dir, "chl_ts", function(n) c(
  sprintf("VARIABLE : chlorophyll-a (mg m-3), from %s", dataset),
  "FILENAME : written by get_chl_data.R",
  "SUBSET   : area mean as Ferret @ave: cos(lat) weighted, boundary cells by the part inside",
  sprintf("LATITUDE : %gN to %gN", lat_rng[1], lat_rng[2]),
  sprintf("LONGITUDE: %gE to %gE", lon_rng[1], lon_rng[2]),
  sprintf("TIME     : %d points", n),
  "FORMAT   : comma-separated; first column is date, second is value",
  "---"))
message("Wrote ", n_files, " chl_ts_*.dat files (", nrow(ts), " months, ", first_yr, "-", rpt_yr, ") to ", Dir)

# ---- Part 2: climatology and report-year grids ------------------------------
# Target axes: 120E-260E, 0-55N at 0.25 / 0.5 deg. Source cell centers are at
# k/24 + 1/48 deg, so targets fall midway between source cells and the Ferret
# default (linear interpolation) is the mean of the 4 surrounding cells; it is
# missing if any of the 4 is missing.
src_box <- "[(-0.1):1:(55.1)][(119.9):1:(260.1)]"
ascending <- function(g) {                       # make latitude ascending
  o <- order(g$lat)
  list(v = g$v[, o], lon = g$lon, lat = g$lat[o])
}

interp_axis <- function(src, tgt) {
  i <- findInterval(tgt, src)
  stopifnot(all(i >= 1 & i < length(src)))
  f <- (tgt - src[i]) / (src[i + 1] - src[i])
  list(i = i, f = f)
}

regrid <- function(s, res) {
  lon_t <- seq(120, 260, by = res); lat_t <- seq(0, 55, by = res)
  ix <- interp_axis(s$lon, lon_t); iy <- interp_axis(s$lat, lat_t)
  # interpolate along longitude, then latitude
  a <- (1 - ix$f) * s$v[ix$i, , drop = FALSE] + ix$f * s$v[ix$i + 1, , drop = FALSE]
  b <- t((1 - iy$f) * t(a)[iy$i, , drop = FALSE] + iy$f * t(a)[iy$i + 1, , drop = FALSE])
  list(v = b, lon = lon_t, lat = lat_t)
}

write_grid <- function(g, file, varname) {
  xd <- ncdim_def("longitude", "degrees_east", g$lon)
  yd <- ncdim_def("latitude", "degrees_north", g$lat)
  vd <- ncvar_def(varname, "mg m-3", list(xd, yd), missval = 1e35, prec = "double")
  nc <- nc_create(file, vd)
  # ncvar_put() overwrites NA with the missing value in place, so pass a copy
  ncvar_put(nc, vd, g$v + 0)
  nc_close(nc)
}

src_climo <- ascending(erddap_grid(clim_dataset, var, "[0:1:0]", src_box))
# OceanWatch has named these both ways ("-clim_v6-0" and "-clim-v6-0")
src_yr    <- ascending(annual_grid(dataset, var, rpt_yr, src_box,
                                   shortcut = sprintf(c("esa-cci-chla-%d-clim_v6-0",
                                                        "esa-cci-chla-%d-clim-v6-0"), rpt_yr)))
grid_files <- list(
  `0.25` = list(res = 0.25, climo = "chl_climo.nc",
                yr = sprintf("chl_yr%d.nc", rpt_yr)),
  `0.5`  = list(res = 0.5, climo = "chl_climo_dashboard.nc",
                yr = sprintf("chl_yr%d_dashboard.nc", rpt_yr))
)
grids <- lapply(grid_files, function(gf) {
  g <- list(climo = regrid(src_climo, gf$res), yr = regrid(src_yr, gf$res))
  write_grid(g$climo, file.path(Dir, gf$climo), "CHL_CLIMO")
  write_grid(g$yr,    file.path(Dir, gf$yr),    sprintf("CHL_%d", rpt_yr))
  g
})
message("Wrote climatology and report-year .nc files to ", Dir)

# ---- Part 3: map data (0.5 degree) ------------------------------------------
# Mirrors prep_map_data() in map_data_for_dashboard.R for the Chl layer.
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

g <- grids[["0.5"]]
map_data <- bind_rows(
  prep_points(to_points(g$yr$v, g$yr$lon, g$yr$lat), "Chl", anomaly = FALSE),
  prep_points(to_points(g$yr$v - g$climo$v, g$yr$lon, g$yr$lat), "Chl", anomaly = TRUE)
)
write.csv(map_data, file.path(Dir, sprintf("Chl_map_data_%d.csv", rpt_yr)))
message("Wrote Chl_map_data_", rpt_yr, ".csv to ", Dir)
