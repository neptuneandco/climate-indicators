# Replaces MedPhytoSize_access.jnl (PyFerret) and the MD50 part of
# Indicator_Dashboard/PreProcessing/map_data_for_dashboard.R with R.
#
#   Rscript Median_Phytoplankton_Size/get_medphyto_ts.R   # usually run by run_all.R
#   RPT_YR=2025 Rscript Median_Phytoplankton_Size/get_medphyto_ts.R
#   ERDDAP_REFRESH=1 ...                                  # ignore the monthly cache
#
# Nothing in this script changes from year to year. MD50 is re-issued under a new
# dataset ID each year (md50_exp_2025, ...); the newest one on the server is used.
# The report year comes from R/report_year.R (RPT_YR, else report_year.txt, else
# the latest complete year of that dataset); months are found on its time axis.
# A new dataset ID means new values, so its months are pulled fresh (the cache is
# keyed by dataset and month).
#
# Part 1: for each month Jan 1998 - Dec <rpt_yr>, takes the area mean
#   over the study region (15-45N, 180-120W) as Ferret's @ave does and writes the
#   medphyto_ts_*.dat files that 11-Median-Phytoplankton-Size.qmd reads (8 header
#   lines, then "DD-MON-YYYY HH:MM,value" rows).
# Part 2: writes medphyto_climo.nc and medphyto_yr<rpt_yr>.nc (0.25 deg), and
#   medphyto_climo_dashboard.nc and medphyto_yr<rpt_yr>_dashboard.nc (0.5 deg). The
#   report-year grid is the mean of that year's 12 monthly grids (OceanWatch's
#   pre-made <year>-clim grid is used when it exists and matches).
# Part 3: writes Median_Phyto_map_data_<rpt_yr>.csv (annual map + anomaly).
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

dataset      <- newest_versioned("md50_exp_")
clim_dataset <- "md50_exp-1998-2009-clim"   # fixed baseline, 1998-2009
var          <- "MD50"
first_yr     <- 1998
lat_rng      <- c(15, 45)
lon_rng      <- c(180, 240)                 # 180E to 120W, in degrees east
rpt_yr       <- report_year(root, auto = function() latest_complete_year(dataset))
message("Median phytoplankton size, report year ", rpt_yr, ", from ", dataset)

# ---- Part 1: regional time series -------------------------------------------
ts <- monthly_series(dataset, var, first_yr:rpt_yr, lon_rng, lat_rng,
                     cache_file = file.path(Dir, ".medphyto_monthly_cache.rds"))
n_files <- write_ts_chunks(ts, Dir, "medphyto_ts", function(n) c(
  sprintf("VARIABLE : median phytoplankton size, ESD (um), from %s", dataset),
  "FILENAME : written by get_medphyto_ts.R",
  "SUBSET   : area mean as Ferret @ave: cos(lat) weighted, boundary cells by the part inside",
  sprintf("LATITUDE : %gN to %gN", lat_rng[1], lat_rng[2]),
  sprintf("LONGITUDE: %gE to %gE", lon_rng[1], lon_rng[2]),
  sprintf("TIME     : %d points", n),
  "FORMAT   : comma-separated; first column is date, second is value",
  "---"))
message("Wrote ", n_files, " medphyto_ts_*.dat files (", nrow(ts), " months, ", first_yr, "-", rpt_yr, ") to ", Dir)

# ---- Part 2: climatology and report-year grids ------------------------------
# The .jnl regrids onto 0.25 and 0.5 degree axes (120E-100W, 0-55N). Those axes
# coincide with cells of the 0.05 degree source grid, so Ferret's default linear
# regridding reduces to taking every 5th (0.25) or 10th (0.5) cell.
box <- function(stride) sprintf("[(0):%d:(55)][(120):%d:(260)]", stride, stride)

write_grid <- function(g, file, varname) {
  xd <- ncdim_def("longitude", "degrees_east", g$lon)
  yd <- ncdim_def("latitude", "degrees_north", g$lat)
  vd <- ncvar_def(varname, "um", list(xd, yd), missval = 1e35, prec = "double")
  nc <- nc_create(file, vd)
  # ncvar_put() overwrites NA with the missing value in place, so pass a copy
  ncvar_put(nc, vd, g$v + 0)
  nc_close(nc)
}

grid_files <- list(
  `0.25` = list(stride = 5,  climo = "medphyto_climo.nc",
                yr = sprintf("medphyto_yr%d.nc", rpt_yr)),
  `0.5`  = list(stride = 10, climo = "medphyto_climo_dashboard.nc",
                yr = sprintf("medphyto_yr%d_dashboard.nc", rpt_yr))
)
grids <- lapply(grid_files, function(gf) {
  g <- list(climo = erddap_grid(clim_dataset, var, "", box(gf$stride)),
            yr    = annual_grid(dataset, var, rpt_yr, box(gf$stride),
                                shortcut = sprintf("md50_exp-%d-clim", rpt_yr), shortcut_time = ""))
  write_grid(g$climo, file.path(Dir, gf$climo), "MEDPHYTO_CLIMO")
  write_grid(g$yr,    file.path(Dir, gf$yr),    "MEDPHYTO_YR")
  g
})
message("Wrote climatology and report-year .nc files to ", Dir)

# ---- Part 3: map data (0.5 degree) ------------------------------------------
# Mirrors prep_map_data() in map_data_for_dashboard.R for the MD50 layer.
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
    d <- d |>
      mutate(layer_disp = layer,
             labels = paste0(signif(x, 3), ", ", signif(y, 3),
                             "<br>", id, " Anomaly: ", signif(layer, 3)),
             ID = paste0(id, "_anom"))
  } else {
    d <- d |>
      mutate(labels = paste0(signif(x, 3), ", ", signif(y, 3),
                             "<br>", id, ": ", signif(layer, 3)),
             ID = id)
  }
  d
}

g <- grids[["0.5"]]
map_data <- bind_rows(
  prep_points(to_points(g$yr$v, g$yr$lon, g$yr$lat), "MD50", anomaly = FALSE),
  prep_points(to_points(g$yr$v - g$climo$v, g$yr$lon, g$yr$lat), "MD50", anomaly = TRUE)
)
write.csv(map_data, file.path(Dir, sprintf("Median_Phyto_map_data_%d.csv", rpt_yr)))
message("Wrote Median_Phyto_map_data_", rpt_yr, ".csv to ", Dir)
