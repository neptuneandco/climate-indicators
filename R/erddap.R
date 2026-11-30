# erddap.R - shared helpers for the OceanWatch ERDDAP pulls (get_sst_data.R,
# get_chl_data.R, get_medphyto_ts.R, get_bigeye_forecast_data.R).
#
# Three rules, each from a check against the live server (2026-11-25):
#
# 1. Months are chosen from the dataset's own time axis - never by index
#    arithmetic (which ties a script to one year) and never by date. ERDDAP snaps a
#    date to the NEAREST time stamp, and the datasets stamp months differently
#    (Coral Reef Watch SST at month end, ESA CCI chlorophyll and MD50 on the 1st),
#    so "Jan 1 - Dec 31" returned 13 months from two datasets and an error from the
#    third.
# 2. A report year must be complete: an annual mean of part of a year is biased by
#    the seasonal cycle (Jan-Sep 2025 chlorophyll was 4.4% below the full year).
# 3. OceanWatch's "<year>-clim" grids are exactly the plain mean of that year's 12
#    monthly grids, but they are not published for every year (none for 2023 or
#    2024). annual_grid() uses one only after checking it against the monthly data,
#    and otherwise computes the mean itself.

suppressPackageStartupMessages(library(ncdf4))

ERDDAP_GRIDDAP <- "https://oceanwatch.pifsc.noaa.gov/erddap/griddap/"
ERDDAP_IDS     <- "https://oceanwatch.pifsc.noaa.gov/erddap/tabledap/allDatasets.csv?datasetID"

# Some requests (a year of 0.05 degree grids) take two minutes; R's default is 60 s.
options(timeout = max(900, getOption("timeout")))

.erddap <- new.env()

# Download a URL to a temporary file, retrying with a growing pause.
erddap_fetch <- function(url, tries = 4, ext = ".nc") {
  f <- tempfile(fileext = ext)
  for (k in seq_len(tries)) {
    ok <- tryCatch({
      utils::download.file(utils::URLencode(url), f, quiet = TRUE, mode = "wb")
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) return(f)
    Sys.sleep(5 * k)
  }
  stop("Download failed after ", tries, " tries: ", url, call. = FALSE)
}

# Every dataset ID on the server (cached for the session).
erddap_dataset_ids <- function() {
  if (is.null(.erddap$ids)) {
    f <- erddap_fetch(ERDDAP_IDS, ext = ".csv")
    on.exit(unlink(f))
    .erddap$ids <- utils::read.csv(f, skip = 2, header = FALSE, stringsAsFactors = FALSE)[[1]]
  }
  .erddap$ids
}

# The newest year-versioned dataset, e.g. "md50_exp_" -> "md50_exp_2025". MD50 is
# re-issued under a new ID each year, so the version is found, not written in.
newest_versioned <- function(prefix) {
  ids <- erddap_dataset_ids()
  m <- regmatches(ids, regexec(paste0("^", prefix, "(\\d{4})$"), ids))
  yrs <- vapply(m, function(x) if (length(x) == 2) as.integer(x[2]) else NA_integer_, 1L)
  if (all(is.na(yrs))) stop("No dataset named ", prefix, "<year> on OceanWatch", call. = FALSE)
  paste0(prefix, max(yrs, na.rm = TRUE))
}

# The dataset's time axis (cached for the session).
erddap_times <- function(dataset) {
  key <- paste0("t:", dataset)
  if (is.null(.erddap[[key]])) {
    f <- erddap_fetch(paste0(ERDDAP_GRIDDAP, dataset, ".csv?time"), ext = ".csv")
    on.exit(unlink(f))
    x <- utils::read.csv(f, skip = 2, header = FALSE, stringsAsFactors = FALSE)[[1]]
    .erddap[[key]] <- as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  }
  .erddap[[key]]
}

# The time steps falling in `years`, as 0-based indices; stops unless every year
# has exactly 12 distinct months.
erddap_months <- function(dataset, years) {
  t <- erddap_times(dataset)
  y <- as.integer(format(t, "%Y"))
  sel <- which(y %in% years)
  ym <- format(t[sel], "%Y-%m")
  n <- table(factor(y[sel], levels = years))
  if (any(n != 12) || anyDuplicated(ym)) {
    bad <- names(n)[n != 12]
    stop(sprintf("%s does not have 12 months for %s (found %s). Latest month on the server: %s.",
                 dataset, paste(bad, collapse = ", "), paste(n[n != 12], collapse = ", "),
                 format(max(t), "%Y-%m")), call. = FALSE)
  }
  data.frame(i0 = sel - 1L, time = as.numeric(t[sel]), ym = ym, stringsAsFactors = FALSE)
}

# The most recent calendar year with all 12 months on the server.
latest_complete_year <- function(dataset) {
  n <- table(format(erddap_times(dataset), "%Y"))
  full <- as.integer(names(n)[n == 12])
  if (!length(full)) stop(dataset, " has no complete year", call. = FALSE)
  max(full)
}

# One grid. `time_sel` is "[i:1:i]", "[0:1:0]", or "" for a dataset without a time
# axis; `spatial` is the latitude/longitude constraint, e.g. "[(15):1:(45)][(180):1:(240)]".
# Returns v (longitude x latitude, NaN as NA), lon, lat, in the server's order.
erddap_grid <- function(dataset, var, time_sel, spatial) {
  f <- erddap_fetch(sprintf("%s%s.nc?%s%s%s", ERDDAP_GRIDDAP, dataset, var, time_sel, spatial))
  on.exit(unlink(f))
  nc <- nc_open(f)
  on.exit(nc_close(nc), add = TRUE, after = FALSE)
  lon <- as.numeric(ncvar_get(nc, "longitude"))
  lat <- as.numeric(ncvar_get(nc, "latitude"))
  v <- matrix(ncvar_get(nc, var), length(lon), length(lat))
  v[is.nan(v)] <- NA
  list(v = v, lon = lon, lat = lat)
}

# Length of each grid cell that lies inside [lo, hi]. Cell bounds are the midpoints
# between grid points (Ferret's default), so a cell cut by the boundary counts in part.
cell_overlap <- function(x, lo, hi) {
  n <- length(x)
  mid <- (x[-1] + x[-n]) / 2
  a <- c(x[1] - (x[2] - x[1]) / 2, mid)
  b <- c(mid, x[n] + (x[n] - x[n - 1]) / 2)
  pmax(0, pmin(hi, pmax(a, b)) - pmax(lo, pmin(a, b)))
}

# Area mean over a region, as Ferret's `x=180:120W@ave, y=15:45N@ave`: one average
# over x and y together, each cell weighted by cos(latitude) times the part of the
# cell inside the region; missing cells are left out. The grid must reach a little
# past the region (see region_box()) so the boundary cells are there to be cut.
# Reproduces the PyFerret values in Indicator_Dashboard/Data/Dashboard_Data_2025.csv
# (checked 2026-11-27; taking whole cells whose centres are in the region, or
# averaging each row first, does not).
regional_mean <- function(g, lon_rng, lat_rng) {
  w <- outer(cell_overlap(g$lon, lon_rng[1], lon_rng[2]),
             cell_overlap(g$lat, lat_rng[1], lat_rng[2]) * cos(g$lat * pi / 180))
  ok <- !is.na(g$v) & w > 0
  sum(g$v[ok] * w[ok]) / sum(w[ok])
}

# ERDDAP constraint for a region plus a margin. Asking for exactly the region is not
# safe: ERDDAP snaps each end to the nearest grid point, and when the boundary falls
# on a cell edge it can return an extra row or column outside the region.
region_box <- function(lon_rng, lat_rng, pad = 0.1) {
  sprintf("[(%g):1:(%g)][(%g):1:(%g)]", lat_rng[1] - pad, lat_rng[2] + pad, lon_rng[1] - pad, lon_rng[2] + pad)
}

# Mean of the 12 monthly grids of `year` (per cell, over the months with data).
# `shortcut` lists OceanWatch's pre-made "<year>-clim" IDs to try first; one is
# used only if it matches the monthly mean at a coarse stride, so the result is the
# same either way - the shortcut just saves downloading 12 full-resolution grids.
annual_grid <- function(dataset, var, year, spatial, shortcut = character(),
                        shortcut_time = "[0:1:0]", check_stride = 20) {
  m <- erddap_months(dataset, year)
  mean_of_months <- function(sp) {
    s <- n <- NULL
    for (i in m$i0) {
      g <- erddap_grid(dataset, var, sprintf("[%d:1:%d]", i, i), sp)
      if (is.null(s)) { s <- n <- matrix(0, nrow(g$v), ncol(g$v)); lon <- g$lon; lat <- g$lat }
      ok <- !is.na(g$v)
      s[ok] <- s[ok] + g$v[ok]
      n[ok] <- n[ok] + 1
    }
    v <- s / n
    v[n == 0] <- NA
    list(v = v, lon = lon, lat = lat)
  }
  coarse <- gsub("\\):[0-9]+:\\(", paste0("):", check_stride, ":("), spatial)
  for (id in intersect(shortcut, erddap_dataset_ids())) {
    pre <- erddap_grid(id, var, shortcut_time, coarse)
    chk <- mean_of_months(coarse)
    both <- !is.na(pre$v) & !is.na(chk$v)
    same <- identical(dim(pre$v), dim(chk$v)) && any(both) &&
      max(abs(pre$v[both] - chk$v[both])) < 1e-4 &&
      mean(xor(is.na(pre$v), is.na(chk$v))) < 0.01
    if (same) {
      message(sprintf("  %d grid: %s (checked against the 12 monthly grids)", year, id))
      g <- erddap_grid(id, var, shortcut_time, spatial)
      g$source <- id
      return(g)
    }
    message(sprintf("  %s does not match the mean of the %d monthly grids; not using it", id, year))
  }
  message(sprintf("  %d grid: computing the mean of the 12 monthly grids of %s", year, dataset))
  g <- mean_of_months(spatial)
  g$source <- sprintf("mean of the 12 monthly grids of %d from %s", year, dataset)
  g
}

# Regional monthly means for `years`, cached per dataset and month.
#
# The cache is keyed by (dataset, YYYY-MM), so it carries over between report
# years and a re-issued dataset (a new ID) is pulled fresh. A few cached months are
# re-fetched on each run; if the server's values have changed (a dataset reprocessed
# in place), every month of that dataset is pulled again. refresh = TRUE, or the
# environment variable ERDDAP_REFRESH=1, ignores the cache. Cached values also
# carry the averaging rule and region they were made with; values made any other
# way are not used.
monthly_series <- function(dataset, var, years, lon_rng, lat_rng, cache_file,
                           refresh = nzchar(Sys.getenv("ERDDAP_REFRESH")), spot_check = 3) {
  m <- erddap_months(dataset, years)
  spatial <- region_box(lon_rng, lat_rng)
  method <- sprintf("ferret-ave %g:%gE %g:%gN", lon_rng[1], lon_rng[2], lat_rng[1], lat_rng[2])
  cache <- if (refresh) empty_cache() else read_month_cache(cache_file, dataset)
  if (any(cache$method != method)) {
    message(sprintf("  %d cached months were made with an earlier averaging rule; pulling them again",
                    sum(cache$dataset == dataset & cache$method != method)))
    cache <- cache[cache$method == method, ]
  }
  have <- cache[cache$dataset == dataset & cache$ym %in% m$ym, ]
  if (nrow(have) && spot_check > 0) {
    probe <- have$ym[unique(round(seq(1, nrow(have), length.out = min(spot_check, nrow(have)))))]
    for (ym in probe) {
      i <- m$i0[m$ym == ym]
      live <- regional_mean(erddap_grid(dataset, var, sprintf("[%d:1:%d]", i, i), spatial), lon_rng, lat_rng)
      old <- have$value[have$ym == ym]
      if (abs(live - old) > 1e-9 * max(1, abs(old))) {
        message(sprintf("  cached %s %s = %.6f but the server now gives %.6f: %s has changed, so every month is pulled again",
                        dataset, ym, old, live, dataset))
        cache <- cache[cache$dataset != dataset, ]
        have <- have[0, ]
        break
      }
    }
    message(sprintf("  %s: %d cached months, spot-checked %d against the server", dataset, nrow(have),
                    if (nrow(have)) length(probe) else 0))
  }
  todo <- m[!(m$ym %in% have$ym), ]
  for (k in seq_len(nrow(todo))) {
    i <- todo$i0[k]
    g <- erddap_grid(dataset, var, sprintf("[%d:1:%d]", i, i), spatial)
    cache <- rbind(cache, data.frame(dataset = dataset, ym = todo$ym[k], time = todo$time[k],
                                     value = regional_mean(g, lon_rng, lat_rng), method = method,
                                     stringsAsFactors = FALSE))
    if (k %% 12 == 0 || k == nrow(todo)) saveRDS(cache, cache_file)
    message(sprintf("  %s %s (%d of %d new months)", dataset, todo$ym[k], k, nrow(todo)))
  }
  if (!nrow(todo)) saveRDS(cache, cache_file)
  out <- merge(m[, c("ym", "time")], cache[cache$dataset == dataset, c("ym", "value")], by = "ym")
  out <- out[order(out$time), ]
  stopifnot(nrow(out) == nrow(m), !anyDuplicated(out$ym))
  rownames(out) <- NULL
  out
}

empty_cache <- function() {
  data.frame(dataset = character(), ym = character(), time = numeric(), value = numeric(),
             method = character(), stringsAsFactors = FALSE)
}

# Reads the cache. Caches written before the averaging rule was recorded get
# method "" (so monthly_series() pulls those months again).
read_month_cache <- function(file, dataset) {
  if (!file.exists(file)) return(empty_cache())
  x <- readRDS(file)
  if (!is.data.frame(x)) return(empty_cache())
  if (!"method" %in% names(x)) x$method <- rep("", nrow(x))
  x
}

# Writes a monthly series as <prefix>_<yy><yy>.dat files of `block` years each (the
# chapters read every <prefix>_*.dat file, so the split does not matter to them).
# Old files are removed first so no month is ever read twice.
write_ts_chunks <- function(ts, dir, prefix, header, block = 5) {
  unlink(list.files(dir, pattern = paste0("^", prefix, "_.*\\.dat$"), full.names = TRUE))
  t <- as.POSIXct(ts$time, origin = "1970-01-01", tz = "UTC")
  yr <- as.integer(format(t, "%Y"))
  date <- sprintf("%02d-%s-%d %s", as.integer(format(t, "%d")),
                  toupper(month.abb[as.integer(format(t, "%m"))]), yr, format(t, "%H:%M"))
  starts <- seq(min(yr), max(yr), by = block)
  for (s in starts) {
    e <- min(s + block - 1, max(yr))
    rows <- which(yr >= s & yr <= e)
    writeLines(c(header(length(rows)), sprintf("%s,%.6f", date[rows], ts$value[rows])),
               file.path(dir, sprintf("%s_%02d%02d.dat", prefix, s %% 100, e %% 100)))
  }
  invisible(length(starts))
}
