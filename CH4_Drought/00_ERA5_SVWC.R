# 00_ERA5_SVWC.R
# ---------------------------------------------------------------------------
# Obtain ERA5-Land volumetric soil water for the FLUXNET-CH4 sites and write a
# site-month table, mirroring 02_Terra_SVWC.R (which pulls TerraClimate `soil`).
#
# Product : ERA5-Land monthly averaged reanalysis, volumetric_soil_water_layer_1
#           (top 0-7 cm), units m^3/m^3 (0-1). This is the genuine ERA5 analog of
#           the TerraClimate SVWC used in the analysis; 05_CompileData.R merges it
#           as SVWC_ERA5 and 23_SoilWaterExploration.R compares the two + in-situ.
# Output  : <project_data_dir>/ERA5_SVWC_FLUXNETSITES.csv
#           columns: SITE_ID, date (YYYY-MM-01), YearMon, SVWC_ERA5
#
# ---------------------------------------------------------------------------
# ONE-TIME SETUP (Copernicus CDS credentials) -- required to run:
#   1. Create a free account at https://cds.climate.copernicus.eu and accept the
#      ERA5-Land licence on the dataset page.
#   2. Copy your Personal Access Token from your CDS profile.
#   3. In R (once): ecmwfr::wf_set_key(key = "<YOUR-CDS-TOKEN>")
#      (ecmwfr >= 2.0; the older two-argument user/key form is not needed on the
#      new CDS-Beta infrastructure.)
# Downloads are queued server-side and can take minutes-to-hours the first time;
# per-site NetCDFs are cached under <project_data_dir>/ERA5_Land_SVWC/ so reruns
# skip anything already fetched. NOT part of run_pipeline.R (an upstream, slow,
# credentialled data-build step, like 00_Download_SMAP_L4.R / 02_Terra_SVWC.R).
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(sf); library(dplyr); library(tidyr)
})
if (!requireNamespace("ecmwfr", quietly = TRUE))
  stop("Package 'ecmwfr' is required. install.packages('ecmwfr').")
if (!requireNamespace("ncdf4", quietly = TRUE))
  stop("Package 'ncdf4' is required. install.packages('ncdf4').")
if (utils::packageVersion("ecmwfr") < "2.0.0")
  warning("ecmwfr ", utils::packageVersion("ecmwfr"), " predates the current Copernicus CDS API; ",
          "install a newer version (>= 2.0.0) with install.packages('ecmwfr') if requests fail.")
message("Using ecmwfr ", utils::packageVersion("ecmwfr"),
        " - ensure a CDS token is set: ecmwfr::wf_set_key(key = '<your-CDS-token>').")

# --- Resolve analysis_dir + config (same robust pattern as 05_CompileData.R) ----
.a <- commandArgs(FALSE); .f <- .a[grepl("^--file=", .a)]
.cand <- if (length(.f)) dirname(normalizePath(sub("^--file=", "", .f[1]), mustWork = FALSE)) else character(0)
.cand <- c(.cand, getwd(), file.path(getwd(), "CH4_Drought"),
           "/Users/sm3466/Library/CloudStorage/Dropbox-YSE/Sparkle Malone/Research/AI-for-Natural-Methane/CH4_Drought")
.hit <- .cand[file.exists(file.path(.cand, "config.R"))]
if (!length(.hit)) stop("Could not find config.R. setwd() to the CH4_Drought folder (or its parent) and rerun.")
analysis_dir <- .hit[1]
source(file.path(analysis_dir, "config.R"))

# --- Settings -------------------------------------------------------------------
project.data.dir <- "/Volumes/MaloneLab/Research/Natural_CH4_CO2/data"  # same as 02
ERA5_VAR   <- "volumetric_soil_water_layer_1"   # top 0-7 cm; m^3/m^3
ERA5_YEARS <- as.character(seq(2000, 2020))      # match TerraClimate window (02)
cache_dir  <- file.path(project.data.dir, "ERA5_Land_SVWC")
out_csv    <- file.path(project.data.dir, "ERA5_SVWC_FLUXNETSITES.csv")
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

# --- Site coordinates -----------------------------------------------------------
# Site universe = FLUXNET-CH4 CC-BY sites (as in 05_CompileData.R). If the canonical
# analysis table already exists, restrict to those 43 sites; otherwise pull the
# full CC-BY set (the 43 are a subset, so nothing is lost).
load(file.path(project.data.dir, "Fluxnet_Data.RDATA"))   # ch4.sites.shp
sites_sf <- ch4.sites.shp %>% filter(FLUXNET.CH4 == "CC-BY-4.0")
canon <- file.path(analysis_dir, "data", "DroughtAnalysis.RDATA")
if (file.exists(canon)) {
  e <- new.env(); load(canon, envir = e)
  keep <- unique(as.character(e$fluxes.drought_normalized$SITE_ID))
  sites_sf <- sites_sf %>% filter(SITE_ID %in% keep)
  message(sprintf("Restricting to %d canonical analysis sites.", length(keep)))
}
sites_sf <- sf::st_transform(sites_sf, 4326)
xy <- sf::st_coordinates(sites_sf)
coords <- data.frame(SITE_ID = as.character(sites_sf$SITE_ID),
                     lon = xy[, 1], lat = xy[, 2]) %>%
  filter(is.finite(lon), is.finite(lat)) %>% distinct(SITE_ID, .keep_all = TRUE)
message(sprintf("Fetching ERA5-Land %s for %d sites, %s-%s.",
                ERA5_VAR, nrow(coords), ERA5_YEARS[1], tail(ERA5_YEARS, 1)))

# --- Per-site request + extraction ---------------------------------------------
# One small area box per site keeps each CDS request tiny; the site pixel is taken
# by nearest-cell extraction. Cached NetCDFs are reused on rerun.
fetch_site <- function(site, lon, lat) {
  target <- sprintf("ERA5Land_swvl1_%s.nc", site)
  ncfile <- file.path(cache_dir, target)
  if (!file.exists(ncfile)) {
    d <- 0.1  # ERA5-Land grid ~0.1 deg; a small box guarantees >=1 land cell
    request <- list(
      dataset_short_name = "reanalysis-era5-land-monthly-means",
      product_type       = "monthly_averaged_reanalysis",
      variable           = ERA5_VAR,
      year               = ERA5_YEARS,
      month              = sprintf("%02d", 1:12),
      time               = "00:00",
      area               = c(lat + d, lon - d, lat - d, lon + d),  # N, W, S, E
      data_format        = "netcdf",       # new CDS API key (older ecmwfr: format=)
      download_format    = "unarchived",
      target             = target
    )
    ecmwfr::wf_request(request, transfer = TRUE, path = cache_dir,
                       verbose = FALSE)
  }
  # Read the point series straight from the NetCDF, so the values and their
  # timestamps come from the same source (terra's per-layer time metadata can
  # disagree with the layer count for CDS files, which caused the row-length error).
  nc <- ncdf4::nc_open(ncfile); on.exit(ncdf4::nc_close(nc), add = TRUE)
  dn <- names(nc$dim)
  lon_d <- intersect(c("longitude", "lon", "x"), dn)[1]
  lat_d <- intersect(c("latitude", "lat", "y"), dn)[1]
  tim_d <- intersect(c("valid_time", "time", "forecast_reference_time"), dn)[1]
  lons <- as.numeric(ncdf4::ncvar_get(nc, lon_d))
  lats <- as.numeric(ncdf4::ncvar_get(nc, lat_d))
  tt   <- as.numeric(ncdf4::ncvar_get(nc, tim_d))
  tunit <- ncdf4::ncatt_get(nc, tim_d, "units")$value
  vn <- intersect(c("swvl1", ERA5_VAR, "volumetric_soil_water_layer_1"), names(nc$var))
  if (!length(vn)) vn <- names(nc$var)[which.max(vapply(nc$var, function(v) length(v$dim), integer(1)))]
  arr <- ncdf4::ncvar_get(nc, vn[1])                     # NA fill applied automatically
  dm <- dim(arr)
  # Collapse the small spatial box (a few cells) to a mean per timestep. The time
  # dimension is the one whose length equals the number of timestamps.
  if (is.null(dm)) {
    vals <- as.numeric(arr)
  } else {
    tdim <- which(dm == length(tt))[1]
    vals <- if (is.na(tdim)) as.numeric(arr) else apply(arr, tdim, mean, na.rm = TRUE)
  }
  # Parse the CF time axis ("<step> since <origin>"); ERA5 files use hours-since-1900
  # (older) or seconds-since-1970 (new CDS).
  step   <- tolower(trimws(sub("\\s+since.*", "", tunit)))
  origin <- as.POSIXct(trimws(sub(".*since\\s*", "", tunit)), tz = "UTC",
                       tryFormats = c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d"))
  mult <- switch(step, seconds = 1, second = 1, secs = 1, sec = 1,
                 hours = 3600, hour = 3600, hrs = 3600,
                 days = 86400, day = 86400, 1)
  dates <- as.Date(origin + tt * mult)
  data.frame(SITE_ID = site, date = dates, SVWC_ERA5 = as.numeric(vals))
}

err_log <- new.env()
era5 <- lapply(seq_len(nrow(coords)), function(i) {
  s <- coords$SITE_ID[i]
  out <- tryCatch(fetch_site(s, coords$lon[i], coords$lat[i]),
                  error = function(err) {
                    message("  ", s, ": FAILED - ", conditionMessage(err))
                    assign(s, conditionMessage(err), envir = err_log); NULL })
  if (!is.null(out)) message(sprintf("  %-8s %d months", s, nrow(out)))
  out
})
era5 <- bind_rows(Filter(Negate(is.null), era5))
if (!nrow(era5)) {
  first_err <- if (length(ls(err_log))) get(ls(err_log)[1], envir = err_log) else "no site returned data"
  stop("ERA5 retrieval failed for every site, so nothing was written.\n",
       "  First error: ", first_err, "\n",
       "  Common causes: (1) CDS token not set - run ecmwfr::wf_set_key(key = '<your-CDS-token>');\n",
       "  (2) ERA5-Land licence not accepted on the dataset page at cds.climate.copernicus.eu;\n",
       "  (3) ecmwfr older than 2.0.0 cannot use the current CDS - check packageVersion('ecmwfr');\n",
       "  (4) no network access from this machine. See the per-site messages above for the exact cause.")
}
era5 <- era5 %>%
  filter(!is.na(SVWC_ERA5)) %>%
  mutate(YearMon = format(date, "%Y-%m")) %>%
  select(SITE_ID, date, YearMon, SVWC_ERA5) %>%
  arrange(SITE_ID, date)

write.csv(era5, out_csv, row.names = FALSE)
message(sprintf("Wrote %s  (%d site-months, %d sites).",
                out_csv, nrow(era5), length(unique(era5$SITE_ID))))
