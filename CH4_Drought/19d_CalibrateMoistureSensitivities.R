# 19d_CalibrateMoistureSensitivities.R
# ---------------------------------------------------------------------------
# CALIBRATE the moisture sensitivities alpha (MOISTURE_DRY_SENS) and beta
# (MOISTURE_WET_SENS) from OBSERVATIONS instead of prescribing them, using the
# same weighted-LS + year-block-bootstrap machinery as 19b.
#
# IDEA
# ----
# 17/18/19/19c shift the SPEI moisture tails with global warming at prescribed
# rates: p_dry grows as Phi(-1 + alpha*dG)/Phi(-1) and p_wet as
# [1-Phi(1 - beta*dG)]/[1-Phi(1)], with dG = GWL - GWL_BASELINE. Both alpha and
# beta are "SPEI units of tail shift per deg C of global warming". This script
# estimates them as the slope of site-month standardized SPEI on the global-
# warming level over the observational record:
#
#     SPEI_ij ~ a + b * dG(year_j)                                  (per band-half)
#
# fit SEPARATELY on the dry half (SPEI < 0) and the wet half (SPEI >= 0), exactly
# as 19b fits the dry/wet halves of the area response. The slopes map to:
#     alpha = max(-b_dry, 0)     (dry tail deepens as warming rises)
#     beta  = max( b_wet, 0)     (wet tail intensifies as warming rises)
# The pooled slope b_all is the plain "dSPEI/dGWL" and is reported as the headline
# identifiability diagnostic.
#
# GWL OVER THE RECORD
# -------------------
# The SSP GWL table (data/ssp_global_warming_levels.csv) starts in 2020, so there
# is no annual GWL for the 2006-2019 record. We construct one as a linear warming
# about the observational baseline:  GWL(year) = GWL_BASELINE + rate*(year - ybar),
# so dG(year) = rate*(year - ybar). Only the RATE matters for the slope; it is
# OBS_WARMING_RATE (deg C/yr, ~0.2 C/decade over the record; AR6/observations),
# exposed as a get0() fallback so config.R needs no edit. Because GWL here is a
# linear function of year, this is identical to regressing SPEI on year and
# dividing by the warming rate -- the estimate is a secular (trend) sensitivity,
# not an ENSO-covariance one.
#
# CAVEAT (read the diagnostic the script prints)
# ----------------------------------------------
# SPEI1 is read from ECMWF's global drought-index product (standardized to a long
# external climatology, script 04), so it CAN carry a trend over the record -- the
# fit is well-posed in principle. In practice the 2006-2019 record spans only
# ~0.25 C of global warming, so the lever is short: if the printed r2 ~ 0 and the
# bootstrap CI spans 0, the record does NOT constrain alpha/beta and the prescribed
# config values should be retained (or calibrated from CMIP6, which spans several
# C). This script writes the estimate regardless; it does not overwrite config.
#
# Writes:
#   data/moisture_sensitivities.csv                         alpha,beta (+se,ci),diagnostics
#   outputs/moisture_sensitivity_calibration/moisture_sensitivities.csv
#
# NOTE: unlike 19b's elasticity table, this file is NOT auto-detected by 17/19/19c
# (they read MOISTURE_DRY_SENS/MOISTURE_WET_SENS scalars from config.R). To ADOPT
# the calibrated values, set those two constants in config.R by hand -- only if the
# diagnostic supports it.
# ---------------------------------------------------------------------------

rm(list = ls())
locate_analysis_dir <- function() {
  cand <- character(0)
  args <- commandArgs(FALSE)
  f <- args[grepl("^--file=", args)]
  if (length(f)) cand <- c(cand, dirname(normalizePath(sub("^--file=", "", f[1]), mustWork = FALSE)))
  for (i in seq_len(sys.nframe())) {
    of <- sys.frame(i)$ofile
    if (!is.null(of)) cand <- c(cand, dirname(normalizePath(of, mustWork = FALSE)))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (nzchar(p)) cand <- c(cand, dirname(normalizePath(p, mustWork = FALSE)))
  }
  cand <- c(cand, getwd(), file.path(getwd(), "CH4_Drought"))
  hit <- cand[file.exists(file.path(cand, "config.R"))]
  if (length(hit)) return(hit[1])
  stop("Could not find config.R. Set the working directory to the CH4_Drought folder.")
}
analysis_dir <- locate_analysis_dir()
message("analysis_dir: ", analysis_dir)
source(file.path(analysis_dir, "config.R"))
source(file.path(analysis_dir, "io_helpers.R"))
set.seed(7)
out_rel <- function(f) file.path("moisture_sensitivity_calibration", f)

# ---- settings (editable; get0 fallbacks -> no config.R edit) ----
OBS_WARMING_RATE <- get0("OBS_WARMING_RATE", ifnotfound = 0.02)   # deg C per yr over the record (~0.2 C/decade)
MOIST_CAL_BOOT   <- get0("MOIST_CAL_BOOT",   ifnotfound = 2000)   # year-block bootstrap reps
MOIST_SENS_FILE  <- get0("MOIST_SENS_FILE",  ifnotfound = "data/moisture_sensitivities.csv")

# ---- data: site-month standardized SPEI ----
load(file.path(analysis_dir, "data", "DroughtAnalysis.RDATA"))
d <- fluxes.drought_normalized
if (!DROUGHT_INDEX %in% names(d)) stop("Index ", DROUGHT_INDEX, " not in DroughtAnalysis table.")
# derive year; collapse the (sub-monthly) table to unique SITE_ID x YearMon so the
# monthly SPEI is not pseudo-replicated by within-month rows.
d$year <- as.integer(substr(as.character(d$YearMon), 1, 4))
d$SPEI <- suppressWarnings(as.numeric(d[[DROUGHT_INDEX]]))
d <- d[is.finite(d$SPEI) & is.finite(d$year), c("SITE_ID", "YearMon", "year", "SPEI")]
sm <- aggregate(SPEI ~ SITE_ID + YearMon + year, data = d, FUN = function(x) x[1])
message(sprintf("Site-months: %s | sites: %d | years: %d-%d",
                format(nrow(sm), big.mark = ","), length(unique(sm$SITE_ID)),
                min(sm$year), max(sm$year)))

ybar <- mean(sm$year)
sm$dG <- OBS_WARMING_RATE * (sm$year - ybar)   # GWL departure predictor (slope is per deg C)

# ---- weighted-LS slope (with intercept) from per-year sufficient statistics ----
# (identical estimator to 19b, so a year-block bootstrap over the sums is exact.)
wsuff <- function(x, y, w) c(Sw = sum(w), Swx = sum(w * x), Swy = sum(w * y),
                             Swxx = sum(w * x * x), Swxy = sum(w * x * y),
                             Swyy = sum(w * y * y), n = length(x))
slope_from <- function(S) {
  den <- S["Sw"] * S["Swxx"] - S["Swx"]^2
  if (!is.finite(den) || den <= 0 || S["n"] < 3) return(c(b = NA_real_, r2 = NA_real_))
  b <- (S["Sw"] * S["Swxy"] - S["Swx"] * S["Swy"]) / den
  a <- (S["Swy"] - b * S["Swx"]) / S["Sw"]
  ybar_ <- S["Swy"] / S["Sw"]; sst <- S["Swyy"] - S["Sw"] * ybar_^2
  sse <- S["Swyy"] - 2 * (a * S["Swy"] + b * S["Swxy"]) + a^2 * S["Sw"] +
         2 * a * b * S["Swx"] + b^2 * S["Swxx"]
  c(b = as.numeric(b), r2 = as.numeric(1 - sse / sst))
}
# per-year sufficient statistics for all / dry / wet subsets (weight = 1 per site-month)
suff_year <- function(df) {
  ys <- split(seq_len(nrow(df)), df$year)
  lapply(ys, function(idx) {
    x <- df$dG[idx]; y <- df$SPEI[idx]; w <- rep(1, length(idx)); neg <- y < 0
    list(all = wsuff(x, y, w), dry = wsuff(x[neg], y[neg], w[neg]),
         wet = wsuff(x[!neg], y[!neg], w[!neg]))
  })
}
combine <- function(stats, years, key) Reduce(`+`, lapply(years, function(y) stats[[y]][[key]]))

stats <- suff_year(sm); yrs <- names(stats)
b_all <- slope_from(combine(stats, yrs, "all"))
b_dry <- as.numeric(slope_from(combine(stats, yrs, "dry"))["b"])
b_wet <- as.numeric(slope_from(combine(stats, yrs, "wet"))["b"])
alpha <- max(-b_dry, 0); beta <- max(b_wet, 0)

# year-block bootstrap
fitb <- function(years) {
  c(alpha = max(-as.numeric(slope_from(combine(stats, years, "dry"))["b"]), 0),
    beta  = max( as.numeric(slope_from(combine(stats, years, "wet"))["b"]), 0),
    pooled = as.numeric(slope_from(combine(stats, years, "all"))["b"]))
}
boot <- t(vapply(seq_len(MOIST_CAL_BOOT),
                 function(i) fitb(sample(yrs, length(yrs), replace = TRUE)), numeric(3)))
qc <- function(v) quantile(v, c(.05, .95), na.rm = TRUE)
qa <- qc(boot[, "alpha"]); qb <- qc(boot[, "beta"]); qp <- qc(boot[, "pooled"])

out <- data.frame(
  alpha = round(alpha, 4), alpha_se = round(sd(boot[, "alpha"], na.rm = TRUE), 4),
  alpha_lo = round(qa[1], 4), alpha_hi = round(qa[2], 4),
  beta = round(beta, 4),  beta_se  = round(sd(boot[, "beta"],  na.rm = TRUE), 4),
  beta_lo = round(qb[1], 4), beta_hi = round(qb[2], 4),
  pooled_dSPEI_dGWL = round(as.numeric(b_all["b"]), 4), r2 = round(as.numeric(b_all["r2"]), 5),
  pooled_lo = round(qp[1], 4), pooled_hi = round(qp[2], 4),
  n_site_months = nrow(sm), n_years = length(yrs),
  gwl_span_C = round(OBS_WARMING_RATE * (max(sm$year) - min(sm$year)), 3),
  warming_rate_C_per_yr = OBS_WARMING_RATE, row.names = NULL)

dir.create(dirname(file.path(analysis_dir, MOIST_SENS_FILE)), recursive = TRUE, showWarnings = FALSE)
write.csv(out, file.path(analysis_dir, MOIST_SENS_FILE), row.names = FALSE)
save_output_csv(out, out_rel("moisture_sensitivities.csv"), analysis_dir)

message("\nCalibrated moisture sensitivities (per deg C global warming):")
print(out[, c("alpha","alpha_lo","alpha_hi","beta","beta_lo","beta_hi",
              "pooled_dSPEI_dGWL","r2","gwl_span_C")], row.names = FALSE)
message(sprintf("\nPrescribed for comparison: alpha (MOISTURE_DRY_SENS) = %s, beta (MOISTURE_WET_SENS) = %s",
                MOISTURE_DRY_SENS, MOISTURE_WET_SENS))

# ---- identifiability verdict ----
spans0 <- (qp[1] <= 0 && qp[2] >= 0)
if (!is.finite(out$r2) || out$r2 < 0.01 || spans0) {
  message("\nVERDICT: NOT identifiable from the record. The pooled SPEI-GWL slope has ",
          "r2 = ", out$r2, " and a 90% CI that includes 0, over only ", out$gwl_span_C,
          " C of warming. Retain the prescribed config values (or calibrate from CMIP6, ",
          "which spans several C). Do NOT adopt these point estimates.")
} else {
  message("\nVERDICT: a resolvable trend was found; consider adopting alpha/beta above in config.R.")
}
