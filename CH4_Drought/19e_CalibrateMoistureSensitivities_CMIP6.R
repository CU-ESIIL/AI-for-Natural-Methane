# 19e_CalibrateMoistureSensitivities_CMIP6.R
# ---------------------------------------------------------------------------
# CALIBRATE the moisture sensitivities alpha (MOISTURE_DRY_SENS) and beta
# (MOISTURE_WET_SENS) from CMIP6, whose warming spans several deg C. The 2006-2019
# record spans only ~0.24 C and cannot identify them (see 19d); CMIP6 can.
#
# alpha/beta are the per-deg-C shift of the SPEI dry/wet tails used in 17/18/19/19c:
#   p_dry = p_dry0 * Phi(-1 + alpha*dG)/Phi(-1);  p_wet = p_wet0 * [1-Phi(1-beta*dG)]/[1-Phi(1)]
# The empirical analogue is the slope of standardized SPEI on the global-warming
# level, fit SEPARATELY on the dry (SPEI<0) and wet (SPEI>=0) halves -- exactly as
# 19b fits the dry/wet halves of the area response, and with the same weighted-LS +
# block-bootstrap estimator.
#
# DESIGN (see CMIP6_moisture_sensitivity_setup.md): gridded WAD2M wetland cells,
# area-weighted; a single GLOBAL alpha and beta. SPEI is built from CMIP6 tas+pr
# via Thornthwaite PET (temperature/PET-driven, matching alpha's meaning) and a
# z-score standardization against 1985-2014; GWL is each model's own global-mean
# tas anomaly above 1850-1900.
#
# STATUS: server/reference implementation. Validate the file reader (Section A)
# against your actual CMIP6 filenames before trusting a run; the estimator core
# (Section D) is the same one used in 19b/19d.
#
# Writes: data/moisture_sensitivities_cmip6.csv  and a provenance copy + figure
#         under outputs/moisture_sensitivity_calibration/.
# Requires: terra. CMIP6 tas & pr monthly NetCDF in CMIP6_SITE_DIR; WAD2M_FILE.
# Does NOT overwrite config.R (adopting alpha/beta is a deliberate manual edit).
# ---------------------------------------------------------------------------

rm(list = ls())
locate_analysis_dir <- function() {
  cand <- character(0); args <- commandArgs(FALSE)
  f <- args[grepl("^--file=", args)]
  if (length(f)) cand <- c(cand, dirname(normalizePath(sub("^--file=", "", f[1]), mustWork = FALSE)))
  for (i in seq_len(sys.nframe())) { of <- sys.frame(i)$ofile
    if (!is.null(of)) cand <- c(cand, dirname(normalizePath(of, mustWork = FALSE))) }
  cand <- c(cand, getwd(), file.path(getwd(), "CH4_Drought"))
  hit <- cand[file.exists(file.path(cand, "config.R"))]
  if (length(hit)) return(hit[1]); stop("Could not find config.R.")
}
analysis_dir <- locate_analysis_dir(); message("analysis_dir: ", analysis_dir)
source(file.path(analysis_dir, "config.R"))
source(file.path(analysis_dir, "io_helpers.R"))
suppressPackageStartupMessages(library(terra))
set.seed(7)
out_rel <- function(f) file.path("moisture_sensitivity_calibration", f)

# ---- settings (get0 fallbacks -> no config.R edit) ----
CMIP6_DIR    <- get0("CMIP6_SITE_DIR", ifnotfound = file.path(SERVER_DIR, "CMIP6", "site_extractions"))
SSPS         <- get0("PROJECTION_SSPS", ifnotfound = c("SSP1-2.6","SSP2-4.5","SSP3-7.0","SSP5-8.5"))
REF_START    <- get0("CMIP6_REF_START", ifnotfound = 1985)   # SPEI standardization baseline
REF_END      <- get0("CMIP6_REF_END",   ifnotfound = 2014)
PI_START     <- get0("CMIP6_PI_START",  ifnotfound = 1850)   # pre-industrial GWL baseline
PI_END       <- get0("CMIP6_PI_END",    ifnotfound = 1900)
MIN_FW       <- get0("INUND_CAL_MIN_FW", ifnotfound = 0.01)
NBOOT        <- get0("MOIST_CMIP6_BOOT", ifnotfound = 2000)
OUT_FILE     <- get0("MOIST_SENS_CMIP6_FILE", ifnotfound = "data/moisture_sensitivities_cmip6.csv")
# map SSP label -> the experiment token in your filenames (edit if different)
ssp_token <- c("SSP1-2.6"="ssp126","SSP2-4.5"="ssp245","SSP3-7.0"="ssp370","SSP5-8.5"="ssp585")

if (!dir.exists(CMIP6_DIR)) stop("CMIP6_SITE_DIR not found (connect/mount it): ", CMIP6_DIR)

# ============================ SECTION A: file reader ============================
# Discover (variable, model, experiment) from filenames. DEFAULT pattern assumes
# CMIP6 CMOR names: <var>_Amon_<MODEL>_<experiment>_<member>_<grid>_<time>.nc
# Adjust the two regex tokens if your extraction uses different names.
ncf <- list.files(CMIP6_DIR, pattern = "\\.nc$", full.names = TRUE, recursive = TRUE)
if (!length(ncf)) stop("No .nc files under ", CMIP6_DIR)
meta <- data.frame(path = ncf, file = basename(ncf), stringsAsFactors = FALSE)
meta$var   <- sub("^([a-zA-Z0-9]+)_.*$", "\\1", meta$file)                       # leading token
meta$model <- sub("^[^_]+_[^_]+_([^_]+)_.*$", "\\1", meta$file)                   # 3rd token (Amon layout)
meta$exp   <- regmatches(meta$file, regexpr("historical|ssp[0-9]{3}", meta$file))
meta <- meta[meta$var %in% c("tas","pr") & nzchar(meta$exp), ]
if (!nrow(meta)) stop("Could not parse tas/pr/experiment from filenames -- edit Section A regex.")
models <- sort(unique(meta$model))
message("Models found: ", paste(models, collapse = ", "))

load_series <- function(model, var, exps) {   # concat experiments into one time-sorted stack
  fs <- meta$path[meta$model==model & meta$var==var & meta$exp %in% exps]
  if (!length(fs)) return(NULL)
  r <- do.call(c, lapply(fs, function(f) terra::rast(f, subds = var)))
  tt <- terra::time(r); if (!is.null(tt) && sum(!is.na(tt))==terra::nlyr(r)) r <- r[[order(tt)]]
  r
}
ym_of <- function(r) { tt <- terra::time(r); d <- as.Date(tt)
  list(year = as.integer(format(d,"%Y")), mon = as.integer(format(d,"%m"))) }

# ============================ SECTION B: wetland cells ==========================
if (!file.exists(WAD2M_FILE)) stop("WAD2M_FILE not found: ", WAD2M_FILE)
fw <- terra::rast(WAD2M_FILE, subds = "Fw")
fw_mean <- terra::app(fw, function(v) mean(v, na.rm = TRUE))
area_km <- terra::cellSize(fw, unit = "km")
keep <- which(is.finite(terra::values(fw_mean)[,1]) & terra::values(fw_mean)[,1] > MIN_FW)
xy   <- terra::xyFromCell(fw, keep)
w_cell <- terra::values(fw_mean)[keep,1] * terra::values(area_km)[keep,1]   # area weight
lat  <- xy[,2]
message("Wetland cells: ", length(keep))

# ============================ SECTION C: SPEI + GWL per model ===================
# Thornthwaite PET (mm/month) from monthly T (deg C), cell latitude, ref climatology.
daylength <- function(latdeg, mon) {                # mean daylight hours, mid-month
  doy <- c(15,45,74,105,135,162,198,228,258,288,318,344)[mon]
  phi <- latdeg*pi/180; dec <- 0.409*sin(2*pi/365*doy - 1.39)
  ha <- suppressWarnings(acos(pmin(pmax(-tan(phi)*tan(dec),-1),1)))
  24/pi*ha
}
thornthwaite <- function(Tc, lat, mon, Tclim_bycell_month) {
  # Tclim_bycell_month: cells x 12 reference-period mean T (deg C)
  Ipos <- Tclim_bycell_month; Ipos[Ipos < 0] <- 0
  I <- rowSums((Ipos/5)^1.514, na.rm = TRUE)                       # annual heat index per cell
  a <- 6.75e-7*I^3 - 7.71e-5*I^2 + 1.792e-2*I + 0.49239
  Tuse <- Tc; Tuse[Tuse < 0] <- 0
  pet <- 16 * (10*Tuse / I)^a                                       # unadjusted, mm/month
  hi <- Tc > 26.5                                                   # high-T polynomial
  pet[hi] <- -415.85 + 32.24*Tc[hi] - 0.43*Tc[hi]^2
  pet[Tc <= 0] <- 0
  N <- daylength(lat, mon); pet * (N/12) * (30.4/30)               # day-length/count adjust
}
standardize_ref <- function(D, year, mon, refyrs) {                # z-score SPEI per cell-month
  S <- D*NA_real_
  for (m in 1:12) { cm <- which(mon==m); rm_ <- cm[year[cm] %in% refyrs]
    if (length(rm_) >= 5) { mu <- rowMeans(D[,rm_,drop=FALSE], na.rm=TRUE)
      sdv <- apply(D[,rm_,drop=FALSE],1,sd,na.rm=TRUE); sdv[!is.finite(sdv)|sdv==0] <- NA
      S[,cm] <- (D[,cm,drop=FALSE]-mu)/sdv } }
  S
}
refyrs <- REF_START:REF_END
per_model <- list()
for (mdl in models) {
  tas <- load_series(mdl, "tas", c("historical", ssp_token[SSPS]))
  pr  <- load_series(mdl, "pr",  c("historical", ssp_token[SSPS]))
  if (is.null(tas) || is.null(pr)) { message("  skip ", mdl, " (missing tas/pr)"); next }
  tt <- ym_of(tas); yr <- tt$year; mo <- tt$mon
  # global-mean annual tas anomaly above pre-industrial -> GWL(year)
  gmt <- terra::global(tas, "mean", weights = area_km, na.rm = TRUE)[,1] - 273.15
  ann <- tapply(gmt, yr, mean); ann_yr <- as.integer(names(ann))
  pi_base <- mean(ann[ann_yr >= PI_START & ann_yr <= PI_END], na.rm = TRUE)
  if (!is.finite(pi_base)) pi_base <- mean(ann[ann_yr %in% refyrs], na.rm = TRUE)  # fallback
  gwl <- setNames(as.numeric(ann) - pi_base, ann_yr)
  # sample tas, pr at wetland cells
  Tc <- terra::extract(tas, xy)[, -1, drop = FALSE]; Tc <- as.matrix(Tc) - 273.15
  P  <- terra::extract(pr,  xy)[, -1, drop = FALSE]
  dim_days <- c(31,28.25,31,30,31,30,31,31,30,31,30,31)[mo]
  Pmm <- as.matrix(P) * 86400 * matrix(dim_days, nrow(P), ncol(P), byrow = TRUE)  # mm/month
  # reference-period T climatology per cell-month (for Thornthwaite I)
  Tclim <- matrix(NA_real_, nrow(Tc), 12)
  for (m in 1:12) { cm <- which(mo==m & yr %in% refyrs); if (length(cm)) Tclim[,m] <- rowMeans(Tc[,cm,drop=FALSE],na.rm=TRUE) }
  PET <- Tc*NA_real_
  for (j in seq_len(ncol(Tc))) PET[,j] <- thornthwaite(Tc[,j], lat, mo[j], Tclim)
  D <- Pmm - PET
  SPEI <- standardize_ref(D, yr, mo, refyrs)
  # long rows: keep post-1950 to limit size; drop non-finite
  keepc <- which(yr >= 1950)
  long <- data.frame(
    model = mdl, year = rep(yr[keepc], each = nrow(SPEI)),
    w = rep(w_cell, times = length(keepc)),
    dG = rep(gwl[as.character(yr[keepc])] - GWL_BASELINE, each = nrow(SPEI)),
    spei = as.vector(SPEI[, keepc]))
  long <- long[is.finite(long$spei) & is.finite(long$dG) & is.finite(long$w), ]
  per_model[[mdl]] <- long
  message(sprintf("  %s: %s cell-months, GWL span %.2f-%.2f C",
                  mdl, format(nrow(long), big.mark=","),
                  min(gwl,na.rm=TRUE)+GWL_BASELINE, max(gwl,na.rm=TRUE)+GWL_BASELINE))
}
if (!length(per_model)) stop("No usable models.")
dat <- do.call(rbind, per_model)

# ============================ SECTION D: estimator (as 19b/19d) =================
wsuff <- function(x,y,w) c(Sw=sum(w),Swx=sum(w*x),Swy=sum(w*y),Swxx=sum(w*x*x),
                           Swxy=sum(w*x*y),Swyy=sum(w*y*y),n=length(x))
slope_from <- function(S){ den <- S["Sw"]*S["Swxx"]-S["Swx"]^2
  if(!is.finite(den)||den<=0||S["n"]<3) return(c(b=NA_real_,r2=NA_real_))
  b <- (S["Sw"]*S["Swxy"]-S["Swx"]*S["Swy"])/den; a <- (S["Swy"]-b*S["Swx"])/S["Sw"]
  ybar <- S["Swy"]/S["Sw"]; sst <- S["Swyy"]-S["Sw"]*ybar^2
  sse <- S["Swyy"]-2*(a*S["Swy"]+b*S["Swxy"])+a^2*S["Sw"]+2*a*b*S["Swx"]+b^2*S["Swxx"]
  c(b=as.numeric(b), r2=as.numeric(1-sse/sst)) }
# per (model,year) sufficient stats for all/dry/wet
key <- paste(dat$model, dat$year); idx <- split(seq_len(nrow(dat)), key)
suff <- lapply(idx, function(ii){ x<-dat$dG[ii]; y<-dat$spei[ii]; w<-dat$w[ii]; neg<-y<0
  list(model=dat$model[ii][1],
       all=wsuff(x,y,w), dry=wsuff(x[neg],y[neg],w[neg]), wet=wsuff(x[!neg],y[!neg],w[!neg])) })
comb <- function(keys,which) Reduce(`+`, lapply(keys, function(k) suff[[k]][[which]]))
allkeys <- names(suff)
fit <- function(keys){ c(alpha=max(-as.numeric(slope_from(comb(keys,"dry"))["b"]),0),
                         beta =max( as.numeric(slope_from(comb(keys,"wet"))["b"]),0),
                         pooled=as.numeric(slope_from(comb(keys,"all"))["b"]),
                         r2=as.numeric(slope_from(comb(keys,"all"))["r2"])) }
pt <- fit(allkeys)

# per-model estimates
mod_of <- vapply(suff, function(s) s$model, character(1))
permod <- do.call(rbind, lapply(models, function(m){ ks<-allkeys[mod_of==m]
  if(!length(ks)) return(NULL); f<-fit(ks)
  data.frame(model=m, alpha=f["alpha"], beta=f["beta"], pooled=f["pooled"], r2=f["r2"]) }))

# block bootstrap over MODELS (year-blocks preserved within each model's keys)
bootv <- t(vapply(seq_len(NBOOT), function(i){
  ms <- sample(models, length(models), replace=TRUE)
  ks <- unlist(lapply(ms, function(m) allkeys[mod_of==m]))
  fit(ks)[c("alpha","beta","pooled")] }, numeric(3)))
qc <- function(v){ v<-v[is.finite(v)]; c(se=sd(v), lo=quantile(v,.05), hi=quantile(v,.95)) }
qa<-qc(bootv[,1]); qb<-qc(bootv[,2]); qp<-qc(bootv[,3])

out <- data.frame(
  alpha=round(pt["alpha"],4), alpha_se=round(qa["se"],4), alpha_lo=round(qa[2],4), alpha_hi=round(qa[3],4),
  beta =round(pt["beta"],4),  beta_se =round(qb["se"],4), beta_lo =round(qb[2],4), beta_hi =round(qb[3],4),
  pooled_dSPEI_dGWL=round(pt["pooled"],4), r2=round(pt["r2"],5),
  n_models=length(models), n_cell_months=nrow(dat),
  ref_period=paste0(REF_START,"-",REF_END), row.names=NULL)
dir.create(dirname(file.path(analysis_dir, OUT_FILE)), recursive=TRUE, showWarnings=FALSE)
write.csv(out, file.path(analysis_dir, OUT_FILE), row.names=FALSE)
save_output_csv(out, out_rel("moisture_sensitivities_cmip6.csv"), analysis_dir)
save_output_csv(permod, out_rel("moisture_sensitivities_cmip6_permodel.csv"), analysis_dir)

# diagnostic figure: per-model alpha/beta with ensemble estimate
draw <- function(){ par(mar=c(7,4.5,3,1))
  x<-seq_len(nrow(permod)); off<-0.15
  plot(NA, xlim=c(0.5,nrow(permod)+0.5), ylim=range(0,permod$alpha,permod$beta,na.rm=TRUE),
       xaxt="n", xlab="", ylab="d(SPEI tail)/dGWL  (per deg C)",
       main="CMIP6 moisture sensitivities by model")
  axis(1, x, permod$model, las=2, cex.axis=0.8)
  points(x-off, permod$alpha, pch=19, col="#C05621"); points(x+off, permod$beta, pch=19, col="#1C7293")
  abline(h=c(pt["alpha"],pt["beta"]), col=c("#C05621","#1C7293"), lty=2)
  abline(h=c(MOISTURE_DRY_SENS,MOISTURE_WET_SENS), col=c("#C05621","#1C7293"), lty=3)
  legend("topright", c("alpha (dry)","beta (wet)","ensemble (dashed)","prescribed (dotted)"),
         col=c("#C05621","#1C7293","gray40","gray40"), pch=c(19,19,NA,NA), lty=c(NA,NA,2,3), bty="n") }
save_output_figure(draw, out_rel("figures/moisture_sensitivities_cmip6.png"), analysis_dir,
                   width=1800, height=1100, res=170)

message("\n=== CMIP6-calibrated moisture sensitivities (per deg C) ===")
print(out[,c("alpha","alpha_lo","alpha_hi","beta","beta_lo","beta_hi","pooled_dSPEI_dGWL","r2","n_models")], row.names=FALSE)
message(sprintf("Prescribed for comparison: alpha=%s beta=%s", MOISTURE_DRY_SENS, MOISTURE_WET_SENS))
message("Per-model estimates -> outputs/.../moisture_sensitivities_cmip6_permodel.csv")
message("To ADOPT: set MOISTURE_DRY_SENS / MOISTURE_WET_SENS in config.R (this script does not).")
