# 23_SoilWaterExploration.R
# ---------------------------------------------------------------------------
# Exploratory diagnostics for SOIL WATER in the CH4_Drought analysis.
#
# Motivating question: why are soil-water effects ~invariant across the
# temperature x moisture compound grid, while methane tracks temperature?
#
# FOCUS: how well the gridded products reproduce the MEASURED soil water at the
# SITE level -- a per-site correlation of each product's monthly series against the
# in-situ FLUXNET-CH4 SWC, plus an across-site summary. Products:
#   * in-situ  : FLUXNET-CH4 SWC* (raw per-site T1 zips; volumetric %). ALL soil-
#                water columns are used (gap-filled SWC_F/SWC_F_MDS_1 if present,
#                else the mean of every measured sensor SWC/SWC_1..N), not just one.
#   * TerraClimate SVWC (mm)        -- the variable used in the analysis (02)
#   * ERA5-Land SVWC_ERA5 (m3/m3)   -- volumetric soil water, layer 1 (00)
# (Units differ, so agreement is measured by CORRELATION, not absolute values.)
# The compound-grid invariance of the gridded products is kept as secondary
# context. The ERA5 arm appears once 00_ERA5_SVWC.R has run and 05/06 are rebuilt;
# before that it is read from the ERA5 CSV if present, else ERA5 panels are skipped.
#
# Standalone / exploratory: NOT wired into run_pipeline.R.
# Outputs -> outputs/soil_water_exploration/ (+ server mirror).
# ---------------------------------------------------------------------------

rm(list = ls())
suppressPackageStartupMessages({ library(dplyr); library(tidyr) })

# --- Resolve analysis_dir robustly (same pattern as 21_*) ----------------------
script_file <- sub("^--file=", "", commandArgs(FALSE)[grepl("^--file=", commandArgs(FALSE))][1])
analysis_dir <- if (!is.na(script_file)) {
  dirname(normalizePath(script_file))
} else {
  cand <- c(getwd(), file.path(getwd(), "CH4_Drought"),
            "/Users/sm3466/Library/CloudStorage/Dropbox-YSE/Sparkle Malone/Research/AI-for-Natural-Methane/CH4_Drought")
  hit <- cand[file.exists(file.path(cand, "config.R"))]
  if (length(hit)) hit[1] else stop("Could not find config.R; setwd() to CH4_Drought and rerun.")
}
source(file.path(analysis_dir, "config.R"))
source(file.path(analysis_dir, "io_helpers.R"))
out_rel <- function(f) file.path("soil_water_exploration", f)

# Raw FLUXNET-CH4 T1 per-site archives (in-situ SWC lives only here).
FLUXNET_CH4_T1_DIR <- file.path(SERVER_DIR, "Drought", "FLUXNET_CH4_T1")

# ==============================================================================
# 1. Canonical analysis table + compound-grid classes + ERA5 fallback
# ==============================================================================
load(file.path(analysis_dir, "data", "DroughtAnalysis.RDATA"))   # fluxes.drought_normalized
d <- fluxes.drought_normalized
analysis.sites <- sort(unique(as.character(d$SITE_ID)))
message(sprintf("Canonical analysis sites: %d", length(analysis.sites)))

# ERA5 SVWC: prefer the column merged by 05/06; else read the ERA5 CSV directly.
if (!"SVWC_ERA5" %in% names(d)) {
  era5_cands <- c(file.path(analysis_dir, "data", "ERA5_SVWC_FLUXNETSITES.csv"),
                  "/Volumes/MaloneLab/Research/Natural_CH4_CO2/data/ERA5_SVWC_FLUXNETSITES.csv")
  ef <- era5_cands[file.exists(era5_cands)][1]
  if (!is.na(ef)) {
    e5 <- read.csv(ef)
    if (!"YearMon" %in% names(e5)) e5$YearMon <- format(as.Date(e5$date), "%Y-%m")
    e5 <- e5 %>% group_by(SITE_ID, YearMon) %>%
      summarise(SVWC_ERA5 = mean(SVWC_ERA5, na.rm = TRUE), .groups = "drop")
    d <- d %>% left_join(e5, by = c("SITE_ID", "YearMon"))
    message("ERA5 SVWC read from ", ef, " (canonical table lacked SVWC_ERA5).")
  } else {
    d$SVWC_ERA5 <- NA_real_
    message("No ERA5 SVWC yet (run 00_ERA5_SVWC.R, then rebuild 05/06). ERA5 panels skipped.")
  }
}
has_era5 <- any(is.finite(d$SVWC_ERA5))

# temp_class / STI (the temperature-anomaly axis) are added to the shared table by
# step 08; right after a fresh 05/06 rebuild they are absent. Add them here with the
# pipeline's own helper if missing, so 23 is self-contained and does not depend on
# whether 08 has run. add_temp_anomaly_class() needs SITE_ID, month, TA_F.
if (!all(c("temp_class", "STI") %in% names(d))) {
  source(file.path(analysis_dir, "temperature_index.R"))
  d <- add_temp_anomaly_class(d)
  message("Added temp_class/STI via temperature_index.R (absent from the canonical table).")
}

# Moisture condition from SPEI1 (config thresholds); temp_class is the STI axis.
d <- d %>% mutate(
  condition = case_when(.data[[DROUGHT_INDEX]] <= DROUGHT_THRESHOLD ~ "dry",
                        .data[[DROUGHT_INDEX]] >= WET_THRESHOLD      ~ "wet",
                        TRUE                                         ~ "normal"),
  condition  = factor(condition,  levels = c("dry", "normal", "wet")),
  temp_class = factor(as.character(temp_class), levels = c("cold", "normal", "hot")))

# Gridded products present (label -> column)
grid_products <- c("TerraClimate SVWC (mm)" = "SVWC")
if (has_era5) grid_products <- c(grid_products, "ERA5-Land SVWC (m3/m3)" = "SVWC_ERA5")

# ==============================================================================
# 2. In-situ FLUXNET-CH4 soil water (SWC*) from the raw per-site zips
# ==============================================================================
# FLUXNET-CH4 daily files may carry SEVERAL soil-water columns: a gap-filled
# series (SWC_F_MDS_1 or SWC_F) and/or one-or-more measured sensors (SWC, SWC_1,
# SWC_2, ... often different depths/positions). We use ALL of them rather than an
# arbitrary first column: prefer the gap-filled series when present (it already
# integrates coverage); otherwise combine every measured sensor per day per
# SWC_MULTI ("mean" across sensors = site profile mean, or "shallowest" = SWC_1 as
# the surface analog). Values are volumetric % (organic soils can exceed 100);
# -9999 is the missing flag. Sensors are then aggregated daily -> site-month mean.
# QC / percentile columns (containing "QC", or SWC_n_n_n) are excluded.
SWC_MULTI <- "mean"   # "mean" (all measured sensors) or "shallowest" (SWC_1 only)

read_site_swc <- function(site) {
  zips <- list.files(FLUXNET_CH4_T1_DIR, pattern = sprintf("^FLX_%s_.*\\.zip$", site),
                     full.names = TRUE)
  if (!length(zips)) return(NULL)
  inside <- tryCatch(utils::unzip(zips[1], list = TRUE)$Name, error = function(e) character(0))
  dd <- grep("_DD_.*\\.csv$", inside, value = TRUE)
  if (!length(dd)) return(NULL)
  con <- unz(zips[1], dd[1]); df <- tryCatch(read.csv(con, check.names = FALSE),
                                             error = function(e) NULL)
  try(close(con), silent = TRUE)
  if (is.null(df)) return(NULL)
  swc_all <- grep("^SWC", names(df), value = TRUE)
  swc_all <- swc_all[!grepl("QC", swc_all, ignore.case = TRUE)]
  if (!length(swc_all)) return(NULL)   # zip present but no SWC column -> no in-situ
  gap <- intersect(c("SWC_F_MDS_1", "SWC_F"), swc_all)
  if (length(gap)) {
    use_cols <- gap[1]                                   # gap-filled series
  } else {
    measured <- grep("^SWC(_[0-9]+)?$", swc_all, value = TRUE)  # SWC or SWC_1, SWC_2, ...
    if (!length(measured)) measured <- swc_all
    use_cols <- if (SWC_MULTI == "shallowest") measured[order(measured)][1] else measured
  }
  M <- vapply(use_cols, function(cn) {
    v <- suppressWarnings(as.numeric(df[[cn]])); v[v == -9999] <- NA; v
  }, numeric(nrow(df)))
  swc <- if (is.matrix(M)) rowMeans(M, na.rm = TRUE) else M   # mean across sensors per day
  swc[is.nan(swc)] <- NA
  ts <- as.character(df[["TIMESTAMP"]])
  ym <- paste(substr(ts, 1, 4), substr(ts, 5, 6), sep = "-")
  data.frame(SITE_ID = site, swc_source = paste(use_cols, collapse = "+"),
             n_swc_cols = length(use_cols), YearMon = ym, SWC_insitu = swc) %>%
    filter(!is.na(SWC_insitu)) %>%
    group_by(SITE_ID, swc_source, n_swc_cols, YearMon) %>%
    summarise(SWC_insitu = mean(SWC_insitu), n_days = n(), .groups = "drop")
}

insitu <- bind_rows(lapply(analysis.sites, read_site_swc))

coverage <- tibble(SITE_ID = analysis.sites) %>%
  left_join(insitu %>% group_by(SITE_ID) %>%
              summarise(swc_source = dplyr::first(swc_source),
                        n_swc_cols = dplyr::first(n_swc_cols),
                        n_months = sum(!is.na(SWC_insitu)), .groups = "drop"),
            by = "SITE_ID") %>%
  mutate(has_insitu_SWC = !is.na(swc_source) & n_months > 0) %>%
  left_join(d %>% distinct(SITE_ID, IGBP), by = "SITE_ID")

n_with <- sum(coverage$has_insitu_SWC, na.rm = TRUE)
message(sprintf("In-situ FLUXNET-CH4 SWC at %d/%d sites; TerraClimate at all%s.",
                n_with, length(analysis.sites),
                if (has_era5) ", ERA5 at all" else ""))
save_output_csv(coverage, out_rel("swc_coverage_by_site.csv"), analysis_dir)
save_output_csv(insitu,   out_rel("insitu_swc_site_month.csv"), analysis_dir)

# ==============================================================================
# 3. SITE-LEVEL comparison: how well do the gridded products reproduce the
#    MEASURED (in-situ) soil water at each site? This is the focus of the script.
# ==============================================================================
# Site-month table: gridded products + in-situ + the two anomaly axes (STI, SPEI1),
# one row per SITE_ID x YearMon.
sm <- d %>% group_by(SITE_ID, YearMon) %>%
  summarise(SVWC = mean(SVWC, na.rm = TRUE),
            SVWC_ERA5 = if (has_era5) mean(SVWC_ERA5, na.rm = TRUE) else NA_real_,
            STI = mean(STI, na.rm = TRUE),
            SPEI1 = mean(.data[[DROUGHT_INDEX]], na.rm = TRUE),
            .groups = "drop") %>%
  mutate(condition = factor(case_when(SPEI1 <= DROUGHT_THRESHOLD ~ "dry",
                                      SPEI1 >= WET_THRESHOLD      ~ "wet",
                                      TRUE                        ~ "normal"),
                            levels = c("dry", "normal", "wet")),
         temp_class = factor(case_when(STI >= HOT_THRESHOLD  ~ "hot",
                                       STI <= COLD_THRESHOLD ~ "cold",
                                       TRUE                  ~ "normal"),
                             levels = c("cold", "normal", "hot"))) %>%
  left_join(insitu %>% select(SITE_ID, YearMon, SWC_insitu), by = c("SITE_ID", "YearMon"))

# Per-site agreement: temporal correlation of the monthly series between measured
# SWC and each gridded product, at each site. Units differ (in-situ %, TerraClimate
# mm, ERA5 m3/m3), so the CORRELATION (does the product rise/fall when the real
# soil water does?) is the agreement metric; site means/SDs are kept for context.
MIN_MONTHS <- 6
site_pair <- function(prod) {
  sm %>% filter(is.finite(SWC_insitu), is.finite(.data[[prod]])) %>%
    group_by(SITE_ID) %>%
    summarise(n_months = n(),
              r = if (n() >= MIN_MONTHS && sd(SWC_insitu) > 0 && sd(.data[[prod]]) > 0)
                    suppressWarnings(cor(SWC_insitu, .data[[prod]])) else NA_real_,
              insitu_mean = mean(SWC_insitu), insitu_sd = sd(SWC_insitu),
              prod_mean = mean(.data[[prod]]), prod_sd = sd(.data[[prod]]),
              .groups = "drop") %>%
    mutate(product = prod)
}
site_agreement <- bind_rows(site_pair("SVWC"), if (has_era5) site_pair("SVWC_ERA5"))
save_output_csv(site_agreement, out_rel("site_level_agreement.csv"), analysis_dir)

# One row per in-situ site (wide), annotated with the soil-water source used.
site_wide <- site_agreement %>%
  select(SITE_ID, product, n_months, r) %>%
  tidyr::pivot_wider(names_from = product, values_from = c(n_months, r)) %>%
  left_join(coverage %>% select(SITE_ID, IGBP, swc_source, n_swc_cols), by = "SITE_ID")
save_output_csv(site_wide, out_rel("site_level_agreement_wide.csv"), analysis_dir)

# Across-site summary of site-level agreement (median per-site r, how many sites
# each product actually tracks).
prods <- c("SVWC", if (has_era5) "SVWC_ERA5")
summary_r <- bind_rows(lapply(prods, function(p) {
  rr <- site_agreement %>% filter(product == p, is.finite(r)) %>% pull(r)
  data.frame(product = p, n_sites = length(rr), median_r = median(rr), mean_r = mean(rr),
             frac_r_gt_0.5 = mean(rr > 0.5), frac_r_lt_0 = mean(rr < 0))
}))
save_output_csv(summary_r, out_rel("site_level_agreement_summary.csv"), analysis_dir)
message("Site-level agreement (in-situ vs gridded, median per-site r): ",
        paste(sprintf("%s median r=%.2f (n=%d sites, %.0f%% with r>0.5, %.0f%% r<0)",
                      summary_r$product, summary_r$median_r, summary_r$n_sites,
                      100 * summary_r$frac_r_gt_0.5, 100 * summary_r$frac_r_lt_0),
              collapse = " | "))

# ==============================================================================
# 3b. In-situ soil water: how much does it vary, and does it RESPOND to the
#     temperature (STI) and moisture (SPEI1) anomalies?
# ==============================================================================
insm <- sm %>% filter(is.finite(SWC_insitu))

# (a) Variability of the measured monthly series per site (CV/SD/range), with the
# gridded products' variability on the matched site-months for comparison.
variability <- insm %>% group_by(SITE_ID) %>%
  summarise(n_months = n(),
            insitu_mean = mean(SWC_insitu), insitu_sd = sd(SWC_insitu),
            insitu_cv = sd(SWC_insitu) / mean(SWC_insitu),
            insitu_range = diff(range(SWC_insitu)),
            terra_cv = sd(SVWC) / mean(SVWC),
            era5_cv = if (has_era5) sd(SVWC_ERA5) / mean(SVWC_ERA5) else NA_real_,
            .groups = "drop")
save_output_csv(variability, out_rel("insitu_variability_by_site.csv"), analysis_dir)

# between- vs within-site variance split of measured SWC (how much of the spread is
# temporal, i.e. available to respond to conditions, vs just site-to-site level).
grand <- mean(insm$SWC_insitu)
ss_tot <- sum((insm$SWC_insitu - grand)^2)
ss_between <- insm %>% group_by(SITE_ID) %>% summarise(m = mean(SWC_insitu), nn = n(), .groups = "drop") %>%
  summarise(v = sum(nn * (m - grand)^2)) %>% pull(v)
frac_within <- 1 - ss_between / ss_tot
message(sprintf("In-situ variability: median within-site CV = %.0f%% (Terra %.0f%%%s); %.0f%% of variance is within-site (temporal).",
                100 * median(variability$insitu_cv, na.rm = TRUE),
                100 * median(variability$terra_cv, na.rm = TRUE),
                if (has_era5) sprintf(", ERA5 %.0f%%", 100 * median(variability$era5_cv, na.rm = TRUE)) else "",
                100 * frac_within))

# (b) Response of measured SWC to each anomaly axis: per-site slope + correlation
# (site-blocked). Does soil water actually rise in wet months / fall when hot?
resp <- insm %>% group_by(SITE_ID) %>%
  filter(n() >= MIN_MONTHS, sd(SWC_insitu) > 0, sd(SPEI1) > 0, sd(STI) > 0) %>%
  summarise(n_months = n(),
            slope_SPEI = coef(lm(SWC_insitu ~ SPEI1))[2], r_SPEI = cor(SWC_insitu, SPEI1),
            slope_STI  = coef(lm(SWC_insitu ~ STI))[2],   r_STI  = cor(SWC_insitu, STI),
            .groups = "drop")
save_output_csv(resp, out_rel("insitu_response_to_anomalies_by_site.csv"), analysis_dir)
message(sprintf("In-situ SWC response (median per-site): vs moisture SPEI1 r=%.2f (slope %.2f /SPEI unit); vs temperature STI r=%.2f.",
                median(resp$r_SPEI), median(resp$slope_SPEI), median(resp$r_STI)))

# (c) Marginal within-site SWC anomaly by moisture and by temperature class.
insm_anom <- insm %>% group_by(SITE_ID) %>% mutate(swc_anom = SWC_insitu - mean(SWC_insitu)) %>% ungroup()
insitu_by_moisture <- insm_anom %>% group_by(class = condition, .drop = FALSE) %>%
  summarise(axis = "moisture", mean_anom = mean(swc_anom), se = sd(swc_anom) / sqrt(n()),
            n = n(), n_sites = n_distinct(SITE_ID), .groups = "drop")
insitu_by_temperature <- insm_anom %>% group_by(class = temp_class, .drop = FALSE) %>%
  summarise(axis = "temperature", mean_anom = mean(swc_anom), se = sd(swc_anom) / sqrt(n()),
            n = n(), n_sites = n_distinct(SITE_ID), .groups = "drop")
save_output_csv(bind_rows(insitu_by_moisture, insitu_by_temperature),
                out_rel("insitu_anomaly_by_class.csv"), analysis_dir)

# Figure: variability + response
save_output_figure(function() {
  par(mfrow = c(1, 3))
  # A: within-site CV per site
  v <- variability %>% arrange(insitu_cv)
  par(mar = c(4.5, 5.5, 3.5, 1))
  barplot(100 * v$insitu_cv, names.arg = v$SITE_ID, horiz = TRUE, las = 1, cex.names = 0.7,
          xlab = "within-site CV of in-situ SWC (%)", col = "#54A24B",
          main = sprintf("Variability of MEASURED soil water\n(median %.0f%%; %.0f%% of variance temporal)",
                         100 * median(variability$insitu_cv, na.rm = TRUE), 100 * frac_within))
  # B: per-site response correlations to moisture (SPEI1) and temperature (STI)
  rr <- resp %>% arrange(r_SPEI); yy <- seq_len(nrow(rr))
  par(mar = c(4.5, 5.5, 3.5, 1))
  plot(rr$r_SPEI, yy, xlim = c(-1, 1), pch = 19, col = "#4C78A8", yaxt = "n", ylab = "",
       xlab = "per-site correlation", main = "Does measured SWC respond?\n(moisture = blue, temperature = red)")
  segments(0, yy, rr$r_SPEI, yy, col = "#4C78A855"); points(rr$r_STI, yy, pch = 17, col = "#E45756")
  axis(2, yy, rr$SITE_ID, las = 1, cex.axis = 0.7); abline(v = 0, col = "grey65")
  legend("bottomleft", c(sprintf("vs SPEI1 (median r=%.2f)", median(resp$r_SPEI)),
                         sprintf("vs STI (median r=%.2f)", median(resp$r_STI))),
         pch = c(19, 17), col = c("#4C78A8", "#E45756"), cex = 0.7, bg = "white")
  # C: marginal SWC anomaly by class
  par(mar = c(4.5, 4.5, 3.5, 1))
  bm <- insitu_by_moisture; bt <- insitu_by_temperature
  yl <- range(c(bm$mean_anom - bm$se, bm$mean_anom + bm$se, bt$mean_anom - bt$se, bt$mean_anom + bt$se),
               na.rm = TRUE)
  plot(1:3, bm$mean_anom, type = "b", pch = 19, col = "#4C78A8", ylim = yl, xlim = c(0.8, 3.2),
       xaxt = "n", xlab = "", ylab = "in-situ SWC anomaly (within-site)",
       main = "Marginal response of measured SWC")
  arrows(1:3, bm$mean_anom - bm$se, 1:3, bm$mean_anom + bm$se, angle = 90, code = 3, length = 0.04, col = "#4C78A8")
  lines(1:3, bt$mean_anom, type = "b", pch = 17, col = "#E45756")
  arrows(1:3, bt$mean_anom - bt$se, 1:3, bt$mean_anom + bt$se, angle = 90, code = 3, length = 0.04, col = "#E45756")
  abline(h = 0, col = "grey65"); axis(1, 1:3, c("dry / cold", "normal", "wet / hot"))
  legend("topleft", c("moisture class (dry->wet)", "temperature class (cold->hot)"),
         pch = c(19, 17), col = c("#4C78A8", "#E45756"), cex = 0.7, bg = "white")
}, out_rel("fig_insitu_variability_and_response.png"), analysis_dir, width = 2400, height = 1000, res = 170)

# ==============================================================================
# 3c. Does site topography explain WHICH sites' soil water tracks SPEI?
# ==============================================================================
# Correlate the per-site in-situ SWC~SPEI relationship (resp, from 3b) against the
# site-level topographic covariates. Both the signed r (does soil water respond in
# the expected direction) and |r| (strength) are tested, with Pearson AND Spearman
# so a result carried by one or two high-leverage sites is visible. n is small
# (~15 instrumented sites), so these are hypothesis-generating, not confirmatory.
# MAT/MAP are kept as CLIMATE context (tagged), separate from the topographic set.
TOPO_VARS <- intersect(c("TRI", "TPI", "SLOPE", "ASPECT", "ROUGHNESS", "FLOWDIR",
                         "ELEV", "LOCATION_ELEV", "MAT", "MAP"), names(d))
site_topo <- d %>% group_by(SITE_ID) %>%
  summarise(across(all_of(TOPO_VARS), ~ mean(.x, na.rm = TRUE)), .groups = "drop")
topo_tab <- resp %>% left_join(site_topo, by = "SITE_ID")
save_output_csv(topo_tab, out_rel("insitu_spei_relationship_with_topography.csv"), analysis_dir)

topo_corr <- bind_rows(lapply(TOPO_VARS, function(tv) {
  s <- topo_tab %>% filter(is.finite(.data[[tv]]), is.finite(r_SPEI))
  if (nrow(s) < 6 || sd(s[[tv]]) == 0) return(NULL)
  pear     <- suppressWarnings(cor.test(s[[tv]], s$r_SPEI, method = "pearson"))
  spr      <- suppressWarnings(cor.test(s[[tv]], s$r_SPEI, method = "spearman", exact = FALSE))
  pear_abs <- suppressWarnings(cor.test(s[[tv]], abs(s$r_SPEI), method = "pearson"))
  data.frame(variable = tv,
             kind = if (tv %in% c("MAT", "MAP")) "climate" else "topographic",
             n = nrow(s),
             pearson_r_signed = unname(pear$estimate),      p_pearson = pear$p.value,
             spearman_rho_signed = unname(spr$estimate),    p_spearman = spr$p.value,
             pearson_r_strength = unname(pear_abs$estimate), p_strength = pear_abs$p.value,
             robust_both = pear$p.value < 0.05 & spr$p.value < 0.05)
}))
if (nrow(topo_corr) == 0) {
  message("Topography vs in-situ SWC~SPEI: too few in-situ sites with matched data (need >=6); section skipped.")
} else {
  topo_corr <- topo_corr %>% arrange(p_pearson)
  save_output_csv(topo_corr, out_rel("insitu_spei_vs_site_topography.csv"), analysis_dir)
  robust_hits <- topo_corr %>% filter(kind == "topographic", robust_both)
  message(sprintf("Topography vs in-situ SWC~SPEI (n=%d sites): %s", nrow(resp),
                  if (nrow(robust_hits)) paste0("robust under Pearson+Spearman: ",
                    paste(robust_hits$variable, collapse = ", "))
                  else "no topographic variable is robust under BOTH Pearson and Spearman (Pearson-only signals are leverage-driven)."))
}

if (nrow(topo_corr) > 0) save_output_figure(function() {
  par(mfrow = c(1, 2))
  tvt <- topo_corr %>% filter(kind == "topographic") %>% arrange(pearson_r_signed)
  cols <- ifelse(tvt$robust_both, "#2A6099", ifelse(tvt$p_pearson < 0.05, "#9ecae1", "#B0B0B0"))
  par(mar = c(4.5, 6, 3.8, 1))
  barplot(tvt$pearson_r_signed, names.arg = tvt$variable, horiz = TRUE, las = 1, col = cols,
          xlim = c(-1, 1), xlab = "correlation with per-site soil-water~SPEI r",
          main = "Topography vs soil-water sensitivity to SPEI\n(dark=Pearson+Spearman, light=Pearson only, grey=ns)")
  abline(v = 0, col = "grey50")
  top1 <- tvt$variable[which.max(abs(tvt$pearson_r_signed))]
  s <- topo_tab %>% filter(is.finite(.data[[top1]]), is.finite(r_SPEI))
  ct <- topo_corr %>% filter(variable == top1)
  par(mar = c(4.5, 4.5, 3.8, 1))
  plot(s[[top1]], s$r_SPEI, pch = 19, col = "#4C78A8", xlab = top1,
       ylab = "in-situ soil-water ~ SPEI (per-site r)",
       main = sprintf("Strongest term: %s", top1))
  text(s[[top1]], s$r_SPEI, s$SITE_ID, pos = 3, cex = 0.6, col = "grey40")
  abline(h = 0, col = "grey65")
  legend("topleft", sprintf("Pearson %.2f (p=%.2f)\nSpearman %.2f (p=%.2f)  [n=%d]",
                            ct$pearson_r_signed, ct$p_pearson, ct$spearman_rho_signed, ct$p_spearman, ct$n),
         bty = "n", cex = 0.8)
}, out_rel("fig_topography_vs_spei_relationship.png"), analysis_dir, width = 2100, height = 1000, res = 170)

# ==============================================================================
# 4. Soil water (and contrast variables) across the 3x3 compound grid
# ==============================================================================
grid_mean <- function(var) {
  d %>% group_by(temp_class, condition) %>%
    summarise(m = mean(.data[[var]], na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = condition, values_from = m) %>%
    arrange(factor(temp_class, levels = c("cold", "normal", "hot")))
}
grid_cv <- function(var) {
  cells <- d %>% group_by(temp_class, condition) %>%
    summarise(m = mean(.data[[var]], na.rm = TRUE), .groups = "drop")
  sd(cells$m, na.rm = TRUE) / abs(mean(cells$m, na.rm = TRUE))
}
grid_vars <- c(unname(grid_products), "normalized_Fch4", "VPD_F", "TA_F", "P_F")
grids <- lapply(grid_vars, grid_mean); names(grids) <- grid_vars
cv_tbl <- tibble(variable = grid_vars, grid_CV = vapply(grid_vars, grid_cv, numeric(1)))
for (v in grid_vars)
  save_output_csv(grids[[v]], out_rel(sprintf("grid_%s.csv", v)), analysis_dir)
save_output_csv(cv_tbl, out_rel("grid_coefficient_of_variation.csv"), analysis_dir)
message("Grid CV: ", paste(sprintf("%s=%.1f%%", cv_tbl$variable, 100 * cv_tbl$grid_CV), collapse = "  "))

# Marginals for each soil-water product + VPD + FCH4
marg_vars <- c(unname(grid_products), "VPD_F", "normalized_Fch4")
marg <- bind_rows(
  d %>% group_by(axis_level = condition) %>%
    summarise(axis = "moisture", across(all_of(marg_vars), ~ mean(.x, na.rm = TRUE)), n = n(), .groups = "drop"),
  d %>% group_by(axis_level = temp_class) %>%
    summarise(axis = "temperature", across(all_of(marg_vars), ~ mean(.x, na.rm = TRUE)), n = n(), .groups = "drop"))
save_output_csv(marg, out_rel("marginal_means_by_axis.csv"), analysis_dir)

# ==============================================================================
# 5. Figures (base graphics; no extra deps)
# ==============================================================================
heat <- function(g, title, digits = 0, pal = "Blues") {
  M <- as.matrix(g[, c("dry", "normal", "wet")]); rownames(M) <- as.character(g$temp_class)
  op <- par(mar = c(4, 4.5, 3.2, 1))
  image(x = 1:3, y = 1:3, z = t(M[3:1, ]), axes = FALSE, xlab = "Moisture (SPEI1)",
        ylab = "Temperature (STI)", main = title, col = hcl.colors(24, pal, rev = TRUE))
  axis(1, 1:3, c("Dry", "Normal", "Wet")); axis(2, 1:3, c("Hot", "Normal", "Cold"))
  for (i in 1:3) for (j in 1:3) {
    val <- M[4 - i, j]
    if (is.finite(val)) text(j, i, formatC(val, format = "f", digits = digits), font = 2)
  }
  box(); par(op)
}
# Grid heatmaps: each soil-water product + FCH4 + VPD
panels <- c(unname(grid_products), "normalized_Fch4", "VPD_F")
titles <- c(names(grid_products),
            sprintf("Normalized FCH4\nCV=%.0f%%", 100 * grid_cv("normalized_Fch4")),
            sprintf("VPD (hPa)\nCV=%.0f%%", 100 * grid_cv("VPD_F")))
digs   <- c(rep(if (has_era5) 2 else 0, length(grid_products)), 1, 1)
# soil-water products get their CV in the title
titles[seq_along(grid_products)] <- sprintf("%s\nCV=%.1f%% -> invariant",
  names(grid_products), 100 * vapply(unname(grid_products), grid_cv, numeric(1)))
save_output_figure(function() {
  n <- length(panels); par(mfrow = c(1, n))
  for (k in seq_len(n)) heat(grids[[panels[k]]], titles[k],
                             digits = if (panels[k] == "SVWC") 0 else digs[k],
                             pal = if (grepl("Fch4", panels[k])) "Reds" else if (grepl("VPD", panels[k])) "Oranges" else "Blues")
}, out_rel("fig_compound_grid_soilwater.png"), analysis_dir,
   width = 620 * length(panels), height = 1000, res = 170)

# SITE-LEVEL agreement: per-site correlation of each gridded product with the
# measured in-situ soil water (the focus), + in-situ coverage.
save_output_figure(function() {
  layout(matrix(c(1, 1, 2), nrow = 1))
  sw <- site_wide %>% filter(is.finite(r_SVWC)) %>% arrange(r_SVWC)
  yy <- seq_len(nrow(sw))
  par(mar = c(4.5, 6, 3.5, 1))
  plot(sw$r_SVWC, yy, xlim = c(-1, 1), ylim = c(0.5, nrow(sw) + 0.5), yaxt = "n",
       pch = 19, col = "#4C78A8", xlab = "Correlation with in-situ SWC (per site)", ylab = "",
       main = "Site-level agreement:\ngridded vs measured soil water")
  axis(2, yy, sw$SITE_ID, las = 1, cex.axis = 0.8)
  segments(0, yy, sw$r_SVWC, yy, col = "#4C78A8")
  abline(v = c(0, 0.5), col = "grey65", lty = c(1, 2))
  leg <- sprintf("TerraClimate (median r=%.2f)", summary_r$median_r[summary_r$product == "SVWC"])
  cols <- "#4C78A8"; pchs <- 19
  if (has_era5 && "r_SVWC_ERA5" %in% names(sw)) {
    points(sw$r_SVWC_ERA5, yy, pch = 17, col = "#E45756")
    leg <- c(leg, sprintf("ERA5 (median r=%.2f)", summary_r$median_r[summary_r$product == "SVWC_ERA5"]))
    cols <- c(cols, "#E45756"); pchs <- c(pchs, 17)
  }
  legend("bottomleft", leg, pch = pchs, col = cols, bg = "white", cex = 0.8)
  par(mar = c(4.5, 4.5, 3.5, 1))
  cov2 <- coverage %>% mutate(grp = ifelse(has_insitu_SWC, "in-situ SWC", "no in-situ SWC")) %>% count(grp)
  barplot(setNames(cov2$n, cov2$grp), col = c("#54A24B", "#B0B0B0"), ylab = "N sites",
          main = "In-situ SWC coverage\n(gridded at all sites)")
}, out_rel("fig_site_level_agreement.png"), analysis_dir, width = 1900, height = 1100, res = 170)

message("Done. Outputs in outputs/soil_water_exploration/. ERA5 arm: ",
        if (has_era5) "included." else "absent (run 00 + rebuild 05/06).")
