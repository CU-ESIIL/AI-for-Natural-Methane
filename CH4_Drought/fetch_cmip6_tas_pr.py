#!/usr/bin/env python3
"""
fetch_cmip6_tas_pr.py
=====================
Download the CMIP6 monthly `tas` + `pr` needed to calibrate the moisture
sensitivities alpha/beta (see 19e_CalibrateMoistureSensitivities_CMIP6.R and
CMIP6_moisture_sensitivity_setup.md), using the Copernicus CDS "projections-cmip6"
dataset -- the same ESGF-WPS pathway that produced the existing CESM2 files under
CLIMATE/Projection 2023 to 2049/.

For every (model x experiment x variable) it retrieves a zip of CMOR-named NetCDF
(e.g. tas_Amon_CESM2_ssp585_r*i*p*f*_gn_*.nc) and unzips it into
CMIP6_SITE_DIR, which is exactly the layout 19e's reader expects. historical is
included (required for the SPEI 1985-2014 reference and the 1850-1900 GWL baseline).

PREREQUISITES
-------------
  pip install cdsapi
  # CDS account + ~/.cdsapirc with your url + key (https://cds.climate.copernicus.eu).
  # The current CDS ("CDS-Beta") url is https://cds.climate.copernicus.eu/api
  # If your ~/.cdsapirc still points at the legacy .../api/v2 url, update it.

USAGE
-----
  python fetch_cmip6_tas_pr.py                 # download everything below
  python fetch_cmip6_tas_pr.py --source esgf  # public ESGF fallback if CDS auth fails
  python fetch_cmip6_tas_pr.py --models cesm2 ukesm1_0_ll   # subset
  python fetch_cmip6_tas_pr.py --dry-run       # just print the request plan
  python fetch_cmip6_tas_pr.py --dest /path/to/CMIP6/site_extractions

NOTES
-----
* Not every (model, experiment, variable) exists on CDS; missing combos are logged
  and skipped, not fatal. The run writes a manifest CSV of successes/failures.
* CDS returns whatever ensemble member it has for each model; 19e treats each model
  as one replicate, so one member per model is what we want.
* Re-running skips combos whose .nc already exist in --dest (idempotent).
"""

import argparse, os, sys, zipfile, glob, csv, tempfile, traceback, json, ssl, subprocess, re
from datetime import datetime
from urllib.parse import urlencode
from urllib.request import urlopen

# ---- configuration (edit here) --------------------------------------------------
DEFAULT_DEST = "/Volumes/MaloneLab/Research/Natural_CH4_CO2/CMIP6/site_extractions"

# CDS model tokens (lowercase/underscored). ~10 models -> the spread becomes the
# alpha/beta uncertainty. Trim/extend freely; unavailable ones are skipped.
MODELS = [
    "cesm2", "ukesm1_0_ll", "mpi_esm1_2_lr", "gfdl_esm4", "ipsl_cm6a_lr",
    "miroc6", "access_esm1_5", "ec_earth3", "noresm2_lm", "canesm5",
]

# variable label -> CDS variable name
VARIABLES = {
    "tas": "near_surface_air_temperature",
    "pr":  "precipitation",
}

# experiment label -> (CDS experiment token, first_year, last_year)
EXPERIMENTS = {
    "historical": ("historical", 1850, 2014),
    "ssp126":     ("ssp1_2_6",   2015, 2100),
    "ssp245":     ("ssp2_4_5",   2015, 2100),
    "ssp370":     ("ssp3_7_0",   2015, 2100),
    "ssp585":     ("ssp5_8_5",   2015, 2100),
}

CMOR_EXPERIMENT_ALIASES = {
    "historical": ("historical",),
    "ssp1_2_6": ("ssp126", "ssp1_2_6"),
    "ssp2_4_5": ("ssp245", "ssp2_4_5"),
    "ssp3_7_0": ("ssp370", "ssp3_7_0"),
    "ssp5_8_5": ("ssp585", "ssp5_8_5"),
}

MONTHS = [f"{m:02d}" for m in range(1, 13)]
CDS_DATASET = "projections-cmip6"
ESGF_SEARCH_URL = "https://esgf-node.llnl.gov/esg-search/search/"
ESGF_SSL_CONTEXT = ssl._create_unverified_context()

ESGF_MODELS = {
    "cesm2": "CESM2",
    "ukesm1_0_ll": "UKESM1-0-LL",
    "mpi_esm1_2_lr": "MPI-ESM1-2-LR",
    "gfdl_esm4": "GFDL-ESM4",
    "ipsl_cm6a_lr": "IPSL-CM6A-LR",
    "miroc6": "MIROC6",
    "access_esm1_5": "ACCESS-ESM1-5",
    "ec_earth3": "EC-Earth3",
    "noresm2_lm": "NorESM2-LM",
    "canesm5": "CanESM5",
}

ESGF_EXPERIMENTS = {
    "historical": "historical",
    "ssp126": "ssp126",
    "ssp245": "ssp245",
    "ssp370": "ssp370",
    "ssp585": "ssp585",
}
ESGF_SKIP_MIRRORS = ("esgf-data04.diasjp.net",)


def years(a, b):
    return [str(y) for y in range(a, b + 1)]


def already_have(dest, var, exp_token, model):
    # CMOR files look like:  <var>_Amon_<MODEL>_<exp>_<member>_<grid>_<time>.nc
    # model token in filenames is the CMOR name (e.g. CESM2); match case-insensitively
    hits = []
    for exp_alias in CMOR_EXPERIMENT_ALIASES.get(exp_token, (exp_token,)):
        pat = os.path.join(dest, f"{var}_*{exp_alias}_*.nc")
        hits.extend(glob.glob(pat))
    hits = [f for f in sorted(set(hits)) if model.replace("_", "").lower() in
            os.path.basename(f).replace("-", "").replace("_", "").lower()]
    return hits


def esgf_source_id(model):
    return ESGF_MODELS.get(model, model)


def esgf_search(model, exp, var):
    exp_token = ESGF_EXPERIMENTS[exp]
    params = {
        "project": "CMIP6",
        "experiment_id": exp_token,
        "source_id": esgf_source_id(model),
        "variable_id": var,
        "table_id": "Amon",
        "frequency": "mon",
        "type": "File",
        "latest": "true",
        "format": "application/solr+json",
        "limit": "500",
    }
    url = ESGF_SEARCH_URL + "?" + urlencode(params)
    with urlopen(url, timeout=60, context=ESGF_SSL_CONTEXT) as r:
        data = json.load(r)
    return data.get("response", {}).get("docs", [])


def esgf_http_url(doc):
    for entry in doc.get("url", []):
        parts = entry.split("|")
        if len(parts) >= 3 and parts[1] == "application/netcdf" and parts[2] == "HTTPServer":
            return parts[0]
    return None


def cmor_group_from_name(filename):
    # <var>_Amon_<MODEL>_<experiment>_<member>_<grid>_<time>.nc
    parts = filename.split("_")
    if len(parts) < 7:
        return ("", "")
    return (parts[4], parts[5])


def time_range_from_name(filename):
    m = re.search(r"_(\d{6})-(\d{6})", filename)
    if not m:
        return (None, None)
    return (int(m.group(1)[:4]), int(m.group(2)[:4]))


def choose_esgf_group(docs, y0, y1):
    rows = []
    for doc in docs:
        url = esgf_http_url(doc)
        if not url:
            continue
        if any(host in url for host in ESGF_SKIP_MIRRORS):
            continue
        name = os.path.basename(url)
        member, grid = cmor_group_from_name(name)
        f0, f1 = time_range_from_name(name)
        if f0 is not None and (f0 > y1 or f1 < y0):
            continue
        if member:
            rows.append((member, grid, name, url))
    if not rows:
        return []
    groups = {}
    for member, grid, name, url in rows:
        bucket = groups.setdefault((member, grid), {})
        bucket.setdefault(name, []).append(url)
    keys = sorted(groups, key=lambda k: (k[0] != "r1i1p1f1", -len(groups[k]), k[0], k[1]))
    preferred = ("ucar.edu", "llnl.gov", "ornl.gov", "dkrz.de", "ipsl.fr")
    out = []
    for name, urls in sorted(groups[keys[0]].items()):
        urls = sorted(set(urls), key=lambda u: (
            next((i for i, p in enumerate(preferred) if p in u), len(preferred)),
            u,
        ))
        out.append((name, urls))
    return out


def download_url(urls, dest_path):
    tmp_path = dest_path + ".part"
    last_error = None
    for url in urls:
        cmd = [
            "curl", "-L", "--fail", "--retry", "2", "--connect-timeout", "20",
            "--speed-time", "45", "--speed-limit", "1024", "-C", "-",
            "-o", tmp_path, url,
        ]
        try:
            subprocess.run(cmd, check=True)
            os.replace(tmp_path, dest_path)
            return url
        except subprocess.CalledProcessError as e:
            last_error = e
            print(f"         mirror failed: {url}", flush=True)
    raise last_error


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--dest", default=DEFAULT_DEST)
    ap.add_argument("--source", choices=("cds", "esgf"), default="cds")
    ap.add_argument("--models", nargs="*", default=MODELS)
    ap.add_argument("--experiments", nargs="*", default=list(EXPERIMENTS.keys()))
    ap.add_argument("--variables", nargs="*", default=list(VARIABLES.keys()))
    ap.add_argument("--dry-run", action="store_true")
    ap.add_argument("--max-consecutive-forbidden", type=int, default=3,
                    help="stop after this many consecutive CDS 403 responses")
    args = ap.parse_args()

    os.makedirs(args.dest, exist_ok=True)
    plan = [(m, e, v) for m in args.models for e in args.experiments for v in args.variables]
    print(f"Planned retrievals: {len(plan)}  ->  {args.dest}")

    if not args.dry_run and args.source == "cds":
        try:
            import cdsapi
        except ImportError:
            sys.exit("cdsapi not installed:  pip install cdsapi  (and set up ~/.cdsapirc)")
        client = cdsapi.Client()

    manifest = []
    consecutive_forbidden = 0
    for model, exp, var in plan:
        exp_token, y0, y1 = EXPERIMENTS[exp]
        cds_var = VARIABLES[var]
        tag = f"{var}/{model}/{exp}"
        have = already_have(args.dest, var, exp_token, model)
        if args.source == "cds" and have:
            print(f"  [skip] {tag} (already have {len(have)} file[s])")
            manifest.append((var, model, exp, "skip-exists", have[0]))
            continue

        if args.source == "esgf":
            try:
                docs = esgf_search(model, exp, var)
                files = choose_esgf_group(docs, y0, y1)
                if not files:
                    print(f"  [FAIL] {tag}: no ESGF HTTPServer files found")
                    manifest.append((var, model, exp, "fail", "no ESGF HTTPServer files found"))
                    continue
                if args.dry_run:
                    print(f"  [plan] {tag}: {len(files)} ESGF file[s]")
                    for name, urls in files:
                        print(f"         {name} ({len(urls)} mirror[s])")
                    manifest.append((var, model, exp, "planned", ";".join(name for name, _ in files)))
                    continue
                got = []
                for name, urls in files:
                    out = os.path.join(args.dest, name)
                    if os.path.exists(out) and os.path.getsize(out) > 0:
                        print(f"  [skip] {name}")
                        got.append(name)
                        continue
                    print(f"  [get ] {name} ({len(urls)} mirror[s])", flush=True)
                    used_url = download_url(urls, out)
                    print(f"         from {used_url}", flush=True)
                    got.append(name)
                print(f"  [ok  ] {tag}: {len(got)} ESGF .nc file[s]")
                manifest.append((var, model, exp, "ok", ";".join(got)))
            except Exception as e:
                msg = str(e).splitlines()[0][:200]
                print(f"  [FAIL] {tag}: {msg}")
                manifest.append((var, model, exp, "fail", msg))
            continue

        request = {
            "download_format": "zip",
            "data_format": "netcdf",
            "temporal_resolution": "monthly",
            "experiment": exp_token,
            "level": "single_levels",
            "variable": cds_var,
            "model": model,
            "year": years(y0, y1),
            "month": MONTHS,
        }
        if args.dry_run:
            print(f"  [plan] {tag}: years {y0}-{y1}")
            manifest.append((var, model, exp, "planned", ""))
            continue

        try:
            with tempfile.TemporaryDirectory() as td:
                zpath = os.path.join(td, f"{var}_{model}_{exp}.zip")
                print(f"  [get ] {tag} ...", flush=True)
                client.retrieve(CDS_DATASET, request, zpath)
                with zipfile.ZipFile(zpath) as z:
                    ncs = [n for n in z.namelist() if n.endswith(".nc")]
                    for n in ncs:
                        z.extract(n, args.dest)
                print(f"  [ok  ] {tag}: {len(ncs)} .nc extracted")
                manifest.append((var, model, exp, "ok", ";".join(ncs)))
                consecutive_forbidden = 0
        except Exception as e:
            msg = str(e).splitlines()[0][:200]
            print(f"  [FAIL] {tag}: {msg}")
            manifest.append((var, model, exp, "fail", msg))
            if "403 Client Error: Forbidden" in msg:
                consecutive_forbidden += 1
                if consecutive_forbidden >= args.max_consecutive_forbidden:
                    print(
                        "\nStopping early after repeated CDS 403 Forbidden responses. "
                        "The request reached CDS, but this account is not authorized "
                        "to retrieve projections-cmip6 yet. Log in to CDS in a browser, "
                        "open the CMIP6 climate projections dataset, accept its terms "
                        "on the Download page, then rerun this script."
                    )
                    break
            else:
                consecutive_forbidden = 0

    if args.dry_run:
        print(f"\nDry run complete. {len(manifest)} retrievals planned; no files written.")
        return

    man_path = os.path.join(args.dest, f"_download_manifest_{datetime.now():%Y%m%d_%H%M}.csv")
    with open(man_path, "w", newline="") as f:
        w = csv.writer(f); w.writerow(["variable", "model", "experiment", "status", "detail"])
        w.writerows(manifest)
    ok = sum(1 for r in manifest if r[3] == "ok")
    print(f"\nDone. {ok}/{len(plan)} retrieved. Manifest: {man_path}")
    print("Next: run 19e_CalibrateMoistureSensitivities_CMIP6.R (or tell Claude to run it in the cloud).")


if __name__ == "__main__":
    main()
