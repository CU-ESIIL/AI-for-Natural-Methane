#!/usr/bin/env python3
# Reduce one CMIP6 model's ssp245+ssp585 tas/pr to per-(model,ssp,year,subset)
# sufficient statistics for the SPEI-vs-GWL slope. SSP-only, ref = 2015-2044.
import sys, glob, os, numpy as np, xarray as xr, pandas as pd, warnings
warnings.filterwarnings("ignore")

UP = "/mnt/user-data/uploads/MaloneLab/Research/Natural_CH4_CO2/CMIP6/site_extractions"
SSPS = ["ssp245", "ssp585"]
REF0, REF1 = 2015, 2044
os.makedirs("/tmp/suff", exist_ok=True)

m = np.load("/tmp/wetmask.npz")
clat, clon360, wcell = m["cell_lat"], m["cell_lon360"], m["w_cell"]
phi = np.deg2rad(clat)

def daylength_matrix():
    # mean daylight hours per cell per month (noleap mid-month doy)
    doy = np.array([15,45,74,105,135,162,198,228,258,288,318,344])
    dec = 0.409*np.sin(2*np.pi/365*doy - 1.39)         # (12,)
    N = np.empty((clat.size,12))
    for k in range(12):
        ha = np.arccos(np.clip(-np.tan(phi)*np.tan(dec[k]), -1, 1))
        N[:,k] = 24/np.pi*ha
    return N
NLIGHT = daylength_matrix()

def open_var(model, ssp, var):
    fs = sorted(glob.glob(f"{UP}/{var}_Amon_{model}_{ssp}_*.nc"))
    if not fs: return None
    das = []
    for f in fs:
        d = xr.open_dataset(f, decode_times=xr.coders.CFDatetimeCoder(use_cftime=True))
        das.append(d[var])
    da = xr.concat(das, dim="time") if len(das) > 1 else das[0]
    da = da.sortby("time")
    # drop duplicate/overlapping time steps (some models ship overlapping chunks)
    _, idx = np.unique(da["time"].values, return_index=True)
    da = da.isel(time=np.sort(idx))
    return da

def sample_cells(da):
    # advanced nearest-neighbour selection at wetland cells -> (time, cell)
    lon_name = "lon";
    xi = xr.DataArray(clon360, dims="cell"); yi = xr.DataArray(clat, dims="cell")
    return da.sel(lat=yi, lon=xi, method="nearest").load()

def reduce_model(model):
    rows = []
    for ssp in SSPS:
        tas = open_var(model, ssp, "tas"); pr = open_var(model, ssp, "pr")
        if tas is None or pr is None:
            print(f"  {model} {ssp}: missing tas/pr"); continue
        # align time
        tas, pr = xr.align(tas, pr, join="inner")
        yr = tas["time"].dt.year.values
        mo = tas["time"].dt.month.values
        dim = tas["time"].dt.days_in_month.values.astype(float)
        # global-mean tas (cos-lat weighted) -> GWL(year)
        wlat = np.cos(np.deg2rad(tas["lat"].values))
        gm = tas.weighted(xr.DataArray(wlat, dims="lat")).mean(("lat","lon")).values - 273.15
        gann = pd.Series(gm, index=yr).groupby(level=0).mean()
        gwl = gann - gann.loc[REF0:REF1].mean()          # anomaly vs 2015-2044 (offset irrelevant to slope)
        # sample at wetland cells
        Tc = sample_cells(tas).values - 273.15            # (time, cell)
        P  = sample_cells(pr).values                       # kg m-2 s-1
        Pmm = P * 86400.0 * dim[:,None]                    # mm/month
        # Thornthwaite PET
        refm = (yr>=REF0)&(yr<=REF1)
        Tclim = np.full((clat.size,12), np.nan)
        for k in range(12):
            sel = refm & (mo==k+1)
            if sel.any(): Tclim[:,k] = np.nanmean(Tc[sel,:],axis=0)
        Ipos = np.clip(Tclim,0,None)
        I = np.nansum((Ipos/5.0)**1.514, axis=1)           # (cell,)
        a = 6.75e-7*I**3 - 7.71e-5*I**2 + 1.792e-2*I + 0.49239
        Ig = np.where(I>0, I, np.nan)[None,:]          # (1,C)
        aa = a[None,:]                                   # (1,C)
        with np.errstate(invalid="ignore", divide="ignore"):
            un = np.where(Tc<=0, 0.0,
                 np.where(Tc<26.5, 16.0*(10.0*np.clip(Tc,0,None)/Ig)**aa,
                          -415.85 + 32.24*Tc - 0.43*Tc**2))
        un = np.where(np.isfinite(un), un, 0.0)
        Nlt = NLIGHT[:, mo-1].T                          # (T,C)
        PET = un * (Nlt/12.0) * (dim[:,None]/30.0)
        D = Pmm - PET
        # standardize per cell-month vs ref -> SPEI
        SPEI = np.full_like(D, np.nan)
        for k in range(12):
            cm = (mo==k+1); rr = cm & refm
            if rr.sum()>=5:
                mu = np.nanmean(D[rr,:],axis=0); sd = np.nanstd(D[rr,:],axis=0)
                sd = np.where(sd>0, sd, np.nan)
                SPEI[cm,:] = (D[cm,:]-mu)/sd
        # per-year sufficient stats (x constant within year); subsets all/dry/wet
        for y in np.unique(yr):
            ty = np.where(yr==y)[0]
            x = float(gwl.loc[y])
            sp = SPEI[ty,:].ravel()
            wr = np.repeat(wcell, len(ty))               # weight per cell-month
            good = np.isfinite(sp) & np.isfinite(wr)
            sp, wr = sp[good], wr[good]
            for name, msk in (("all", np.ones(sp.size,bool)), ("dry", sp<0), ("wet", sp>=0)):
                s=sp[msk]; ww=wr[msk]
                if s.size<3: continue
                rows.append(dict(model=model, ssp=ssp, year=int(y), subset=name, x=x,
                                 Sw=ww.sum(), Swy=(ww*s).sum(), Swyy=(ww*s*s).sum(), n=s.size))
        print(f"  {model} {ssp}: GWL {gwl.min():+.2f}..{gwl.max():+.2f} C, years {yr.min()}-{yr.max()}")
    df = pd.DataFrame(rows)
    df.to_csv(f"/tmp/suff/{model}.csv", index=False)
    print(f"  wrote /tmp/suff/{model}.csv ({len(df)} rows)")
    return df

if __name__ == "__main__":
    for model in sys.argv[1:]:
        print("MODEL", model); reduce_model(model)
