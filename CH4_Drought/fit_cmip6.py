#!/usr/bin/env python3
# Pool per-(model,ssp,year,subset) sufficient stats -> alpha,beta with model-block bootstrap.
import glob, numpy as np, pandas as pd, sys
np.random.seed(7)
files = sorted(glob.glob("/tmp/suff/*.csv"))
D = pd.concat([pd.read_csv(f) for f in files], ignore_index=True)
models = sorted(D.model.unique())

def slope(sub):  # weighted OLS slope with intercept from summed sufficient stats
    Sw=sub.Sw.sum(); Swx=(sub.x*sub.Sw).sum(); Swy=sub.Swy.sum()
    Swxx=(sub.x**2*sub.Sw).sum(); Swxy=(sub.x*sub.Swy).sum(); Swyy=sub.Swyy.sum()
    den=Sw*Swxx-Swx**2
    if den<=0: return np.nan,np.nan
    b=(Sw*Swxy-Swx*Swy)/den; a=(Swy-b*Swx)/Sw
    ybar=Swy/Sw; sst=Swyy-Sw*ybar**2
    sse=Swyy-2*(a*Swy+b*Swxy)+a*a*Sw+2*a*b*Swx+b*b*Swxx
    return b, (1-sse/sst if sst>0 else np.nan)

def fit(df):
    bd,_=slope(df[df.subset=="dry"]); bw,_=slope(df[df.subset=="wet"]); ba,r2=slope(df[df.subset=="all"])
    return max(-bd,0), max(bw,0), ba, r2

alpha,beta,pooled,r2 = fit(D)
# per-model
pm=[]
for m in models:
    a,b,p,r=fit(D[D.model==m]); pm.append((m,a,b,p,r))
pmdf=pd.DataFrame(pm,columns=["model","alpha","beta","pooled","r2"])
# model-block bootstrap
B=2000; A=[];Bt=[]
for _ in range(B):
    ms=np.random.choice(models,len(models),replace=True)
    sub=pd.concat([D[D.model==m] for m in ms],ignore_index=True)
    a,b,_,_=fit(sub); A.append(a); Bt.append(b)
A=np.array(A);Bt=np.array(Bt)
def ci(v): return np.percentile(v,5),np.percentile(v,95),v.std()
al,ah,ase=ci(A); bl,bh,bse=ci(Bt)
print(f"MODELS ({len(models)}): {', '.join(models)}")
print(f"\nalpha (dry) = {alpha:.3f}   90% CI [{al:.3f}, {ah:.3f}]  SE {ase:.3f}")
print(f"beta  (wet) = {beta:.3f}   90% CI [{bl:.3f}, {bh:.3f}]  SE {bse:.3f}")
print(f"pooled dSPEI/dGWL = {pooled:.3f}  r2={r2:.4f}")
print(f"prescribed: alpha=0.15 beta=0.05")
print("\nper-model:"); print(pmdf.round(3).to_string(index=False))
pmdf.to_csv("/tmp/permodel_cmip6.csv",index=False)
pd.DataFrame(dict(alpha=[alpha],alpha_lo=[al],alpha_hi=[ah],alpha_se=[ase],
                  beta=[beta],beta_lo=[bl],beta_hi=[bh],beta_se=[bse],
                  pooled=[pooled],r2=[r2],n_models=[len(models)])).to_csv("/tmp/alphabeta_cmip6.csv",index=False)
