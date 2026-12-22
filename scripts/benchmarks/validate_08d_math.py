"""Independent checks of the graphical data contracts, not execution of R code."""
import json
from pathlib import Path
import numpy as np
from scipy.stats import ecdf
rng=np.random.default_rng(82408)
counts={'pareto_scenarios':0,'candidates':0,'projected_front_points':0,'front_points_lost_by_recomputing_2d':0,'ecdf_scenarios':0,'finite_replicates':0,'max_ecdf_error':0.0}
for q in [2,3,4]:
    for _ in range(8):
        y=rng.integers(0,11,(200,q)).astype(float); active=rng.random(200)>.25
        u=y[active]; ids=np.flatnonzero(active)
        # independent full-dimensional pairwise dominance and incremental algorithm
        dominate=(u[:,None,:]>=u[None,:,:]).all(2)&(u[:,None,:]>u[None,:,:]).any(2)
        ref=ids[~dominate.any(0)]
        front=[]
        for i in ids:
            if any(np.all(y[j]>=y[i]) and np.any(y[j]>y[i]) for j in front): continue
            front=[j for j in front if not (np.all(y[i]>=y[j]) and np.any(y[i]>y[j]))]+[i]
        assert set(front)==set(ref)
        a=u[:,:2]; d=(a[:,None,:]>=a[None,:,:]).all(2)&(a[:,None,:]>a[None,:,:]).any(2)
        counts['front_points_lost_by_recomputing_2d']+=len(set(ref)-set(ids[~d.any(0)]))
        counts['pareto_scenarios']+=1; counts['candidates']+=len(y); counts['projected_front_points']+=len(ref)
for j in range(24):
    v=rng.choice([0.,.25,.5,.75,1.,np.nan],size=499)
    if j==0: v[:]=np.nan
    if j==1: v[:]=1
    s=np.sort(v[np.isfinite(v)])
    counts['ecdf_scenarios']+=1; counts['finite_replicates']+=len(s)
    if not len(s): continue
    x=np.unique(s); step=np.searchsorted(s,x,side='right')/len(s)
    ref=ecdf(s).cdf.evaluate(x)
    err=float(np.max(np.abs(step-ref))); counts['max_ecdf_error']=max(counts['max_ecdf_error'],err)
    assert err<1e-12
    assert step[-1]==1 and np.all(np.diff(step)>=0)
counts['status']='PASS_INDEPENDENT_CONTRACTS'; counts['R_runtime']='NOT_RUN'
print(json.dumps(counts,indent=2))
