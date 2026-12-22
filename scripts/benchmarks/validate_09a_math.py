"""Independent mathematical check. Does not execute R or validate RNG parity."""
from itertools import product, combinations
import numpy as np
import json
from pathlib import Path
rng=np.random.default_rng(20261210)
def matrix(x):
    return np.column_stack([np.ones(len(x)),x,x*x,*[x[:,i]*x[:,j] for i,j in combinations(range(x.shape[1]),2)]])
def design(k,typ):
    if typ=='bbd':
        rows=[]
        for i,j in combinations(range(k),2):
            for a,b in product([-1,1],repeat=2):
                z=np.zeros(k);z[i]=a;z[j]=b;rows.append(z)
        x=np.array(rows)
    else:
        alpha=1 if typ=='ccf' else 2**(k/4)
        x=np.vstack([np.array(list(product([-1.,1.],repeat=k))),alpha*np.eye(k),-alpha*np.eye(k)])/alpha
    return np.vstack([x,np.zeros((5,k))])
max_gap=0.; max_grid_excess=0.; max_prediction_gap=0.; max_metric_gap=0.; total_grid=0; scenarios=0; rank_records=[]; unique_truths=0; random_comparisons=0
for k,typ in [(2,'ccf'),(2,'cci'),(3,'ccf'),(3,'cci'),(3,'bbd')]:
    x=design(k,typ); X=matrix(x);rank=np.linalg.matrix_rank(X);assert rank==X.shape[1]
    rank_records.append(dict(k=k,design=typ,n=len(x),rank=int(rank),residual_df=int(len(x)-rank)))
    grid=np.array(list(product(np.linspace(-1,1,9),repeat=k)));G=matrix(grid)
    for geometry in ['interior','boundary','external','saddle']:
        a=np.linspace(.8,1.4,k);c=np.linspace(.25,-.25,k)
        if geometry=='boundary':c[0]=1
        if geometry=='external':c[0]=1.4
        if geometry=='saddle':a[-1]*=-1;c[-1]=-.2
        mu=lambda v:10-np.sum(a*(v-c)**2,axis=-1)
        z=np.clip(c,-1,1);z[a<0]=np.where(c[a<0]<0,1,-1);value=mu(z)
        # Independent finite candidates: all boundary and stationary coordinates, evaluated directly.
        candidate=np.array(list(product(*[[-1.,1.]+([c[i]] if -1<c[i]<1 else []) for i in range(k)])))
        vmax=mu(candidate).max(); max_gap=max(max_gap,abs(value-vmax));unique_truths+=1
        max_grid_excess=max(max_grid_excess,mu(grid).max()-value)
        for sigma,hetero in product([.1,.3],[False,True]):
            scenarios+=1;total_grid+=len(grid)
            s=sigma*np.exp(.5*x[:,0]) if hetero else sigma
            y=mu(x)+rng.normal(size=len(x))*s
            b=np.linalg.lstsq(X,y,rcond=None)[0]; q,r=np.linalg.qr(X,mode='reduced');b2=np.linalg.solve(r,q.T@y)
            p=G@b;p2=G@b2;max_prediction_gap=max(max_prediction_gap,np.max(np.abs(p-p2)))
            e=p-mu(grid); e2=p2-mu(grid)
            metrics=lambda e:np.array([np.sqrt(np.mean(e**2)),np.mean(np.abs(e)),np.mean(e)])
            max_metric_gap=max(max_metric_gap,np.max(np.abs(metrics(e)-metrics(e2))))
            pts=rng.uniform(-1,1,(200,k));assert np.all(value-mu(pts)>=-1e-12); random_comparisons+=len(pts)
assert scenarios==80
assert max(max_gap,max_grid_excess,max_prediction_gap,max_metric_gap)<1e-9
# Exact constructed example of conditional performance and all-task failure rate.
v=np.array([1.,3.]);assert np.isclose(v.mean(),2) and np.isclose(v.std(ddof=1)/np.sqrt(len(v)),1)
rate=1/3; assert np.isclose(np.sqrt(rate*(1-rate)/3),np.sqrt(2/27))
out=dict(scenarios=scenarios,geometry_design_pairs=unique_truths,grid_evaluations=total_grid,random_regret_checks=random_comparisons,full_rank_designs=rank_records,max_analytic_maximum_gap=float(max_gap),max_grid_excess=float(max_grid_excess),max_ols_prediction_gap=float(max_prediction_gap),max_metric_gap=float(max_metric_gap),mcse_fixture='PASS',tolerance=1e-9,R_runtime='NOT RUN',note='Independent Python verification of mathematical definitions; no R API execution or benchmark performance ranking.')
Path(__file__).with_name('math_validation.json').write_text(json.dumps(out,indent=2)+'\n');print(json.dumps(out,indent=2))
