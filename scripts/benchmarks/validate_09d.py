"""Independent fixed-quadratic coverage pilot, not R execution."""
import itertools as it, json, sys
from pathlib import Path
import numpy as np
import pandas as pd
from scipy.optimize import minimize
out=Path(sys.argv[1]); out.mkdir(parents=True,exist_ok=True)
rng=np.random.default_rng(20261210); B=199; M=40; price=2.; cost=.4

def basis(x):
    x=np.asarray(x); k=x.shape[-1]
    return np.concatenate([np.ones((*x.shape[:-1],1)),x,x*x,np.stack([x[...,i]*x[...,j] for i,j in it.combinations(range(k),2)],axis=-1)],axis=-1)

def opt(b,k):
    b=np.atleast_2d(b); n=len(b); g=b[:,1:1+k]; H=np.zeros((n,k,k)); H[:,np.arange(k),np.arange(k)]=2*b[:,1+k:1+2*k]
    for l,(i,j) in enumerate(it.combinations(range(k),2)): H[:,i,j]=H[:,j,i]=b[:,1+2*k+l]
    best=np.full(n,-np.inf); zbest=np.zeros((n,k))
    for face in it.product((-1,0,1),repeat=k):
        z=np.broadcast_to(face,(n,k)).astype(float).copy(); free=np.flatnonzero(np.array(face)==0); fixed=np.flatnonzero(np.array(face)!=0)
        ok=np.ones(n,dtype=bool)
        if len(free):
            rhs=-g[:,free].copy()
            if len(fixed): rhs-=np.einsum('nij,nj->ni',H[:,free][:,:,fixed],z[:,fixed])
            A=H[:,free][:,:,free]; ok=np.abs(np.linalg.det(A))>1e-12
            if np.any(ok): z[np.ix_(ok,free)]=np.linalg.solve(A[ok],rhs[ok,:,None])[...,0]
            ok &= (np.abs(z)<=1+1e-9).all(axis=1)
        z=np.clip(z,-1,1); val=np.einsum('np,np->n',basis(z),b); better=ok&(val>best); best[better]=val[better]; zbest[better]=z[better]
    return zbest,best

def stats(b,k):
    t,tv=opt(b,k); ec=price*b.copy(); ec[:,0]-=cost*k; ec[:,1:1+k]-=cost
    e,ev=opt(ec,k); return np.column_stack([t,tv,e,ev])

rows=[]; refs=[]; max_err=0.; max_truth=0.; nboot=0
for k in (2,3):
    X=np.vstack([list(it.product((-1,1),repeat=k)),np.eye(k),-np.eye(k),np.zeros((5,k))]); D=basis(X); P=np.linalg.pinv(D); h=np.einsum('ij,ji->i',D,P); df=len(X)-D.shape[1]
    for geom,sigma,hetero in it.product(('interior','boundary','external','saddle'),(.1,.3),(False,True)):
        a=np.linspace(.8,1.4,k); c=np.linspace(.25,-.25,k)
        if geom=='boundary': c[0]=1
        if geom=='external': c[0]=1.4
        if geom=='saddle': a[-1]*=-1; c[-1]=-.2
        coef=np.r_[10-np.sum(a*c*c),2*a*c,-a,np.zeros(k*(k-1)//2)]
        true=stats(coef[None,:],k)[0]
        def analytical(economic):
            z=[]
            for aa,cc in zip(a,c):
                q=[-1.,1.]; pp=price if economic else 1; cs=cost if economic else 0
                if aa>0: q.append(np.clip(cc-cs/(2*pp*aa),-1,1))
                z.append(max(q,key=lambda u:-pp*aa*(u-cc)**2-cs*(u+1)))
            z=np.array(z); val=10-np.sum(a*(z-c)**2)
            return np.r_[z, price*val-cost*np.sum(z+1) if economic else val]
        max_truth=max(max_truth,np.max(np.abs(true-np.r_[analytical(False),analytical(True)])))
        Y=D@coef+rng.normal(size=(M,len(X)))*sigma*(np.exp(.5*X[:,0]) if hetero else 1)
        beta=Y@P.T; mu=beta@D.T; res=Y-mu; sd=np.sqrt(np.sum(res**2,axis=1)/df); adj=res/np.sqrt(1-h); adj-=adj.mean(axis=1,keepdims=True)
        estimate=stats(beta,k)
        for economic in (False,True):
            b=beta[0].copy(); ix=k+1 if economic else 0
            if economic: b*=price; b[0]-=cost*k; b[1:k+1]-=cost
            scores=[-minimize(lambda z: -float(basis(z)@b),x,bounds=[(-1,1)]*k,method='L-BFGS-B',options={'ftol':1e-13,'gtol':1e-9}).fun for x in np.vstack([np.zeros((1,k)),list(it.product((-1,1),repeat=k))])]
            max_err=max(max_err,abs(max(scores)-estimate[0,ix+k]))
        for method in ('residual','parametric'):
            if method=='residual': err=np.take_along_axis(adj[:,None,:],rng.integers(len(X),size=(M,B,len(X))),axis=2)
            else: err=rng.normal(size=(M,B,len(X)))*sd[:,None,None]
            beta_star=(mu[:,None,:]+err)@P.T; sims=stats(beta_star.reshape(-1,len(coef)),k).reshape(M,B,-1); nboot+=M*B
            lo,hi=np.quantile(sims,[.025,.975],axis=1,method='weibull'); eps=np.r_[np.repeat(1e-10,k),0,np.repeat(1e-10,k),0]; cover=(lo-eps<=true)&(true<=hi+eps); widths=hi-lo
            names=[f'technical_x{i+1}' for i in range(k)]+['technical_value']+[f'economic_x{i+1}' for i in range(k)]+['economic_profit']
            for j,name in enumerate(names):
                for m in range(M):
                    rows.append(dict(k=k,geometry=geom,sigma=sigma,heteroscedastic=hetero,replicate=m+1,method=method,statistic=name,truth=true[j],estimate=estimate[m,j],lower=lo[m,j],upper=hi[m,j],covered=bool(cover[m,j]),width=widths[m,j],bootstrap_sd=sims[m,:,j].std(ddof=1),boundary_mass=np.mean(np.abs(sims[m,:,j])>=1-1e-8) if '_x' in name else np.nan))
        refs.append(dict(k=k,geometry=geom,sigma=sigma,heteroscedastic=hetero,n=len(X),rank=np.linalg.matrix_rank(D)))
d=pd.DataFrame(rows); d.to_csv(out/'python_coverage_raw.csv',index=False)
g=d.groupby(['k','geometry','sigma','heteroscedastic','method','statistic'],as_index=False).agg(requested=('covered','size'),coverage=('covered','mean'),mean_width=('width','mean'),mean_boundary_mass=('boundary_mass','mean'))
g['mcse']=np.sqrt(g.coverage*(1-g.coverage)/g.requested); g.to_csv(out/'python_coverage_summary.csv',index=False)
d['target']=np.where(d.statistic.str.contains('_x'),'coordinate','value'); tab=d.groupby(['geometry','method','target'],as_index=False).agg(coverage=('covered','mean'),mean_width=('width','mean')); tab.to_csv(out/'python_coverage_geometry.csv',index=False)
result=dict(scenarios=len(refs),datasets=len(refs)*M,bootstrap_replicates=nboot,intervals=len(d),max_truth_error=float(max_truth),max_multistart_error=float(max_err),all_designs_full_rank=all(r['rank']==1+2*r['k']+r['k']*(r['k']-1)//2 for r in refs),nominal=.95,B=B,M=M)
assert max_truth<1e-9 and max_err<1e-7 and result['all_designs_full_rank']
(out/'math_validation.json').write_text(json.dumps(result,indent=2)); print(json.dumps(result,indent=2)); print(tab.to_string(index=False))
