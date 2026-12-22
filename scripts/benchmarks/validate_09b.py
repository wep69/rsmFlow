"""Independent Python pilot. Not execution of the R package or its RNG."""
import itertools as it, json, pathlib
import numpy as np, pandas as pd
from scipy.optimize import minimize
from scipy.stats import f
HERE=pathlib.Path(__file__).resolve().parent
rng=np.random.default_rng(20261210)

def design(k, kind):
    if kind=='bbd':
        x=[]
        for pair in it.combinations(range(k),2):
            for v in it.product([-1,1],repeat=2):
                z=np.zeros(k); z[list(pair)]=v; x.append(z)
        x=np.array(x)
    else:
        a=2**(k/4) if kind=='cci' else 1
        x=np.vstack([np.array(list(it.product([-1,1],repeat=k)))/a,np.eye(k),-np.eye(k)])
    return np.vstack([x,np.zeros((5,k))])

def matrix(x):
    return np.column_stack([np.ones(len(x)),x,*[x[:,i]*x[:,j] for i,j in it.combinations(range(x.shape[1]),2)],x*x])

def truth(k,typ):
    c=np.linspace(.25,-.25,k); a=np.linspace(.8,1.4,k)
    if typ=='sparse': c[0]=1
    if typ=='quartic': c[0]=1.4
    def mu(x):
        x=np.atleast_2d(x); d=x-c; q=d*d*a
        if typ=='sparse': loss=.7*(1-x[:,0])+q[:,1:].sum(1)
        elif typ=='coupled': loss=q.sum(1)+.5*(d[:,0]+d[:,1])**2
        elif typ=='quartic': loss=q.sum(1)+.35*(d**4).sum(1)+.2*d[:,0]**2*d[:,1]**2
        elif typ=='oscillatory': loss=q.sum(1)+.3*(1-np.cos(np.pi*d)).sum(1)
        return 10-loss
    return mu,np.clip(c,-1,1)

def candidates(k,X,G):
    inter=list(it.combinations(range(1,k+1),2)); parents={i:[] for i in range(1,k+1)}
    parents.update({k+1+i:list(p) for i,p in enumerate(inter)})
    parents.update({k+1+len(inter)+i:[i+1] for i in range(k)})
    out={}
    for mask in range(2**(X.shape[1]-1)):
        terms=tuple(i for i in parents if mask & (1<<(i-1)))
        if not all(set(parents[i])<=set(terms) for i in terms): continue
        cols=[0,*terms]; xx=X[:,cols]; inv=np.linalg.pinv(xx); assert np.linalg.matrix_rank(xx)==len(cols)
        h=np.einsum('ij,ji->i',xx,inv)
        out[terms]=(cols,xx,inv,h,G[:,cols])
    return out,parents

def box_max(beta,k):
    b=beta[1:k+1]; B=np.diag(beta[-k:]);
    for v,(i,j) in zip(beta[k+1:-k],it.combinations(range(k),2)): B[i,j]=B[j,i]=v/2
    best=None; val=-np.inf
    for face in it.product([-1,0,1],repeat=k):
        z=np.array(face,dtype=float); free=np.flatnonzero(z==0); fixed=np.flatnonzero(z!=0)
        if len(free):
            A=2*B[np.ix_(free,free)]; rhs=b[free]+2*B[np.ix_(free,fixed)]@z[fixed]
            if np.linalg.matrix_rank(A)<len(free): continue
            z[free]=np.linalg.solve(A,-rhs)
            if np.max(np.abs(z))>1+1e-9: continue
            z=np.clip(z,-1,1)
        v=beta[0]+b@z+z@B@z
        if v>val: best,val=z.copy(),v
    return best,val

def scores(y,C,parents):
    n=len(y); out={}
    for terms,(cols,X,inv,h,G) in C.items():
        b=inv@y; e=y-X@b; rss=e@e; p=len(b); kk=p+1
        aic=n*np.log(rss/n)+2*kk # omitted common constant
        out[terms]=(rss,b,aic,aic+2*kk*(kk+1)/(n-kk-1) if n>kk+1 else np.inf,n*np.log(rss/n)+kk*np.log(n),np.sum((e/(1-h))**2) if np.all(1-h>np.sqrt(np.finfo(float).eps)) else np.inf)
    full=tuple(parents); active=full
    while active:
        removable=[t for t in active if not any(t in parents[z] for z in active)]
        if not removable: break
        rss=out[active][0]; pairs=[]
        for t in removable:
            red=tuple(v for v in active if v!=t); F=max(0,out[red][0]-rss)/(rss/(n-len(active)-1)); pairs.append((f.sf(F,1,n-len(active)-1),red))
        p,red=max(pairs,key=lambda t:t[0]);
        if p<=.05: break
        active=red
    chosen={'fixed':full,'partial_F':active}
    for method,i in [('AIC',2),('AICc',3),('BIC',4),('PRESS',5)]:
        chosen[method]=min(out,key=lambda t:(out[t][i],len(t),t))
    return chosen,out

rows=[]; check=[]; n_models=0; max_grid_excess=0.; max_opt_diff=0.; max_ols_diff=0.; scenario=80
for k,typ in it.product([2,3],['sparse','coupled','quartic','oscillatory']):
    mu,z=truth(k,typ); value=mu(z)[0]; grid=np.array(list(it.product(np.linspace(-1,1,25),repeat=k)))
    max_grid_excess=max(max_grid_excess,float(mu(grid).max()-value))
    for s in [np.zeros(k),*rng.uniform(-1,1,(8,k))]:
        o=minimize(lambda x:-mu(x)[0],s,bounds=[(-1,1)]*k,method='L-BFGS-B')
        if o.success: max_opt_diff=max(max_opt_diff,max(0.,float(-o.fun-value)))
    check.append({'k':k,'truth_type':typ,'maximum':z.tolist(),'value':float(value)})
for k,kind in [(2,'ccf'),(2,'cci'),(3,'ccf'),(3,'cci'),(3,'bbd')]:
    x=design(k,kind); X=matrix(x); grid=np.array(list(it.product(np.linspace(-1,1,9),repeat=k))); G=matrix(grid); C,parents=candidates(k,X,G)
    for typ,sigma,het in it.product(['sparse','coupled','quartic','oscillatory'],[.1,.3],[False,True]):
        scenario+=1; mu,z=truth(k,typ); m=mu(x); g=mu(grid); true_val=mu(z)[0]
        for rep in range(1,11):
            y=m+rng.normal(size=len(x))*sigma*(np.exp(.5*x[:,0]) if het else 1)
            chosen,sc=scores(y,C,parents); n_models+=len(C)
            for method,terms in chosen.items():
                cols,xx,inv,h,GG=C[terms]; beta=np.zeros(X.shape[1]); beta[cols]=sc[terms][1]
                ref=np.linalg.lstsq(xx,y,rcond=None)[0]; max_ols_diff=max(max_ols_diff,float(np.max(np.abs(GG@ref-G@beta))))
                pred=G@beta; opt,_=box_max(beta,k); e=pred-g; regret=true_val-mu(opt)[0]; assert regret>=-1e-9
                rows.append(dict(scenario=scenario,k=k,design=kind,truth_type=typ,sigma=sigma,heteroscedastic=het,replicate=rep,method=method,rank=len(cols),n_train=len(y),grid_rmse=np.sqrt(np.mean(e*e)),grid_mae=np.mean(abs(e)),grid_bias=np.mean(e),optimum_distance=np.linalg.norm(opt-z),regret=max(0,regret)))
a=pd.DataFrame(rows); a.to_csv(HERE/'python_pilot.csv',index=False)
s=a.groupby(['truth_type','method']).agg(n=('grid_rmse','size'),mean_rmse=('grid_rmse','mean'),mean_regret=('regret','mean'),mean_rank=('rank','mean')).reset_index(); s.to_csv(HERE/'python_pilot_summary.csv',index=False)
# Pair contrasts within scenario, not pooled MCSE across heterogeneous scenarios.
ref=a[a.method=='fixed'][['scenario','replicate','grid_rmse','regret']]; d=a[a.method!='fixed'].merge(ref,on=['scenario','replicate'],suffixes=('','_ref'),validate='many_to_one')
for nm in ['grid_rmse','regret']: d[nm+'_delta']=d[nm]-d[nm+'_ref']
p=d.groupby(['scenario','method']).agg(n=('grid_rmse_delta','size'),rmse_difference=('grid_rmse_delta','mean'),rmse_mcse=('grid_rmse_delta',lambda v:v.std(ddof=1)/np.sqrt(len(v))),regret_difference=('regret_delta','mean'),regret_mcse=('regret_delta',lambda v:v.std(ddof=1)/np.sqrt(len(v)))).reset_index();p.to_csv(HERE/'python_paired.csv',index=False)
assert max_grid_excess<1e-9 and max_opt_diff<1e-8 and max_ols_diff<1e-9
out=dict(scenarios=int(a.scenario.nunique()),datasets=int(a[['scenario','replicate']].drop_duplicates().shape[0]),method_results=len(a),candidate_fits=n_models,analytic_truths=check,max_grid_excess=max_grid_excess,max_numerical_optimum_excess=max_opt_diff,max_prediction_difference=max_ols_diff,paired_summary_rows=len(p),note='Independent Python pilot, 10 datasets per scenario; distinct RNG from R. Not R package execution. No scientific superiority inference.')
(HERE/'math_validation.json').write_text(json.dumps(out,indent=2)+'\n');print(json.dumps(out,indent=2));print(s.to_string(index=False))
