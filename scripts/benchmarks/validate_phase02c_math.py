"""Independent verification of partial-F identities and hierarchy contracts.
This tests mathematics in Python, not R implementation. No user data needed.
"""
import itertools, json, sys
from pathlib import Path
import numpy as np
from scipy.stats import f
rng=np.random.default_rng(20261210)
max_p=0.; max_ss=0.; comparisons=0; cases=0; hierarchy_cases=0
for k in [2,3]:
    names=[f'x{i}' for i in range(k)]
    parents={v:() for v in names}
    parents.update({f'{a}:{b}':(a,b) for a,b in itertools.combinations(names,2)})
    parents.update({f'{v}^2':(v,) for v in names})
    terms=list(parents)
    def valid(active,mode):
        for t in active:
            ps=parents[t]
            if ps and not (all(v in active for v in ps) if mode=='strong' or len(ps)==1 else any(v in active for v in ps)):
                return False
        return True
    for mode in ('strong','weak'):
        for bits in itertools.product([0,1],repeat=len(terms)):
            active={v for v,bit in zip(terms,bits) if bit}
            if not valid(active,mode): continue
            for t in active:
                left=active-{t}
                dependent=[u for u in left if t in parents[u]]
                # Independent eligibility expression: only dependent terms can block removal.
                allowed=not any(mode=='strong' or len(parents[u])==1 or not any(v in left for v in parents[u]) for u in dependent)
                assert allowed==valid(left,mode)
                hierarchy_cases+=1
    for j in range(12):
        n=50; x=rng.uniform(-1,1,(n,k)); block=(rng.integers(0,3,n))
        X=np.column_stack([np.ones(n),block==1,block==2,x,*[x[:,a]*x[:,b] for a,b in itertools.combinations(range(k),2)],x*x])
        y=X@rng.normal(size=X.shape[1])+rng.normal(size=n)
        beta=np.linalg.lstsq(X,y,rcond=None)[0]; residual=y-X@beta; rss=residual@residual; df=n-X.shape[1]
        cov=np.linalg.inv(X.T@X)*rss/df
        for col in range(3,X.shape[1]):
            Z=np.delete(X,col,axis=1); e=y-Z@np.linalg.lstsq(Z,y,rcond=None)[0]; delta=e@e-rss
            direct=beta[col]**2/cov[col,col]; partial=max(0,delta)/(rss/df)
            max_ss=max(max_ss,abs(direct-partial)); max_p=max(max_p,abs(f.sf(partial,1,df)-f.sf(direct,1,df))); comparisons+=1
        cases+=1
assert max_p<1e-9 and max_ss<1e-8
# Check the numerical-exact rule used in the proposed R contract.
x=np.array(list(itertools.product([-1.,0.,1.],repeat=2))*3)
X=np.column_stack([np.ones(len(x)),x,x[:,0]*x[:,1],x*x])
status=[]
for y in [np.full(len(x),5.),5+x[:,0]-x[:,1]**2,5+x[:,0]-x[:,1]**2+rng.normal(0,.1,len(x))]:
    e=y-X@np.linalg.lstsq(X,y,rcond=None)[0]
    status.append('constant_response' if np.all(y==y[0]) else 'numerically_exact' if np.max(abs(e))<=100*np.finfo(float).eps*np.max(abs(y)) else 'regular')
assert status==['constant_response','numerically_exact','regular']
out=dict(simulated_scenarios=cases,partial_F_comparisons=comparisons,max_abs_F_difference=max_ss,max_abs_p_difference=max_p,hierarchy_removal_checks=hierarchy_cases,degenerate_status=status,R_runtime='NOT RUN')
Path(sys.argv[1]).write_text(json.dumps(out,indent=2)+'\n'); print(json.dumps(out,indent=2))
