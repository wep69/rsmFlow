"""Independent numerical comparison of the mathematics, NOT execution of R."""
import itertools, json, sys, warnings
from pathlib import Path
import numpy as np
from scipy.optimize import brentq, minimize, differential_evolution
EPS=np.finfo(float).eps
TOL=1e-8
rng=np.random.default_rng(41226)

def sphere(B,g):
    k=len(g)
    if k==1: return [np.array([-1.]),np.array([1.])]
    sc=max(np.max(np.abs(B)),np.max(np.abs(g)))
    if sc==0:return list(np.eye(k))
    l,V=np.linalg.eigh(B/sc); a=V.T@(g/sc)/2
    et=64*EPS*max(1,max(abs(l)))
    groups=np.split(np.arange(k),np.where(np.abs(np.diff(l))>et)[0]+1)
    for j in groups:l[j]=np.mean(l[j])
    active=abs(a)>et;a[~active]=0
    poles=np.unique(l[active]); roots=[]; out=[]
    def fun(t):return np.sum((a[active]/(t-l[active]))**2)-1
    def der(t):return -2*np.sum(a[active]**2/(t-l[active])**3)
    def rb(lo,hi):
        if lo>=hi:return
        fl,fh=fun(lo),fun(hi)
        if abs(fl)<=TOL**2:roots.append(lo)
        if abs(fh)<=TOL**2:roots.append(hi)
        if np.sign(fl)!=np.sign(fh):roots.append(brentq(fun,lo,hi,xtol=4*EPS))
    def add(u):
        if np.all(np.isfinite(u)) and abs(u@u-1)<=10*TOL:out.append(u/np.linalg.norm(u))
    if len(poles):
        outer=max(abs(l))+np.linalg.norm(a)+1; delta=8*EPS*np.maximum(1,abs(poles))
        rb(-outer,poles[0]-delta[0]);rb(poles[-1]+delta[-1],outer)
        for j in range(len(poles)-1):
            lo,hi=poles[j]+delta[j],poles[j+1]-delta[j+1]
            if lo>=hi:continue
            if der(lo)<0<der(hi):
                mid=brentq(der,lo,hi,xtol=4*EPS)
                if abs(fun(mid))<=TOL**2:roots.append(mid)
                rb(lo,mid);rb(mid,hi)
            else:rb(lo,hi)
    for t in roots:
        w=np.zeros(k);w[active]=a[active]/(t-l[active]);add(V@w)
    for j in groups:
        if not np.any(active[j]):
            other=np.setdiff1d(np.arange(k),j);w=np.zeros(k);w[other]=a[other]/(l[j[0]]-l[other]); rem=1-w@w
            if rem>=-TOL:
                for h in j:
                    for s in [-1,1]:
                        v=w.copy();v[h]=s*np.sqrt(max(0,rem));add(V@v)
    return out

def ridge(B,g,r):
    k=len(g); out=[]
    if r==0:return np.zeros((1,k))
    for face in itertools.product([-1,0,1],repeat=k):
        z=np.array(face,dtype=float);f=np.flatnonzero(z==0);b=np.flatnonzero(z!=0);rr=r*r-len(b)
        if rr < -TOL or rr > len(f)+TOL:continue
        def add():
            if np.max(abs(z))<=1+TOL and abs(np.linalg.norm(z)-r)<=TOL:out.append(z.copy())
        if not len(f) or rr<=0:add();continue
        rad=np.sqrt(rr);gf=g[f]+2*B[np.ix_(f,b)]@z[b]
        for u in sphere(rad**2*B[np.ix_(f,f)],rad*gf):z[f]=rad*u;add()
        for sign in itertools.product([-1,1],repeat=len(f)):z[f]=rad/np.sqrt(len(f))*np.array(sign);add()
    return np.array(out)

def box(B,g):
    k=len(g);sc=max(np.max(abs(B)),np.max(abs(g)))
    if sc: B=B/sc;g=g/sc
    out=[]
    for face in itertools.product([-1,0,1],repeat=k):
        z=np.array(face,dtype=float);f=np.flatnonzero(z==0);b=np.flatnonzero(z!=0)
        if len(f):
            rhs=g[f]+2*B[np.ix_(f,b)]@z[b];l,V=np.linalg.eigh(2*B[np.ix_(f,f)])
            nz=abs(l)>64*EPS*max(max(abs(l)),np.finfo(float).tiny); h=V.T@rhs;w=np.zeros(len(f))
            if np.any(abs(h[~nz])>TOL):continue
            w[nz]=-h[nz]/l[nz];v=V@w
            if np.any(abs(v)>1+TOL):continue
            z[f]=np.clip(v,-1,1)
        out.append(z)
    return np.array(out)

def val(z,B,g):return np.einsum('...i,ij,...j->...',z,B,z)+z@g

def ref_ridge(B,g,r,sign):
    k=len(g)
    if r==0:return 0.
    if np.isclose(r,np.sqrt(k),rtol=0,atol=1e-12):return min(sign*val(np.array(z),B,g) for z in itertools.product([-1.,1.],repeat=k))*sign
    starts=[r/np.sqrt(k)*np.array(s) for s in itertools.product([-1.,1.],repeat=k)]
    for z in rng.normal(size=(60,k)):
        z=z*r/np.linalg.norm(z)
        if max(abs(z))<=1:starts.append(z)
    best=[]
    for z in starts:
        op=minimize(lambda x:sign*val(x,B,g),z,jac=lambda x:sign*(2*B@x+g),bounds=[(-1,1)]*k,
                    constraints={'type':'eq','fun':lambda x:x@x-r*r,'jac':lambda x:2*x},method='SLSQP',options={'ftol':1e-12,'maxiter':200})
        if np.max(abs(op.x))<=1+1e-8 and abs(np.linalg.norm(op.x)-r)<1e-8 and op.success:best.append(op.fun)
    if not best:raise RuntimeError('reference failed')
    return min(best)*sign

ridge_errors=[];box_errors=[];de_errors=[];box_details=[];radius_err=[];box_violation=[];cases=[];price_checks=[]
for k in (2,3):
    for j in range(8):
        A=rng.normal(size=(k,k));B=(A+A.T)/2;g=rng.normal(size=k)
        if j==0:B=np.zeros((k,k)) # linear
        if j==1:B=np.eye(k);g=np.zeros(k) # repeated curvature
        if j==2:B=np.diag(np.linspace(-1,1,k));g=np.zeros(k) # saddle
        if j==3:B=np.diag([1.]+[0.]*(k-1));g=np.zeros(k) # singular
        if j==4:B=np.diag([1.]+[-1.]*(k-1));g=np.r_[0.,np.ones(k-1)*.2] # hard case
        for r in (0.,.55,1.,(1+np.sqrt(k))/2,np.sqrt(k)):
            z=ridge(B,g,r); v=val(z,B,g)
            radius_err.append(max(abs(np.linalg.norm(z,axis=1)-r)));box_violation.append(max(0,np.max(abs(z))-1))
            for sign in (1,-1):
                actual=min(sign*v)*sign; ref=ref_ridge(B,g,r,sign)
                ridge_errors.append(abs(actual-ref));cases.append({'k':k,'case':j,'radius':float(r),'sign':sign,'candidate':float(actual),'reference':float(ref)})
        half=rng.uniform(.5,40,k); cost=rng.uniform(0,3,k);price=rng.uniform(1,10)
        for ge in (g,g-half*cost/price):
            z=box(B,ge);v=val(z,B,ge)
            for sign in (1,-1):
                op=differential_evolution(lambda x:sign*val(x,B,ge),[(-1,1)]*k,seed=234+j,tol=1e-10,polish=True,popsize=20)
                # Independent local search from every vertex and center, also compare DE.
                opts=[op.fun]
                for start in itertools.product([-1.,0.,1.],repeat=k):
                    lo=minimize(lambda x:sign*val(x,B,ge),np.array(start),jac=lambda x:sign*(2*B@x+ge),bounds=[(-1,1)]*k,method='L-BFGS-B',options={'ftol':1e-15,'gtol':1e-10})
                    if lo.success:opts.append(lo.fun)
                best=min(opts); box_errors.append(abs(min(sign*v)-best)); de_errors.append(abs(min(sign*v)-op.fun))
                box_details.append(dict(k=k,case=j,sign=sign,objective='technical' if ge is g else 'economic',candidate=float(min(sign*v)),reference=float(best),differential_evolution=float(op.fun)))
        # Original vs centered price transformation; constant baseline does not change ranking.
        z=box(B,g-half*cost/price);mid=rng.uniform(50,100,k); x=mid+z*half;baseline=mid-half
        profits=price*(10+val(z,B,g))-(x-baseline)@cost-2
        normalized=val(z,B,g-half*cost/price)
        price_checks.append(max(abs(profits-(price*(10+normalized)-(mid-baseline)@cost-2))))
result={'ridge_cases':len(cases),'box_cases':len(box_errors),'price_transform_cases':len(price_checks),'max_ridge_objective_difference':max(ridge_errors),'max_box_objective_difference':max(box_errors),'max_de_only_difference':max(de_errors),'box_details':box_details,'max_radius_error':max(radius_err),'max_box_violation':max(box_violation),'max_price_transform_difference':max(price_checks),'tolerance':1e-6,'passed':max(ridge_errors+box_errors+radius_err+box_violation+price_checks)<1e-6,'details':cases,'note':'Python mathematical mirror vs SLSQP multistart / L-BFGS-B multistart plus differential evolution; neither reference certifies global optimality. R code not executed.'}
Path(sys.argv[1] if len(sys.argv)>1 else 'validation_04bc.json').write_text(json.dumps(result,indent=2,default=lambda x:x.item()))
print({k:v for k,v in result.items() if k not in ('details','box_details')})
if not result['passed']:sys.exit(1)
