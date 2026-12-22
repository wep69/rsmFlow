"""Independent mathematical checks, not execution of rsmFlow R code."""
import itertools as it, json, pathlib, sys
import numpy as np
from scipy.special import gammaln
from numpy.polynomial.legendre import leggauss
rng=np.random.default_rng(71203)

def powers(k):
    eye=np.eye(k,dtype=int)
    return np.vstack([np.zeros(k,dtype=int),eye,[eye[i]+eye[j] for i,j in it.combinations(range(k),2)],2*eye])
def basis(x,p):
    return np.prod(np.asarray(x)[:,None,:]**p[None,:,:],axis=2)
def cov(x):
    _,s,v=np.linalg.svd(x,full_matrices=False)
    if len(s)!=x.shape[1] or min(s)<=max(s)*np.sqrt(np.finfo(float).eps): return None
    return (v.T/s**2)@v

def moment(p,region,r):
    def m(a):
        if np.any(a%2): return 0.
        if region=='cube': return np.prod(1/(a+1))
        k=len(a); return np.exp(sum(a)*np.log(r)+gammaln(1+k/2)-gammaln(1+(k+sum(a))/2)+sum(gammaln((a+1)/2)-gammaln(.5)))
    return np.array([[m(a+b) for b in p] for a in p])
def subset(k,j,a=1):
    out=[]
    for ids in it.combinations(range(k),j):
        for s in it.product([-a,a],repeat=j):
            x=np.zeros(k);x[list(ids)]=s;out.append(x)
    return np.array(out)

def design(k,kind):
    a=2**(k/4)
    if kind=='BBD': return np.vstack([subset(k,2),np.zeros((5,k))])
    f=subset(k,k); axial=subset(k,1,1 if kind=='CCF' else a)
    z=np.vstack([f,axial,np.zeros((5,k))])
    return z/a if kind=='CCI' else z

maxerr={'prediction':0.,'difference':0.,'det_lemma':0.,'cube_moments':0.}
count={'designs':0,'prediction_points':0,'difference_points':0,'one_loss':0,'two_loss':0,'singular_deletions':0,'exchange_starts':0}
mininfl=1.
for k in (2,3,4):
    p=powers(k)
    for region in ('cube','sphere'):
        radius=np.sqrt(k)
        if region=='cube':
            q,w=leggauss(3); z=np.array(list(it.product(q,repeat=k))); wt=np.prod(np.array(list(it.product(w/2,repeat=k))),axis=1)
            fq=basis(z,p); maxerr['cube_moments']=max(maxerr['cube_moments'],float(np.max(abs(fq.T@(wt[:,None]*fq)-moment(p,region,radius)))))
        for kind in ('CCF','CCI')+ (('BBD',) if k>=3 else ()):
            z=design(k,kind); X=basis(z,p); V=cov(X); W=np.linalg.inv(X.T@X); n=len(z); count['designs']+=1
            if region=='cube': g=rng.uniform(-1,1,(400,k))
            else:
                u=rng.normal(size=(400,k));g=u/np.linalg.norm(u,axis=1)[:,None]*(radius*rng.random(400)**(1/k))[:,None]
            F=basis(g,p); f0=basis(np.full((1,k),.2),p)[0]; D=F-f0
            v=lambda F,V:np.einsum('ij,jk,ik->i',F,V,F)
            a=n*v(F,V); b=n*v(D,V); alt=n*(v(F,W)+f0@W@f0-2*F@W@f0)
            maxerr['prediction']=max(maxerr['prediction'],float(max(abs(a-n*v(F,W)))))
            maxerr['difference']=max(maxerr['difference'],float(max(abs(b-alt))))
            assert min(b)>=-1e-10
            count['prediction_points']+=len(g);count['difference_points']+=len(g)
            M=moment(p,region,radius); logdet=np.linalg.slogdet(X.T@X)[1]
            for m in (1,2):
                for gone in it.combinations(range(n),m):
                    count['one_loss' if m==1 else 'two_loss']+=1
                    Y=np.delete(X,gone,axis=0); v1=cov(Y)
                    if v1 is None: count['singular_deletions']+=1;continue
                    loss=np.exp((np.linalg.slogdet(Y.T@Y)[1]-logdet)/len(p))
                    h=X[list(gone)]@W@X[list(gone)].T
                    ref=max(np.linalg.det(np.eye(m)-h),0)**(1/len(p))
                    maxerr['det_lemma']=max(maxerr['det_lemma'],float(abs(loss-ref)))
                    mininfl=min(mininfl,np.trace(v1)/np.trace(V),np.sum(v1*M)/np.sum(V*M))
                    assert loss<=1+1e-10
# exact small D and I search reference, comparison of independent local exchange
p=powers(2); Z=np.array(list(it.product([-1.,0,1],repeat=2))); F=basis(Z,p); M=moment(p,'cube',1)
def obj(ids,cr):
    X=F[list(ids)]; V=cov(X)
    if V is None:return np.inf
    return np.exp(-np.linalg.slogdet(X.T@X)[1]/len(p)) if cr=='D' else np.sum(V*M)
exchange={}
for cr in ('D','I'):
    exact=min(obj(ids,cr) for ids in it.combinations_with_replacement(range(len(F)),6))
    final=[]; monotone=True
    for _ in range(12):
        while True:
            ids=list(rng.choice(len(F),6,replace=False)); val=obj(ids,cr)
            if np.isfinite(val):break
        initial=val
        for sweep in range(10):
            changed=False
            for i in rng.permutation(6):
                allv=[obj(ids[:i]+[j]+ids[i+1:],cr) for j in range(len(F))]; j=int(np.argmin(allv))
                if allv[j]<val-1e-8*abs(val):ids[i]=j;val=allv[j];changed=True
            if not changed:break
        monotone=monotone and val<=initial+1e-12;final.append(val);count['exchange_starts']+=1
    exchange[cr]={'exact_small_candidate_optimum':float(exact),'best_local':float(min(final)),'worst_local':float(max(final)),'all_improved_or_equal':bool(monotone)}
    assert monotone and min(final)>=exact-1e-10
assert max(maxerr.values())<1e-7 and mininfl>=1-1e-9
out={'status':'PASS independent mathematics only','counts':count,'max_absolute_error':maxerr,'minimum_inflation':mininfl,'exchange':exchange,'R_runtime':'NOT RUN'}
pathlib.Path(sys.argv[1]).write_text(json.dumps(out,indent=2)+'\n');print(json.dumps(out,indent=2))
