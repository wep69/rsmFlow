"""Independent reference calculations, not execution of R source."""
import numpy as np, itertools, json, sys
from scipy.linalg import lstsq
rng=np.random.default_rng(824)
def basis(z):
    k=z.shape[1]
    return np.column_stack([np.ones(len(z)),z,z*z,*[z[:,i]*z[:,j] for i,j in itertools.combinations(range(k),2)]])
cvdiff=0; covdiff=0; nref=0; npred=0
for k in (2,3):
 for case in range(4):
    z=np.array(list(itertools.product(np.linspace(-1,1,5),repeat=k)))
    z=np.repeat(z,3,axis=0); groups=np.repeat(np.arange(len(z)//3),3); block=np.tile(np.arange(3),len(z)//3)
    X=np.column_stack([basis(z),block==1,block==2]); n=len(z)
    y=X@rng.normal(size=(X.shape[1],2))+rng.normal(size=(n,2))*.2
    if case%2: y[[0,1],0]=np.nan;y[[3,4],1]=np.nan
    E=np.full_like(y,np.nan)
    for j in range(2):
      ok=np.isfinite(y[:,j]); E[ok,j]=y[ok,j]-X[ok]@np.linalg.lstsq(X[ok],y[ok,j],rcond=None)[0]
    e=E[np.isfinite(E).all(axis=1)]; c=e-e.mean(axis=0)
    covdiff=max(covdiff,float(np.max(abs(c.T@c/(len(e)-1)-np.cov(e,rowvar=False)))))
    for rep in range(2):
      ng=len(np.unique(groups)); a=rng.permutation(np.arange(ng)%5)[groups]
      for j in range(2):
       for fold in range(5):
        tr=(a!=fold)&np.isfinite(y[:,j]); te=(a==fold)&np.isfinite(y[:,j]);
        assert not set(groups[tr])&set(groups[te]); assert np.linalg.matrix_rank(X[tr])==X.shape[1]
        p=X[te]@np.linalg.lstsq(X[tr],y[tr,j],rcond=None)[0]
        q=X[te]@lstsq(X[tr],y[tr,j],lapack_driver='gelsy')[0]
        cvdiff=max(cvdiff,float(np.max(abs(p-q)))); nref+=1; npred+=len(p)
can_diff=0; grad_diff=0; cases=0; class_counts={}
for k in (2,3):
 for typ in ('max','min','saddle','ridge','drift'):
  for rep in range(4):
   Q,_=np.linalg.qr(rng.normal(size=(k,k)))
   lam=rng.uniform(.5,3,k)
   if typ in ('max','ridge','drift'):lam=-lam
   if typ=='saddle':lam[0]=-lam[0]
   if typ in ('ridge','drift'):lam[-1]=0
   B=Q@np.diag(lam)@Q.T; ws=rng.uniform(-.4,.4,k); g=-2*B@(Q@ws)
   if typ=='drift':g+=Q[:,-1]*.5
   ev,V=np.linalg.eigh(B); h=V.T@g; active=abs(ev)>1e-7*max(abs(ev)); null=~active
   w=np.zeros(k);w[active]=-h[active]/(2*ev[active]); z=V@w
   actual='none' if np.any(abs(h[null])>1e-7*max(abs(np.r_[g,ev]))) else ('set' if np.any(null) else 'unique')
   assert actual==('none' if typ=='drift' else 'set' if typ=='ridge' else 'unique')
   class_counts[actual]=class_counts.get(actual,0)+1
   pts=rng.uniform(-1,1,(40,k)); wc=pts@V
   direct=2+pts@g+np.einsum('ij,jk,ik->i',pts,B,pts); canon=2+wc@h+wc**2@ev
   can_diff=max(can_diff,float(np.max(abs(direct-canon))))
   if actual!='none':grad_diff=max(grad_diff,float(np.max(abs(g+2*B@z))))
   cases+=1
out=dict(cv_scenarios=8,cv_refits=nref,cv_predictions=npred,cv_max_abs_diff=cvdiff,covariance_max_abs_diff=covdiff,canonical_cases=cases,canonical_point_checks=cases*40,canonical_max_abs_diff=can_diff,stationary_gradient_max_abs=grad_diff,stationary_status_counts=class_counts,tolerance=1e-7,R_runtime='NOT RUN')
assert max(cvdiff,covdiff,can_diff,grad_diff)<1e-7
open(sys.argv[1],'w').write(json.dumps(out,indent=2)+'\n'); print(json.dumps(out,indent=2))
