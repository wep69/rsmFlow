"""Independent Python checks of the mathematics; never executes the R implementation."""
import itertools,json,sys
from pathlib import Path
import numpy as np
from scipy.spatial import ConvexHull
rng=np.random.default_rng(4120526)
# Reuse the previous independent candidate enumeration, not its benchmark driver.
source=Path(__file__).with_name('validate_04bc_math.py').read_text()
ns={}; exec(source.split('ridge_errors=[];')[0],ns)
box,ridge,val=ns['box'],ns['ridge'],ns['val']
max_kkt=max_range=max_rad=0.; geometries=0; ridge_paths=0
for k in (2,3):
 for j in range(12):
  A=rng.normal(size=(k,k)); B=(A+A.T)/2; g=rng.normal(size=k)
  if j==0:B=np.zeros((k,k))
  if j==1:B=np.eye(k);g=np.zeros(k)
  if j==2:B=np.diag([1.]+[0.]*(k-1));g=np.zeros(k)
  sc=max(np.max(abs(B)),np.max(abs(g)),np.finfo(float).tiny)
  z=box(B,g); y=val(z,B,g); lo,hi=y.min(),y.max();geometries+=1
  for sign,idx in [(-1,y.argmin()),(1,y.argmax())]:
   q=z[idx]; grad=sign*(g+2*B@q)/sc
   v=np.where(q>=1-1e-7,np.maximum(0,-grad),np.where(q<=-1+1e-7,np.maximum(0,grad),abs(grad)))
   max_kkt=max(max_kkt,float(max(v)))
  for r in (0.,.3,.7,1.,np.sqrt(k)):
   q=ridge(B,g,r); y=val(q,B,g); ridge_paths+=2
   max_range=max(max_range,float(max(0,lo-y.min(),y.max()-hi)/sc))
   max_rad=max(max_rad,float(max(abs(np.linalg.norm(q,axis=1)-r))))
# Independent scalar vs vector score formulas on mixed goals and variable weights.
max_score=0.;score_rows=0
for j in range(20):
 Y=rng.uniform(-2,12,(100,4));w=rng.uniform(.1,2,4);w[j%4]=0;w/=w.sum()
 q=np.column_stack([np.maximum(0,(10-Y[:,0])/10),np.maximum(0,Y[:,1]/10),np.where(Y[:,2]<=4,(4-Y[:,2])/4,(Y[:,2]-4)/6),np.maximum.reduce([np.zeros(100),3-Y[:,3],Y[:,3]-7])/4])
 d=np.column_stack([np.clip(Y[:,0]/10,0,1)**2,np.clip((10-Y[:,1])/10,0,1),np.where(Y[:,2]<=4,np.clip(Y[:,2]/4,0,1)**2,np.clip((10-Y[:,2])/6,0,1)),((Y[:,3]>=3)&(Y[:,3]<=7)).astype(float)])
 a=w>0
 with np.errstate(divide='ignore'):
  score=np.column_stack([np.exp(np.log(d[:,a])@w[a]),d@w,np.sqrt(np.minimum(q,1)**2@w),q**2@w])
 for i,row in enumerate(Y):
  dd=[];qq=[]
  for h,y in enumerate(row):
   if h==0: z=max(0,(10-y)/10); t=max(0,min(1,y/10))**2
   elif h==1:z=max(0,y/10);t=max(0,min(1,(10-y)/10))
   elif h==2:z=abs(y-4)/(4 if y<=4 else 6);t=max(0,1-z)**(2 if y<=4 else 1)
   else:z=max(0,3-y,y-7)/4;t=float(3<=y<=7)
   dd.append(t);qq.append(z)
  import math
  ref=[math.prod(dd[h]**w[h] for h in range(4) if w[h]>0),sum(w[h]*dd[h] for h in range(4)),math.sqrt(sum(w[h]*min(1,qq[h])**2 for h in range(4))),sum(w[h]*qq[h]**2 for h in range(4))]
  max_score=max(max_score,float(max(abs(score[i]-ref))));score_rows+=1
# Supporting facet enumeration against Qhull on random full dimensional designs.
hull_checks=0;hull_mismatch=0;pareto_checks=0;pareto_mismatch=0
for k in (2,3):
 for j in range(10):
  X=rng.uniform(-1,1,(14,k)); ref=ConvexHull(X); A=[]; b=[]
  for inds in itertools.combinations(range(len(X)),k):
   p=X[inds[0]];v=X[inds[1]]-p
   n=np.array([-v[1],v[0]]) if k==2 else np.cross(v,X[inds[2]]-p)
   if np.linalg.norm(n)<=1e-8:continue
   n/=np.linalg.norm(n);delta=X@n-p@n
   if delta.max()<=1e-8:pass
   elif delta.min()>=-1e-8:n=-n
   else:continue
   A.append(n);b.append(max(X@n))
  Z=np.vstack((rng.uniform(-1.1,1.1,(300,k)),X));u=np.all(Z@np.array(A).T<=np.array(b)+1e-8,axis=1);v=np.all(Z@ref.equations[:,:k].T+ref.equations[:,k]<=1e-8,axis=1)
  hull_checks+=len(Z);hull_mismatch+=int(np.sum(u!=v))
  U=rng.integers(0,15,(100,k));front=[]
  for i in range(len(U)):
   if front:
    d=U[front]-U[i]
    if np.any(np.all(d>=0,axis=1)&np.any(d>0,axis=1)):continue
    front=[x for x,remove in zip(front,np.all(d<=0,axis=1)&np.any(d<0,axis=1)) if not remove]
   front.append(i)
  brute=[i for i in range(len(U)) if not np.any(np.all(U>=U[i],axis=1)&np.any(U>U[i],axis=1))]
  pareto_checks+=len(U);pareto_mismatch+=len(set(front)^set(brute))
result=dict(geometry_cases=geometries,ridge_paths=ridge_paths,max_scaled_kkt=max_kkt,max_scaled_ridge_range_error=max_range,max_radius_error=max_rad,score_rows=score_rows,max_score_difference=max_score,hull_membership_checks=hull_checks,hull_mismatches=hull_mismatch,pareto_membership_checks=pareto_checks,pareto_mismatches=pareto_mismatch,tolerance=1e-7,R_execution=False)
result['passed']=max(max_kkt,max_range,max_rad,max_score)<=1e-7 and hull_mismatch==pareto_mismatch==0
Path(sys.argv[1]).write_text(json.dumps(result,indent=2)+'\n'); print(json.dumps(result,indent=2));assert result['passed']
