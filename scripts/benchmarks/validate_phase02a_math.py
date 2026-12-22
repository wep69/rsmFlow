"""Independent mathematical validation (not execution of R)."""
import numpy as np, itertools, json, sys
rng=np.random.default_rng(20261210)
checks=[]
for k in (2,3):
  pairs=list(itertools.combinations(range(k),2)); n=100
  c=np.linspace(25,75,k); scale=np.linspace(10,30,k); z=rng.uniform(-1,1,(n,k)); x=c+z*scale
  def basis(x): return np.column_stack([np.ones(len(x)),x,x*x,*[x[:,i]*x[:,j] for i,j in pairs]])
  Z=basis(z); X=basis(x); p=Z.shape[1]; a=-c/scale; d=1/scale; T=np.zeros((p,p)); T[0,0]=1
  for i in range(k):
    T[0,1+i]=a[i]; T[1+i,1+i]=d[i]
    T[0,1+k+i]=a[i]**2; T[1+i,1+k+i]=2*a[i]*d[i]; T[1+k+i,1+k+i]=d[i]**2
  for h,(i,j) in enumerate(pairs):
    l=1+2*k+h; T[0,l]=a[i]*a[j]; T[1+i,l]=d[i]*a[j]; T[1+j,l]=d[j]*a[i]; T[l,l]=d[i]*d[j]
  y=Z@rng.normal(size=p)+rng.normal(size=n)*.2
  bz=np.linalg.lstsq(Z,y,rcond=None)[0]; bx=np.linalg.lstsq(X,y,rcond=None)[0]; ss=np.sum((y-Z@bz)**2)
  covz=np.linalg.inv(Z.T@Z)*ss/(n-p); covx=np.linalg.inv(X.T@X)*ss/(n-p)
  # Independent QR/lstsq comparisons and nested component partition.
  ssq=lambda M: np.sum((y-M@np.linalg.lstsq(M,y,rcond=None)[0])**2)
  groups=[[0],list(range(1,k+1)),list(range(1+2*k,p)),list(range(1+k,1+2*k))]
  active=groups[0]; previous=ssq(Z[:,active]); seq=[]
  for g in groups[1:]:
    active=active+g; current=ssq(Z[:,active]); seq.append(previous-current); previous=current
  result=dict(k=k,basis_max_abs=float(np.max(abs(X@T-Z))),coefficient_max_abs=float(np.max(abs(T@bz-bx))),covariance_max_abs=float(np.max(abs(T@covz@T.T-covx))),prediction_max_abs=float(np.max(abs(X@(T@bz)-Z@bz))),anova_partition_abs=float(abs(sum(seq)+ss-np.sum((y-y.mean())**2))))
  assert result['basis_max_abs']<1e-10 and result['coefficient_max_abs']<1e-7 and result['covariance_max_abs']<1e-6 and result['prediction_max_abs']<1e-10 and result['anova_partition_abs']<1e-10
  checks.append(result)
print(json.dumps({'scope':'independent Python algebra; R not executed','checks':checks},indent=2))
