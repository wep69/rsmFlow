"""Independent nested grouped CV on Aftab appendix, no original data redistributed.
Usage: python validate_09c.py INPUT.pdf OUTPUT_DIR. Requires numpy, pandas, sklearn, Poppler, audit_aftab_2026.py.
"""
import sys,pathlib,subprocess,tempfile,json,warnings
import numpy as np,pandas as pd
from sklearn.linear_model import Ridge,Lasso
from sklearn.exceptions import ConvergenceWarning
from itertools import combinations
out=pathlib.Path(sys.argv[2]);out.mkdir(exist_ok=True,parents=True)
with tempfile.TemporaryDirectory() as tmp:
 p=pathlib.Path(tmp)/'data.csv';subprocess.run([sys.executable,str(pathlib.Path(__file__).with_name('audit_aftab_2026.py')),sys.argv[1],str(out/'ols_reference.csv'),str(p)],check=True);data=pd.read_csv(p)
def scale(a):
 mu=a.mean(0);sd=a.std(0,ddof=1);sd=np.where(sd>0,sd,1);return (a-mu)/sd,mu,sd
def features(x):return np.column_stack([x,x*x,*[x[:,i]*x[:,j] for i,j in combinations(range(x.shape[1]),2)]])
def nn(x,w,h,y=None):
 k=x.shape[1];a=k*h;W=w[:a].reshape(k,h,order='F');b=w[a:a+h];v=w[a+h:a+2*h];z=x@W+b;H=np.maximum(z,0);pr=H@v+w[-1]
 if y is None:return pr
 e=pr-y;d=(z>0)*np.outer(e,v)/len(y);return .5*np.mean(e*e),np.r_[(x.T@d).ravel(order='F'),d.sum(0),H.T@e/len(y),e.mean()]
def prox(w,loss,lam,pen,maxit=300,tol=1e-5):
 value,g=loss(w);obj=value+lam*np.abs(w[pen]).sum();step=1.;hist=[obj]
 for i in range(maxit):
  for bt in range(45):
   q=w-step*g;q[pen]=np.sign(q[pen])*np.maximum(np.abs(q[pen])-step*lam,0);dx=q-w;nv,ng=loss(q);no=nv+lam*np.abs(q[pen]).sum()
   if np.isfinite(no) and np.isfinite(ng).all() and nv<=value+g@dx+dx@dx/(2*step)+1e-13*max(1,abs(value)) and no<=obj+1e-13*max(1,abs(obj)):break
   step/=2
  else:return w,obj,'line_search_failed',hist
  mapping=np.linalg.norm(dx)/step;w=q;value,g,obj=nv,ng,no;hist.append(obj)
  if mapping<=tol*(1+np.linalg.norm(w)):return w,obj,'stationary_tolerance',hist
  step=min(1,step*1.2)
 return w,obj,'iteration_limit',hist
rng=np.random.default_rng(888);max_grad=max_increase=max_lasso=max_ridge=0.
for i in range(24):
 k=2+i%3;h=3;x=rng.normal(size=(30,k));w=rng.normal(size=k*h+2*h+1);y=rng.normal(size=30);eye=np.eye(len(w))*1e-6;gn=np.array([(nn(x,w+e,h,y)[0]-nn(x,w-e,h,y)[0])/2e-6 for e in eye]);max_grad=max(max_grad,np.max(np.abs(nn(x,w,h,y)[1]-gn)));pen=np.r_[np.arange(k*h),np.arange(k*h+h,k*h+2*h)];_,_,_,hist=prox(w,lambda q:nn(x,q,h,y),.01,pen,maxit=80);max_increase=max(max_increase,np.diff(hist).max(initial=0))
assert max_grad<1e-7 and max_increase<1e-10
for i in range(12):
 x=rng.normal(size=(70,2+i%3));M,_,_=scale(features(scale(x)[0]));y=scale(rng.normal(size=(70,1)))[0][:,0];lam=.03;l=Lasso(alpha=lam,fit_intercept=False,tol=1e-12,max_iter=100000).fit(M,y);w,_,_,_=prox(np.zeros(M.shape[1]),lambda q:(.5*np.mean((M@q-y)**2),M.T@(M@q-y)/len(y)),lam,np.arange(M.shape[1]),maxit=15000,tol=1e-9);max_lasso=max(max_lasso,np.max(np.abs(M@w-l.predict(M))));b=np.linalg.lstsq(np.vstack([M,np.sqrt(len(y)*lam)*np.eye(M.shape[1])]),np.r_[y,np.zeros(M.shape[1])],rcond=None)[0];r=Ridge(alpha=len(y)*lam,fit_intercept=False,solver='svd').fit(M,y);max_ridge=max(max_ridge,np.max(np.abs(M@b-r.predict(M))))
assert max_lasso<1e-6 and max_ridge<1e-10

def fitpred(x,y,xt,method,lam,seed):
 try:
  A,mu,sd=scale(x);B=(xt-mu)/sd;ym=y.mean();ys=y.std(ddof=1) or 1.;z=(y-ym)/ys
  if len(y)<3:raise ValueError('too few observations')
  if method=='ann_l1':
   k=x.shape[1];h=3;a=k*h;pen=np.r_[np.arange(a),np.arange(a+h,a+2*h)];rng=np.random.default_rng(seed);res=[prox(np.r_[rng.normal(0,np.sqrt(2/k),a),np.zeros(h),rng.normal(0,1/np.sqrt(h),h),0],lambda w:nn(A,w,h,z),lam,pen) for _ in range(2)];w,_,status,_=min((v for v in res if v[2]!='line_search_failed'),key=lambda v:v[1]);pred=nn(B,w,h)
  else:
   M,mu,sd=scale(features(A));T=(features(B)-mu)/sd
   if method=='ols':
    M=np.column_stack([np.ones(len(M)),M]);T=np.column_stack([np.ones(len(T)),T]);w,_,rank,_=np.linalg.lstsq(M,z,rcond=None)
    if rank!=M.shape[1]:raise ValueError('rank-deficient OLS')
    pred=T@w;status='closed_form'
   elif method=='ridge':
    fit=Ridge(alpha=len(z)*lam,fit_intercept=False,solver='svd').fit(M,z);pred=fit.predict(T);status='closed_form'
   else:
    with warnings.catch_warnings(record=True) as ws:
     warnings.simplefilter('always',ConvergenceWarning);fit=Lasso(alpha=lam,fit_intercept=False,max_iter=10000,tol=1e-9).fit(M,z)
    status='iteration_limit' if any(issubclass(w.category,ConvergenceWarning) for w in ws) else 'stationary_tolerance';pred=fit.predict(T)
  pred=ym+ys*pred
  if not np.isfinite(pred).all():raise ValueError('nonfinite predictions')
  return pred,status,''
 except Exception as e:return np.full(len(xt),np.nan),'failed',str(e)
def folds(groups,k,rng):
 u,idx=np.unique(groups,return_inverse=True);return rng.permutation(np.arange(len(u))%k)[idx]
preds=[];tunings=[];statuses=[];rng=np.random.default_rng(20261210);methods=['ols','ridge','lasso','ann_l1'];grid=[.1,.01,.001]
for design,d in data.groupby('design',sort=False):
 x=d[['x1','x2','x3','x4']].to_numpy();y=d.y.to_numpy();_,g=np.unique(x,axis=0,return_inverse=True);fo=folds(g,3,rng)
 for o in range(3):
  tr=np.where(fo!=o)[0];te=np.where(fo==o)[0];fi=folds(g[tr],3,rng);seeds=rng.integers(1,2**31-1,4);assert not set(g[tr]).intersection(g[te]);assert all(len(set(fi[g[tr]==i]))==1 for i in set(g[tr]))
  for method in methods:
   selected=0 if method=='ols' else None;best=np.inf
   if method!='ols':
    for lam in grid:
     err=np.full(len(tr),np.nan);fs=[]
     for h in range(3):
      ti=tr[fi!=h];vi=tr[fi==h];p,s,_=fitpred(x[ti],y[ti],x[vi],method,lam,seeds[h]);err[fi==h]=p-y[vi];fs.append(s)
     rmse=np.sqrt(np.mean(err*err));tunings.append(dict(design=design,fold=o+1,method=method,lambda_=lam,inner_rmse=rmse,failed=fs.count('failed'),iteration_limited=fs.count('iteration_limit')))
     if np.isfinite(rmse) and rmse<best:best=rmse;selected=lam
   if selected is None:p=np.full(len(te),np.nan);s='failed';msg='all inner candidates incomplete'
   else:p,s,msg=fitpred(x[tr],y[tr],x[te],method,selected,seeds[-1])
   statuses.append(dict(design=design,fold=o+1,method=method,lambda_=selected,status=s,message=msg))
   for j,pr in zip(te,p):preds.append(dict(design=design,run=int(j+1),method=method,fold=o+1,sq_error=(pr-y[j])**2,abs_error=abs(pr-y[j]),baseline_sq=(y[j]-y[tr].mean())**2,finite=np.isfinite(pr)))
p=pd.DataFrame(preds);status=pd.DataFrame(statuses);tuning=pd.DataFrame(tunings);common=p.groupby(['design','run']).finite.all().rename('common');p=p.join(common,on=['design','run']);rows=[]
for (design,method),d in p.groupby(['design','method'],sort=False):
 valid=d.finite;c=d[d.common];full=valid.all();s=status[(status.design==design)&(status.method==method)];rows.append(dict(design=design,method=method,requested=len(d),valid=int(valid.sum()),common=len(c),rmse=np.sqrt(d.sq_error.mean()) if full else np.nan,mae=d.abs_error.mean() if full else np.nan,q2=1-d.sq_error.sum()/d.baseline_sq.sum() if full and d.baseline_sq.sum()>0 else np.nan,common_rmse=np.sqrt(c.sq_error.mean()) if len(c) else np.nan,failed_folds=sum(s.status=='failed'),iteration_limited=sum(s.status=='iteration_limit')))
summary=pd.DataFrame(rows);summary.to_csv(out/'aftab_nested_summary.csv',index=False);status.to_csv(out/'aftab_fold_status.csv',index=False);tuning.to_csv(out/'aftab_inner_tuning.csv',index=False)
report=dict(gradient_scenarios=24,max_gradient_error=max_grad,max_objective_increase=max_increase,convex_scenarios=12,max_lasso_prediction_difference=max_lasso,max_ridge_prediction_difference=max_ridge,datasets=len(data.design.unique()),observations=len(data),outer_fits_requested=len(status),outer_failed=int(sum(status.status=='failed')),outer_iteration_limited=int(sum(status.status=='iteration_limit')),inner_candidates=len(tuning),inner_fits_requested=3*len(tuning),inner_failed=int(tuning.failed.sum()),inner_iteration_limited=int(tuning.iteration_limited.sum()),predictions_requested=len(p),predictions_valid=int(p.finite.sum()),R_runtime='not run',note='Python uses scikit-learn coordinate descent for polynomial LASSO; neural proximal optimizer independently coded. Seeds and partitions not identical to R. Exploratory 3x3 nested grouped CV, one repeat; no original observations redistributed.')
(out/'math_validation.json').write_text(json.dumps(report,indent=2)+'\n');print(json.dumps(report,indent=2));print(summary.to_string(index=False))
