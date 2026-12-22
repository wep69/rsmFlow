"""Independent mathematical verification, not execution of package R functions."""
import json, itertools, sys
from pathlib import Path
import numpy as np
import statsmodels.api as sm
from statsmodels.stats.outliers_influence import variance_inflation_factor

rng = np.random.default_rng(20261210)
errors = {k:0. for k in ['vif','gvif','press','cook','studentized','dffits','recoded_prediction','recoded_press','recoded_group_cv','variance_proportions']}
rows=[]
def check(name,a,b):
    err=float(np.max(np.abs(np.asarray(a)-np.asarray(b))))
    errors[name]=max(errors[name],err)

def design(x,block):
    return np.column_stack([np.ones(len(x)),block==1,block==2,x,x*x,*[x[:,i]*x[:,j] for i,j in itertools.combinations(range(x.shape[1]),2)]])
for k in (2,3):
    for i in range(8):
        # Randomly unbalanced replicate counts, all settings and all blocks represented.
        levels=np.array(list(itertools.product([-1.,0.,1.],repeat=k)))
        setting=np.repeat(np.arange(len(levels)),3); block=np.tile(np.arange(3),len(levels))
        extra=rng.integers(len(setting),size=7); setting=np.r_[setting,setting[extra]]; block=np.r_[block,block[extra]]
        x=levels[setting]; X=design(x,block); n,p=X.shape
        y=X@rng.normal(size=p)+rng.normal(scale=.4,size=n)
        mod=sm.OLS(y,X).fit(); inf=mod.get_influence(); e=mod.resid; h=inf.hat_matrix_diag; rss=e@e
        Z=X[:,1:]-X[:,1:].mean(axis=0); Z/=np.linalg.norm(Z,axis=0)
        _,s,V=np.linalg.svd(Z,full_matrices=False); vif=np.sum((V.T/s)**2,axis=1)
        check('vif',vif,[variance_inflation_factor(X,j) for j in range(1,p)])
        cov=mod.normalized_cov_params[1:,1:]; R=cov/np.sqrt(np.outer(np.diag(cov),np.diag(cov)))
        for ix in (np.arange(2),np.arange(2,2+k),np.arange(2+k,2+2*k),np.arange(2+2*k,p-1)):
            other=np.setdiff1d(np.arange(p-1),ix)
            logdet=lambda M: 2*np.log(np.linalg.svd(M,compute_uv=False)).sum() if M.shape[1] else 0.
            g=np.exp(logdet(Z[:,ix])+logdet(Z[:,other])-logdet(Z))
            ref=np.exp(np.linalg.slogdet(R[np.ix_(ix,ix)])[1]+np.linalg.slogdet(R[np.ix_(other,other)])[1]-np.linalg.slogdet(R)[1])
            check('gvif',g,ref)
        press=np.sum((e/(1-h))**2); explicit=[]
        for j in range(n):
            keep=np.arange(n)!=j; explicit.append(y[j]-X[j]@np.linalg.lstsq(X[keep],y[keep],rcond=None)[0])
        check('press',press,np.sum(np.square(explicit)))
        std=e/np.sqrt(rss/(n-p)*(1-h)); student=e/np.sqrt((rss-e*e/(1-h))/(n-p-1)*(1-h))
        check('cook',std**2*h/(p*(1-h)),inf.cooks_distance[0]); check('studentized',student,inf.resid_studentized_external); check('dffits',student*np.sqrt(h/(1-h)),inf.dffits[0])
        U=X/np.linalg.norm(X,axis=0); _,s,V=np.linalg.svd(U,full_matrices=False); w=(V.T/s)**2; vp=w/w.sum(axis=1,keepdims=True)
        check('variance_proportions',vp.sum(axis=1),1)
        Xn=design(x*np.arange(20,20+10*k,10)+np.arange(50,50+30*k,30),block); natural=sm.OLS(y,Xn).fit(); hn=natural.get_influence().hat_matrix_diag
        check('recoded_prediction',mod.fittedvalues,natural.fittedvalues); check('recoded_press',press,np.sum((natural.resid/(1-hn))**2))
        cv1=np.zeros(n);cv2=np.zeros(n)
        for j in range(len(levels)):
            test=setting==j; train=~test
            assert np.linalg.matrix_rank(X[train])==p and np.linalg.matrix_rank(Xn[train])==p
            cv1[test]=X[test]@np.linalg.lstsq(X[train],y[train],rcond=None)[0]
            cv2[test]=Xn[test]@np.linalg.lstsq(Xn[train],y[train],rcond=None)[0]
        check('recoded_group_cv',cv1,cv2)
        rows.append({'factors':k,'n':n,'parameters':p,'groups':len(levels),'press':float(press),'group_cv_rmse':float(np.sqrt(np.mean((y-cv1)**2)))})
assert max(errors.values()) < 1e-6,errors
out={'scope':'Independent Python mathematical checks only; R implementation not executed','seed':20261210,'scenarios':len(rows),'maximum_absolute_differences':errors,'cases':rows}
Path(sys.argv[1] if len(sys.argv)>1 else 'phase02b_math.json').write_text(json.dumps(out,indent=2)+'\n')
print(json.dumps({k:v for k,v in out.items() if k!='cases'},indent=2))
