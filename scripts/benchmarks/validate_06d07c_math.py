import itertools as it, numpy as np, json, csv, sys
from pathlib import Path
from scipy.special import gammaln
from scipy.linalg import lstsq
rng=np.random.default_rng(726)
out=Path(sys.argv[1]);out.mkdir(exist_ok=True,parents=True)
def subset(k,r,a=1,half=False):
    if r==0:return np.zeros((1,k))
    rows=[]
    for c in it.combinations(range(k),r):
        for signs in it.product([-1,1],repeat=r):
            if half and np.prod(signs)!=1:continue
            z=np.zeros(k);z[list(c)]=a*np.array(signs);rows.append(z)
    return np.array(rows)
def basis(k):return np.vstack([np.zeros(k),np.eye(k),[np.eye(k)[i]+np.eye(k)[j] for i,j in it.combinations(range(k),2)],2*np.eye(k)]).astype(int)
def X(z,P):return np.prod(z[:,None,:]**P[None,:,:],axis=2)
def moment(a,region,R):
    if np.any(a%2):return 0.
    if region=='cube':return np.prod(1/(a+1))
    k=len(a);return np.exp(np.sum(a)*np.log(R)+gammaln(1+k/2)-gammaln(1+(k+np.sum(a))/2)+np.sum(gammaln((a+1)/2)-gammaln(.5)))
recipes=[('cube_S4_H4_S1','cube',[(4,1,0),(4,1,1),(1,1,0)]),('cube_S4_2S1','cube',[(4,1,0),(1,2,0)]),('cube_H4_S2','cube',[(4,1,1),(2,1,0)]),('sphere_H4_H3_8S0','sphere',[(4,1,1),(3,1,1),(0,8,0)]),('sphere_S4_S1_8S0','sphere',[(4,1,0),(1,1,0),(0,8,0)]),('sphere_H3_S1_8S0','sphere',[(3,1,1),(1,1,0),(0,8,0)]),('sphere_S2_8S0','sphere',[(2,1,0),(0,8,0)])]
pub=np.array([[.06997,2.23602,.5],[.07362,1.49861,.25],[.08702,1.93333,.44667],[.06925,1.74344,.39667],[.04538,.80208,.15845],[.05521,1.25098,.19719],[.04538,.80208,.15845]])
rows=[]; max_criteria=0; matrices=[]
for idx,(name,region,spec) in enumerate(recipes):
    Z=np.vstack([np.tile(subset(4,r,2/np.sqrt(r) if region=='sphere' and r else 1,bool(h)),(count,1)) for r,count,h in spec]); P=basis(4); A=X(Z,P); n=len(A); V=np.linalg.inv(A.T@A); matrices.append(A.T@A)
    d=np.linalg.det(V)**(1/15); aa=np.trace(V); e=np.linalg.eigvalsh(V)[-1]
    M=np.array([[moment(a+b,region,2) for b in P] for a in P]); m=np.array([moment(a,region,2) for a in P]); f0=np.r_[1,np.zeros(14)]; Md=M-np.outer(m,f0)-np.outer(f0,m)+np.outer(f0,f0)
    actual=np.array([d,aa,e]); max_criteria=max(max_criteria,np.max(np.abs(actual-pub[idx])))
    rows.append(dict(design=name,runs=n,rank=np.linalg.matrix_rank(A),pure_error_df=n-len(np.unique(Z,axis=0)),D_raw=d,A_raw=aa,E_raw=e,D_published=pub[idx,0],A_published=pub[idx,1],E_published=pub[idx,2],I_scaled=n*np.sum(V*M),ID_scaled=n*np.sum(V*Md)))
assert all(r['runs']==32 and r['rank']==15 for r in rows)
assert np.max(np.abs(matrices[4]-matrices[6]))<1e-12
with (out/'aftab_design_reference.csv').open('w') as f:
    w=csv.DictWriter(f,fieldnames=rows[0]);w.writeheader();w.writerows(rows)
# compare analytic moments against product Gauss-Legendre integration for cube, and Monte Carlo ball
max_cube=0.; max_ball=0.; max_joint=0.; cover=[]
for k in (2,3,4):
    P=basis(k); moment_mat=np.array([[moment(a+b,'cube',1) for b in P] for a in P]); q,w=np.polynomial.legendre.leggauss(4); z=np.array(list(it.product(q,repeat=k))); wt=np.prod(np.array(list(it.product(w/2,repeat=k))),axis=1); A=X(z,P); max_cube=max(max_cube,np.max(np.abs(A.T@(A*wt[:,None])-moment_mat)))
    z=rng.normal(size=(200000,k));z=z/np.linalg.norm(z,axis=1)[:,None]*rng.uniform(size=(len(z),1))**(1/k);A=X(z,P);M=np.array([[moment(a+b,'sphere',1) for b in P] for a in P]);max_ball=max(max_ball,np.max(np.abs(A.T@A/len(A)-M)))
# joint Gaussian covariance algebra and fixed-design percentile coverage illustration (not optimum coverage)
for i in range(12):
    n=36; q=3; A=np.column_stack([np.ones(n),rng.uniform(-1,1,(n,2))]); E=rng.normal(size=(n,q))@np.array([[1,.5,.2],[0,.8,.4],[0,0,.7]]); B=lstsq(A,E)[0]; R=E-A@B; S=R.T@R/(n-3); vals,V=np.linalg.eigh(S); root=np.diag(np.sqrt(vals))@V.T; max_joint=max(max_joint,np.max(np.abs(root.T@root-S)))
# coverage of marginal intercepts under known fixed linear model, parametric plug-in bootstrap
A=np.column_stack([np.ones(40),np.linspace(-1,1,40)]); inv=np.linalg.inv(A.T@A); beta=np.array([[1.,2.],[.5,-.3]]); Sigma=np.array([[1.,.6],[.6,1.5]])
for i in range(240):
    Y=A@beta+rng.multivariate_normal(np.zeros(2),Sigma,len(A)); bh=inv@A.T@Y; E=Y-A@bh; S=E.T@E/(len(A)-2); draws=bh[0]+rng.multivariate_normal(np.zeros(2),inv[0,0]*S,499);lo,hi=np.quantile(draws,[.025,.975],axis=0);cover.append((lo<=beta[0])&(hi>=beta[0]))
rot_spread={}
for k in (2,3,4):
    P=basis(k); U=rng.normal(size=(2000,k)); U/=np.linalg.norm(U,axis=1)[:,None]; F=X(U,P)
    for label,alpha in [('rotatable',(2**k)**.25),('face',1)]:
        D=np.vstack([subset(k,k),subset(k,1,alpha),np.zeros((5,k))]); V=np.linalg.inv(X(D,P).T@X(D,P)); v=np.einsum('ij,jk,ik->i',F,V,F); rot_spread[f'{k}_{label}']=float(np.ptp(v)/np.mean(v))
assert all(rot_spread[f'{k}_rotatable']<1e-12 and rot_spread[f'{k}_face']>1e-3 for k in (2,3,4))
res={'rotatability_radial_reference':rot_spread,'theoretical_designs':len(rows),'all_full_rank':True,'max_DEA_raw_difference_vs_published':max_criteria,'max_cube_moment_difference':max_cube,'max_ball_monte_carlo_difference':max_ball,'max_covariance_root_difference':max_joint,'coverage_scenarios':240,'coverage_replicates_each':499,'marginal_intercept_coverage':np.mean(cover,axis=0).tolist(),'scope':'Python independent reference; no R functions or PSOCK executed; coverage only for regular intercept, not optimum coordinates.'}
assert max_cube<1e-12 and max_ball<.01 and max_joint<1e-12
(out/'math_validation.json').write_text(json.dumps(res,indent=2)+'\n'); print(json.dumps(res,indent=2))
