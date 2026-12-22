"""Recompute OLS from supplied Aftab et al. (2026) PDF, appendix pages 14-17.
Usage: python audit_aftab_2026.py INPUT.pdf OUTPUT.csv
Requires Poppler pdftotext, NumPy, SciPy; no PDF or data redistributed.
"""
import sys, subprocess, re, csv
import numpy as np
from scipy.stats import f
text = subprocess.check_output(['pdftotext','-f','14','-l','17','-layout',sys.argv[1],'-'],text=True)
labels=['S4+S1+8S0','S4+2S1','halfS4+halfS3+8S0','S4+halfS4+S1']
ref_r2=[.9917,.9211,.9459,.9592]; ref_mse=[.0158,.0786,.0524,.0113]
result=[]; local_rows=[]
for i,page in enumerate(p for p in text.split('\f') if re.search(r'^\s*1\s+[-−\d]',p,re.M)):
    rows=[l.split() for l in page.replace('−','-').splitlines() if re.match(r'^\s*\d+\s+[-\d]',l)]
    a=np.array(rows,dtype=float)
    assert len(a)==32 and np.array_equal(a[:,0],np.arange(1,33))
    x=a[:,1:5] if a.shape[1]==10 else (a[:,1:5]-[7,2,70,50])/[2,1,20,20]
    y=a[:,-1]; n=len(y)
    local_rows.extend([dict(design=labels[i],run=j+1,x1=x[j,0],x2=x[j,1],x3=x[j,2],x4=x[j,3],y=y[j]) for j in range(n)])
    X=np.column_stack([np.ones(n),x,x*x,*[x[:,j]*x[:,k] for j in range(4) for k in range(j+1,4)]])
    beta=np.linalg.lstsq(X,y,rcond=None)[0]; rank=np.linalg.matrix_rank(X)
    ss=float(np.sum((y-X@beta)**2)); _,inv=np.unique(x,axis=0,return_inverse=True); m=len(set(inv))
    pe=float(sum(np.sum((y[inv==j]-np.mean(y[inv==j]))**2) for j in range(m)))
    dp=n-m; dl=m-rank; F=(ss-pe)/dl/(pe/dp) if dp and dl and pe>0 else np.nan
    result.append(dict(design=labels[i],pdf_page=14+i,n=n,rank=rank,unique=m,df_PE=dp,df_LOF=dl,SSE=ss,SS_PE=pe,SS_LOF=ss-pe,p_LOF=f.sf(F,dl,dp),R2=1-ss/sum((y-y.mean())**2),MSE_n=ss/n,MSE_residual=ss/(n-rank),R2_table6=ref_r2[i],MSE_table6=ref_mse[i],condition_X=np.linalg.cond(X)))
assert len(result)==4
with open(sys.argv[2],'w',newline='',encoding='utf-8') as out:
    w=csv.DictWriter(out,fieldnames=list(result[0])); w.writeheader(); w.writerows(result)

# Optional local extraction for independent R comparison; never bundled by default.
if len(sys.argv)>3:
    with open(sys.argv[3],'w',newline='',encoding='utf-8') as out:
        w=csv.DictWriter(out,fieldnames=list(local_rows[0])); w.writeheader(); w.writerows(local_rows)
