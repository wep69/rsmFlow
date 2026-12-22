"""Audit saved independent Python pilot results, not the R implementation.
Usage: python audit_phase09_evidence.py EVIDENCE_ROOT OUTPUT_JSON
EVIDENCE_ROOT contains phase09a_evidence ... phase09d_evidence.
"""
import json, sys
from pathlib import Path
import numpy as np
import pandas as pd
root, out = map(Path, sys.argv[1:])
paths = {p: root / f'phase09{p}_evidence' for p in 'abcd'}
report = {}
def read(p, name): return pd.read_csv(paths[p]/name)
def meta(p): return json.loads((paths[p]/'math_validation.json').read_text())
def compare(a,b,keys):
    a=a.sort_values(keys).reset_index(drop=True); b=b.sort_values(keys).reset_index(drop=True)
    pd.testing.assert_frame_equal(a,b,check_dtype=False,check_exact=False,rtol=1e-10,atol=1e-12)
    return len(a)
a=meta('a'); assert a['scenarios']==80 and all(d['rank']==(d['k']+1)*(d['k']+2)//2 for d in a['full_rank_designs'])
assert max(a[k] for k in ['max_analytic_maximum_gap','max_grid_excess','max_ols_prediction_gap','max_metric_gap'])<=a['tolerance']
report['09A']={'saved_math_record_checked':True,'raw_pilot_available':False,'R_runtime':'not_run'}
b=read('b','python_pilot.csv'); keys=['scenario','replicate','method']; assert not b.duplicated(keys).any()
assert len(b)==4800 and b.scenario.nunique()==80 and (b.groupby(['scenario','replicate']).method.nunique()==6).all()
assert np.isfinite(b[['grid_rmse','grid_mae','regret']]).all().all() and (b[['grid_rmse','grid_mae','regret']]>=0).all().all()
assert (b.grid_rmse+1e-12>=b.grid_mae).all()
s=b.groupby(['truth_type','method'],as_index=False).agg(n=('grid_rmse','size'),mean_rmse=('grid_rmse','mean'),mean_regret=('regret','mean'),mean_rank=('rank','mean'))
n1=compare(s,read('b','python_pilot_summary.csv'),['truth_type','method'])
base=b[b.method=='fixed'][['scenario','replicate','grid_rmse','regret']]; d=b[b.method!='fixed'].merge(base,on=['scenario','replicate'],validate='many_to_one',suffixes=('','_base'))
d['grid_rmse_delta']=d.grid_rmse-d.grid_rmse_base; d['regret_delta']=d.regret-d.regret_base
p=d.groupby(['scenario','method'],as_index=False).agg(n=('grid_rmse_delta','size'),rmse_difference=('grid_rmse_delta','mean'),rmse_mcse=('grid_rmse_delta',lambda v:v.std(ddof=1)/np.sqrt(len(v))),regret_difference=('regret_delta','mean'),regret_mcse=('regret_delta',lambda v:v.std(ddof=1)/np.sqrt(len(v))))
n2=compare(p,read('b','python_paired.csv'),['scenario','method'])
report['09B']={'raw_rows':len(b),'summary_rows_recomputed':n1,'paired_rows_recomputed':n2,'R_runtime':'not_run'}
c=read('c','aftab_nested_summary.csv'); f=read('c','aftab_fold_status.csv'); t=read('c','aftab_inner_tuning.csv'); m=meta('c')
assert not f.duplicated(['design','fold','method']).any() and not t.duplicated(['design','fold','method','lambda_']).any()
assert len(f)==m['outer_fits_requested']==48 and (f.status=='failed').sum()==m['outer_failed']==5 and (f.status=='iteration_limit').sum()==m['outer_iteration_limited']==6
assert len(t)==m['inner_candidates']==108 and t.failed.sum()==m['inner_failed'] and t.iteration_limited.sum()==m['inner_iteration_limited']
assert len(c)==16 and not c.duplicated(['design','method']).any() and c.requested.sum()==512 and c.valid.sum()==454
assert ((c.valid<=c.requested)&(c.common<=c.valid)).all() and c.rmse.notna().equals(c.valid==c.requested)
fcounts=f.assign(failed_folds=(f.status=='failed').astype(int),iteration_limited=(f.status=='iteration_limit').astype(int)).groupby(['design','method'],as_index=False)[['failed_folds','iteration_limited']].sum()
compare(fcounts,c[['design','method','failed_folds','iteration_limited']],['design','method'])
report['09C']={'outer_status_rows':len(f),'inner_tuning_rows':len(t),'summary_rows':len(c),'failed_outer':5,'iteration_limited_outer':6,'valid_predictions':454,'requested_predictions':512,'prediction_level_RMSE_recomputed':False,'reason':'outer prediction rows not retained in this evidence archive','R_runtime':'not_run'}
d=read('d','python_coverage_raw.csv'); m=meta('d'); keys=['k','geometry','sigma','heteroscedastic','method','statistic']; assert not d.duplicated(keys+['replicate']).any()
assert len(d)==m['intervals']==17920 and (d.lower<=d.upper).all()
np.testing.assert_allclose(d.width,d.upper-d.lower,atol=1e-12)
eps=np.where(d.statistic.str.contains('_x'),1e-10,0); actual=(d.truth>=d.lower-eps)&(d.truth<=d.upper+eps)
assert (actual==d.covered).all()
g=d.groupby(keys,as_index=False).agg(requested=('covered','size'),coverage=('covered','mean'),mean_width=('width','mean'),mean_boundary_mass=('boundary_mass','mean'));g['mcse']=np.sqrt(g.coverage*(1-g.coverage)/g.requested)
n3=compare(g,read('d','python_coverage_summary.csv'),keys)
d['target']=np.where(d.statistic.str.contains('_x'),'coordinate','value'); geo=d.groupby(['geometry','method','target'],as_index=False).agg(coverage=('covered','mean'),mean_width=('width','mean')); n4=compare(geo,read('d','python_coverage_geometry.csv'),['geometry','method','target'])
report['09D']={'interval_rows':len(d),'summary_rows_recomputed':n3,'geometry_rows_recomputed':n4,'scenario_target_cells_below_nominal':int((g.coverage<m['nominal']).sum()),'scenario_target_cells':len(g),'coverage_min':float(g.coverage.min()),'coverage_max':float(g.coverage.max()),'R_runtime':'not_run','scientific_coverage_gate':'open'}
report['conclusion']='Saved evidence arithmetic and internal consistency verified; no new simulation or R execution.'
out.write_text(json.dumps(report,indent=2)+'\n');print(json.dumps(report,indent=2))
