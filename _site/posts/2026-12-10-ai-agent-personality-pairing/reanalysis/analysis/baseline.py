"""Reproduce the original composite ordinal model without clustering."""
import os
os.environ.setdefault('OPENBLAS_NUM_THREADS','1')
os.environ.setdefault('OMP_NUM_THREADS','1')
import json,time
import numpy as np
import pandas as pd
from scipy.stats import norm
from statsmodels.miscmodels.ordinal_model import OrderedModel
from statsmodels.stats.multitest import multipletests
from common import load_data, OUT, HUMAN, AI, INTERACTIONS, TRAITS

if __name__ == '__main__':
    frame,creators,x,ci,adi,ri,audit=load_data()
    design=frame[HUMAN+AI].copy()
    for h in HUMAN:
        for a in AI: design[h+'_x_'+a]=frame[h]*frame[a]
    print('Original ordinal model:',len(frame),'rows;',len(design.columns),'predictors',flush=True)
    start=time.monotonic()
    fit=OrderedModel(frame.rounded,design,distr='logit').fit(method='bfgs',disp=True,maxiter=5000)
    rows=[]
    sd=np.array(list(audit['human_sd'].values()))
    q=multipletests(fit.pvalues.loc[INTERACTIONS],method='fdr_bh')[1]
    for k,name in enumerate(INTERACTIONS):
        i,j=divmod(k,5);b=float(fit.params[name]);se=float(fit.bse[name])
        rows.append(dict(human=TRAITS[i],ai=TRAITS[j],beta_raw=b,se_raw=se,
           beta=b*sd[i],se=se*sd[i],lower=(b-1.95996398454*se)*sd[i],
           upper=(b+1.95996398454*se)*sd[i],p=float(fit.pvalues[name]),q=float(q[k])))
    pd.DataFrame(rows).to_csv(OUT/'original_ordinal.csv',index=False)
    checks=[]
    for h,a,target in [('extraversion','conscientiousness',-.670),('conscientiousness','agreeableness',-.525),('neuroticism','conscientiousness',-.424)]:
        b=float(fit.params[h+'_human_x_'+a+'_model'])
        checks.append(dict(human=h,ai=a,target=target,actual=b,difference=b-target,within_authors_tolerance=abs(b-target)<.02))
    report={'converged':bool(fit.mle_retvals.get('converged',False)), 'elapsed_seconds':time.monotonic()-start,'n':len(frame),'log_likelihood':float(fit.llf),'checks':checks,'parameters':{k:float(v) for k,v in fit.params.items()}}
    (OUT/'original_ordinal.json').write_text(json.dumps(report,indent=2))
    print(json.dumps({k:v for k,v in report.items() if k!='parameters'},indent=2),flush=True)
