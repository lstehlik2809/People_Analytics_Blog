"""Posterior contrasts and importance-reweighted hyperprior sensitivity."""
from pathlib import Path
import json,itertools
import numpy as np
import pandas as pd
from scipy.special import expit,logsumexp
from scipy.stats import halfnorm
from numpy.polynomial.hermite import hermgauss
from common import OUT,TRAITS

PAIRS=[('extraversion','conscientiousness'),('conscientiousness','agreeableness'),('neuroticism','conscientiousness')]

def weighted_quantile(values,weights,quantiles):
    order=np.argsort(values);v=values[order];w=weights[order]
    c=np.cumsum(w)-.5*w
    c/=weights.sum()
    return np.interp(quantiles,c,v)

def load_global(name):
    f=np.load(OUT/f'{name}_draws.npz')
    out={}
    for k in ['beta','gamma','sigma','cutpoints','tau']:
        if k in f:
            a=f[k];out[k]=a.reshape((-1,)+a.shape[2:])
    f.close();return out

def mean_score_contrast(samples,human,ai,n_quad=30):
    """New-group expected score, other humans at means and AI traits randomized.

    Average over all 16 other-AI profiles and independent Normal group intercepts.
    Difference-in-differences between H=+1 and H=-1 SD, divided by two.
    This is illustrative model-based moderation, not a learned policy value.
    """
    hi=TRAITS.index(human);aj=TRAITS.index(ai)
    oth=[j for j in range(5) if j!=aj]
    profiles=[]
    for h in [-1.,1.]:
        for a in [-.5,.5]:
            for other in itertools.product([-.5,.5],repeat=4):
                hh=np.zeros(5);hh[hi]=h;aa=np.zeros(5);aa[aj]=a;aa[oth]=other
                profiles.append(np.r_[hh,aa,np.outer(hh,aa).ravel()])
    x=np.array(profiles)
    nodes,weights=hermgauss(n_quad);weights=weights/np.sqrt(np.pi)
    vals=[]
    for start in range(0,len(samples['gamma']),200):
        beta=samples['beta'][start:start+200];gam=samples['gamma'][start:start+200]
        eta=beta@x[:,:10].T+gam@x[:,10:].T
        sig=np.sqrt((samples['sigma'][start:start+200]**2).sum(axis=1))
        latent=eta[:,:,None]+np.sqrt(2)*sig[:,None,None]*nodes[None,None,:]
        score=1+(expit(latent[:,:,:,None]-samples['cutpoints'][start:start+200,None,None,:]).sum(axis=3)*weights).sum(axis=2)
        m=score.reshape(len(score),2,2,16).mean(axis=3)
        vals.append(((m[:,1,1]-m[:,1,0])-(m[:,0,1]-m[:,0,0]))/2)
    return np.concatenate(vals)

def main():
    primary=load_global('primary');tau=primary['tau'];g=primary['gamma']
    sensitivity=[];weight_audit=[]
    for scale in [.15,.3,.6]:
        lw=halfnorm.logpdf(tau,scale=scale)-halfnorm.logpdf(tau,scale=.3);lw-=logsumexp(lw);w=np.exp(lw)
        weight_audit.append({'tau_prior_scale':scale,'importance_weight_ess':float(1/np.sum(w*w)),
                             'draws':len(w),'largest_normalized_weight':float(w.max())})
        if 1/np.sum(w*w)<.5*len(w):raise RuntimeError('Importance sensitivity needs a refit: poor overlap')
        for k in range(25):
            q=weighted_quantile(g[:,k],w,[.025,.5,.975]);i,j=divmod(k,5)
            sensitivity.append(dict(tau_prior_scale=scale,human=TRAITS[i],ai=TRAITS[j],lower=q[0],median=q[1],upper=q[2],prob_negative=float(w[g[:,k]<0].sum())))
    pd.DataFrame(sensitivity).to_csv(OUT/'hyperprior_sensitivity.csv',index=False)
    (OUT/'hyperprior_sensitivity_diagnostics.json').write_text(json.dumps({'method':'Importance reweighting of same posterior draws by HalfNormal prior density ratio. Weight ESS is overlap diagnostics, not MCMC ESS; use alongside sampling ESS.','scenarios':weight_audit},indent=2))
    pred=[];convergence=[]
    for name in ['primary','diffuse']:
        sam=primary if name=='primary' else load_global(name)
        for h,a in PAIRS:
            v=mean_score_contrast(sam,h,a)
            # Numerical integration verification is independent of MCMC checks.
            sub={k:t[::40] for k,t in sam.items()}
            check=np.max(np.abs(mean_score_contrast(sub,h,a,30)-mean_score_contrast(sub,h,a,50)))
            if check>.0001:raise RuntimeError(f'Quadrature not converged: {check}')
            convergence.append({'model':name,'human':h,'ai':a,'max_abs_30_vs_50_point_difference':float(check)})
            pred.append(dict(model=name,human=h,ai=a,median=float(np.median(v)),mean=float(v.mean()),lower=float(np.quantile(v,.025)),upper=float(np.quantile(v,.975)),prob_negative=float((v<0).mean())))
    pd.DataFrame(pred).to_csv(OUT/'marginal_score_contrasts.csv',index=False)
    (OUT/'marginal_contrast_audit.json').write_text(json.dumps({'definition':'New-group expected rounded score contrast: ([AI high-low at human +1SD]-[AI high-low at human -1SD])/2, averaging all16 other AI conditions; other human traits at creator means. Group effects integrated independently under fitted normal distributions. Illustrative model prediction, not policy value.','quadrature':convergence},indent=2))
    all_m=[]
    for name in ['hierarchical','primary','diffuse']:
        d=pd.read_csv(OUT/f'{name}_interactions.csv');d['model']=name;all_m.append(d)
    combined=pd.concat(all_m,ignore_index=True);combined.to_csv(OUT/'bayesian_model_comparison.csv',index=False)
    # Reweighting the broad-hyperprior setup, and checking an independently fitted
    # broad main/RE prior model, answer two different sensitivity questions.
    (OUT/'summary.json').write_text(json.dumps({'primary_intervals_including_zero':int(((all_m[1].lower<=0)&(all_m[1].upper>=0)).sum()),'diffuse_intervals_including_zero':int(((all_m[2].lower<=0)&(all_m[2].upper>=0)).sum()),'tau_median':float(np.median(tau)),'tau_95_interval':np.quantile(tau,[.025,.975]).tolist(),'headline_marginal_contrasts':pred,'hyperprior_weight_checks':weight_audit},indent=2))
    print(pd.DataFrame(pred).to_string(index=False),flush=True)
    print('Completed: hyperprior and marginal-score sensitivity summaries',flush=True)

if __name__=='__main__':main()
