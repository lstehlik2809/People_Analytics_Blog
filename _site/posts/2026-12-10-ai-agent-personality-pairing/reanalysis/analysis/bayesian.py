"""Bayesian crossed-intercept ordinal-logit reanalysis, with auditable diagnostics.

Run with the project virtualenv. No data are simulated for inference. The factor
likelihood below is algebraically identical to OrderedLogistic.log_prob but only
evaluates the observed category, avoiding an N x 7 probability matrix in NUTS.
"""
import os
os.environ.setdefault('XLA_FLAGS','--xla_force_host_platform_device_count=4 --xla_cpu_multi_thread_eigen=false')
os.environ.setdefault('OMP_NUM_THREADS','1')
os.environ.setdefault('OPENBLAS_NUM_THREADS','1')
os.environ.setdefault('JAX_ENABLE_X64','True')
import argparse,json,time
import numpy as np
import pandas as pd
import scipy.special as sp
import scipy.stats as st
import jax
import jax.numpy as jnp
import numpyro
import numpyro.distributions as dist
from numpyro.infer import MCMC,NUTS,init_to_median
from numpyro.diagnostics import split_gelman_rubin,effective_sample_size
from common import load_data,OUT,TRAITS

def ordinal_logp(eta,cuts,y):
    lo=cuts[jnp.maximum(y-1,0)]
    hi=cuts[jnp.minimum(y,5)]
    gap=jnp.where((y>0)&(y<6),lo-hi,-1.)
    inside=jax.nn.log_sigmoid(hi-eta)+jax.nn.log_sigmoid(eta-lo)+jnp.log(-jnp.expm1(gap))
    return jnp.where(y==0,jax.nn.log_sigmoid(cuts[0]-eta),
           jnp.where(y==6,jax.nn.log_sigmoid(eta-cuts[5]),inside))

def model(x,creator,ad,rater,y,n_ad,n_rater,shrink=True,tau_scale=.3,main_scale=.5,group_scale=.75):
    beta=numpyro.sample('beta',dist.Normal(0.,main_scale).expand([10]).to_event(1))
    if shrink:
        tau=numpyro.sample('tau',dist.HalfNormal(tau_scale))
        z_gamma=numpyro.sample('z_gamma',dist.Normal(0.,1.).expand([25]).to_event(1))
        gamma=numpyro.deterministic('gamma',tau*z_gamma)
    else:
        gamma=numpyro.sample('gamma',dist.Normal(0.,1.).expand([25]).to_event(1))
    ref_probs=numpyro.sample('ref_probs',dist.Dirichlet(jnp.ones(7)))
    cdf=jnp.cumsum(ref_probs)[:-1]
    cuts=numpyro.deterministic('cutpoints',jnp.log(cdf)-jnp.log1p(-cdf))
    scales=numpyro.sample('sigma',dist.HalfNormal(group_scale).expand([3]).to_event(1))
    z_creator=numpyro.sample('z_creator',dist.Normal(0.,1.).expand([x.shape[0]]).to_event(1))
    z_ad=numpyro.sample('z_ad',dist.Normal(0.,1.).expand([n_ad]).to_event(1))
    z_rater=numpyro.sample('z_rater',dist.Normal(0.,1.).expand([n_rater]).to_event(1))
    creator_eta=x[:,:10]@beta+x[:,10:]@gamma+scales[0]*z_creator
    eta=creator_eta[creator]+scales[1]*z_ad[ad]+scales[2]*z_rater[rater]
    numpyro.factor('observed_rating',ordinal_logp(eta,cuts,y).sum())

def rank_diagnostics(a):
    """Rank-normalized and folded split-Rhat; bulk ESS and 5/95% tail ESS.

    Following rank normalization (Blom offset) and split-chain conventions.
    numpyro provides autocorrelation-based ESS and the split-Rhat calculation.
    """
    a=np.asarray(a)
    shape=a.shape
    flat=a.reshape(shape[0]*shape[1],-1)
    ranks=st.rankdata(flat,axis=0,method='average')
    z=st.norm.ppf((ranks-.375)/(len(flat)+.25)).reshape(shape)
    folded=np.abs(flat-np.median(flat,axis=0))
    fr=st.rankdata(folded,axis=0,method='average')
    fz=st.norm.ppf((fr-.375)/(len(flat)+.25)).reshape(shape)
    rh=np.maximum(np.asarray(split_gelman_rubin(z)),np.asarray(split_gelman_rubin(fz)))
    n=shape[1]//2
    def split(v):return np.concatenate([v[:,:n],v[:,-n:]],axis=0)
    bulk=np.asarray(effective_sample_size(split(z)))
    lo,hi=np.quantile(a,[.05,.95],axis=(0,1))
    tail=np.minimum(np.asarray(effective_sample_size(split((a<=lo).astype(float)))),
                    np.asarray(effective_sample_size(split((a>=hi).astype(float)))))
    return rh,bulk,tail

def predictive_checks(samples,x,ci,adi,ri,y,seed=20261210,draws=200):
    rng=np.random.default_rng(seed)
    s={k:np.asarray(v).reshape((-1,)+v.shape[2:]) for k,v in samples.items()}
    picks=np.linspace(0,len(s['beta'])-1,draws,dtype=int)
    counts=np.bincount(y,minlength=7)/len(y)
    sim_props=[];sim_creator_sd=[];sim_rater_sd=[];sim_ad_sd=[]
    def groupmean_sd(v,idx):
        return float(np.std(np.bincount(idx,weights=v)/np.bincount(idx),ddof=1))
    for k in picks:
        sig=s['sigma'][k]
        ce=x[:,:10]@s['beta'][k]+x[:,10:]@s['gamma'][k]+sig[0]*s['z_creator'][k]
        eta=ce[ci]+sig[1]*s['z_ad'][k][adi]+sig[2]*s['z_rater'][k][ri]
        latent=eta+rng.logistic(size=len(eta))
        ys=(latent[:,None]>s['cutpoints'][k]).sum(axis=1)
        sim_props.append(np.bincount(ys,minlength=7)/len(ys))
        sim_creator_sd.append(groupmean_sd(ys,ci));sim_rater_sd.append(groupmean_sd(ys,ri));sim_ad_sd.append(groupmean_sd(ys,adi))
    sims=np.array(sim_props)
    pp=[]
    for j in range(7):
        pp.append({'score':j+1,'observed':float(counts[j]),'predicted_median':float(np.median(sims[:,j])),
            'lower':float(np.quantile(sims[:,j],.025)),'upper':float(np.quantile(sims[:,j],.975))})
    groups={}
    for name,obs,sim in [('creator_mean_sd',groupmean_sd(y,ci),sim_creator_sd),('rater_mean_sd',groupmean_sd(y,ri),sim_rater_sd),('ad_mean_sd',groupmean_sd(y,adi),sim_ad_sd)]:
        groups[name]={'observed':obs,'predicted_median':float(np.median(sim)),
            'lower':float(np.quantile(sim,.025)),'upper':float(np.quantile(sim,.975))}
    return pp,groups

def prior_predictive(x,ci,adi,ri,draws=200,main_scale=.5,group_scale=.75):
    rng=np.random.default_rng(20261211);props=[]
    for _ in range(draws):
        beta=rng.normal(scale=main_scale,size=10);tau=abs(rng.normal(scale=.3));g=rng.normal(scale=tau,size=25)
        scales=abs(rng.normal(scale=group_scale,size=3));p=rng.dirichlet(np.ones(7));cdf=np.cumsum(p)[:-1];cuts=sp.logit(cdf)
        ce=x[:,:10]@beta+x[:,10:]@g+scales[0]*rng.normal(size=len(x))
        eta=ce[ci]+scales[1]*rng.normal(size=adi.max()+1)[adi]+scales[2]*rng.normal(size=ri.max()+1)[ri]
        y=(eta[:,None]+rng.logistic(size=len(eta))[:,None]>cuts).sum(axis=1)
        props.append(np.bincount(y,minlength=7)/len(y))
    props=np.array(props)
    return [{'score':j+1,'median':float(np.median(props[:,j])),'lower':float(np.quantile(props[:,j],.025)),'upper':float(np.quantile(props[:,j],.975))} for j in range(7)]

def main():
    ap=argparse.ArgumentParser();ap.add_argument('--name',default='primary');ap.add_argument('--diffuse',action='store_true');ap.add_argument('--warmup',type=int,default=1000);ap.add_argument('--draws',type=int,default=1000);ap.add_argument('--seed',type=int,default=20261210);ap.add_argument('--main-scale',type=float,default=.5);ap.add_argument('--group-scale',type=float,default=.75);args=ap.parse_args()
    frame,creators,x,ci,adi,ri,audit=load_data(); y=frame.rounded.to_numpy()-1
    # Numerically verify the optimized likelihood and its gradient on every category.
    et=jnp.linspace(-4,4,14);cuts=jnp.array([-2.,-1.,-.3,.5,1.3,2.4]);yt=jnp.arange(14)%7
    np.testing.assert_allclose(ordinal_logp(et,cuts,yt),dist.OrderedLogistic(et,cuts).log_prob(yt),rtol=1e-10,atol=1e-10)
    np.testing.assert_allclose(jax.grad(lambda c:ordinal_logp(et,c,yt).sum())(cuts),jax.grad(lambda c:dist.OrderedLogistic(et,c).log_prob(yt).sum())(cuts),rtol=1e-10,atol=1e-10)
    print('LIKELIHOOD VERIFIED. Fitting',args.name,'N=',len(y),'groups=',[len(creators),adi.max()+1,ri.max()+1], 'devices=',jax.devices(),flush=True)
    if not args.diffuse:
        (OUT/(args.name+'_prior_predictive.json')).write_text(json.dumps(prior_predictive(x,ci,adi,ri,main_scale=args.main_scale,group_scale=args.group_scale),indent=2))
    kernel=NUTS(model,target_accept_prob=.9,max_tree_depth=10,init_strategy=init_to_median(num_samples=10))
    mcmc=MCMC(kernel,num_warmup=args.warmup,num_samples=args.draws,num_chains=4,chain_method='parallel',progress_bar=True)
    start=time.monotonic()
    mcmc.run(jax.random.PRNGKey(args.seed),jnp.asarray(x),jnp.asarray(ci),jnp.asarray(adi),jnp.asarray(ri),jnp.asarray(y),int(adi.max()+1),int(ri.max()+1),shrink=not args.diffuse,main_scale=args.main_scale,group_scale=args.group_scale,extra_fields=('diverging','num_steps','accept_prob','energy','potential_energy'))
    elapsed=time.monotonic()-start
    samples={k:np.asarray(v) for k,v in mcmc.get_samples(group_by_chain=True).items()}
    extra={k:np.asarray(v) for k,v in mcmc.get_extra_fields(group_by_chain=True).items()}
    np.savez_compressed(OUT/(args.name+'_draws.npz'),**samples)
    np.savez_compressed(OUT/(args.name+'_extra.npz'),**extra)
    # Global variables: detailed diagnostics. Random effects: check all in chunks.
    diag_rows=[];max_rhat=0.;min_bulk=float('inf');min_tail=float('inf')
    for key in ['beta','gamma','sigma','cutpoints']+([] if args.diffuse else ['tau']):
        a=samples[key];r,b,t=rank_diagnostics(a)
        af=a.reshape(a.shape[0],a.shape[1],-1)
        for j in range(af.shape[-1]):
            av=af[:,:,j].ravel();rr=float(np.ravel(r)[j]);bb=float(np.ravel(b)[j]);tt=float(np.ravel(t)[j])
            diag_rows.append(dict(parameter=f'{key}[{j}]',mean=float(av.mean()),median=float(np.median(av)),sd=float(av.std(ddof=1)),lower=float(np.quantile(av,.025)),upper=float(np.quantile(av,.975)),rhat=rr,ess_bulk=bb,ess_tail=tt))
            max_rhat=max(max_rhat,rr);min_bulk=min(min_bulk,bb);min_tail=min(min_tail,tt)
    globals_summary={'max_rhat':max_rhat,'min_ess_bulk':min_bulk,'min_ess_tail':min_tail}
    re_summary={}
    for key in ['z_creator','z_ad','z_rater']:
        rs=[];bs=[];ts=[]
        for stt in range(0,samples[key].shape[2],200):
            r,b,t=rank_diagnostics(samples[key][:,:,stt:stt+200]);rs.extend(np.ravel(r));bs.extend(np.ravel(b));ts.extend(np.ravel(t))
        re_summary[key]={'max_rhat':float(max(rs)),'min_ess_bulk':float(min(bs)),'min_ess_tail':float(min(ts)),'rhat_over_1_01':int(sum(np.array(rs)>1.01))}
    energy=extra['energy'];bfmi=np.mean(np.diff(energy,axis=1)**2,axis=1)/np.var(energy,axis=1)
    diagnostics={'name':args.name,'numpyro_version':numpyro.__version__,'jax_version':jax.__version__,'seed':args.seed,'main_prior_scale':args.main_scale,'group_prior_scale':args.group_scale,'interaction_prior':'Normal(0,tau), tau~HalfNormal(.3)' if not args.diffuse else 'Normal(0,1)','chains':4,'warmup_per_chain':args.warmup,'draws_per_chain':args.draws,'elapsed_seconds':elapsed,'global_parameters':globals_summary,'random_effects':re_summary,'divergences':int(extra['diverging'].sum()),'tree_depth_limit_events':int((extra['num_steps']>=1023).sum()),'mean_accept_prob':float(extra['accept_prob'].mean()),'energy_bfmi_by_chain':bfmi.tolist()}
    pd.DataFrame(diag_rows).to_csv(OUT/(args.name+'_diagnostics.csv'),index=False)
    (OUT/(args.name+'_diagnostics.json')).write_text(json.dumps(diagnostics,indent=2))
    g=samples['gamma'].reshape(-1,25);rows=[]
    for k in range(25):
        i,j=divmod(k,5);v=g[:,k]
        rows.append(dict(human=TRAITS[i],ai=TRAITS[j],mean=float(v.mean()),median=float(np.median(v)),lower=float(np.quantile(v,.025)),upper=float(np.quantile(v,.975)),prob_positive=float(np.mean(v>0)),prob_negative=float(np.mean(v<0))))
    pd.DataFrame(rows).to_csv(OUT/(args.name+'_interactions.csv'),index=False)
    pp,groups=predictive_checks(samples,x,ci,adi,ri,y)
    pd.DataFrame(pp).to_csv(OUT/(args.name+'_ppc.csv'),index=False)
    (OUT/(args.name+'_ppc_groups.json')).write_text(json.dumps(groups,indent=2))
    print('COMPLETED',json.dumps(diagnostics,indent=2),flush=True)
    print(pd.DataFrame(rows).query("(human=='extraversion' and ai=='conscientiousness') or (human=='conscientiousness' and ai=='agreeableness') or (human=='neuroticism' and ai=='conscientiousness')").to_string(index=False),flush=True)

if __name__=='__main__':main()
