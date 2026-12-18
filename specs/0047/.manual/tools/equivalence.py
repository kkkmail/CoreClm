"""Is one Poisson draw per cell (engine4.run) the same process as one draw per flow (engine3.run, as in SimpleEvolutionModel)? Same parameters, many random seeds."""
import sys
from concurrent.futures import ProcessPoolExecutor
import engine3
from engine4 import *
EP,EV=32_000,8_000
def job(a):
    kind,seed=a; p=draw(0); ka,ok,dest,pr=build(p); st=np.array([np.ravel_multi_index((0,5,0,4,0),SHAPE)],np.int64)
    s,f=(engine3.run if kind=='old' else run)((K0*ka).ravel(),np.full(ka.size,G0),dest,pr,st,1000,1e18,EP,8,EV,seed)
    s=np.asarray(s,float).reshape((-1,)+SHAPE); t=s.sum((1,2,3,4,5)); am=(s.sum((1,3,4,5))@np.log2(AS))/t; gm=(s.sum((1,2,3,4))@np.arange(G))/t
    return kind,seed,np.concatenate([am[1:],gm[1:]])
if __name__=='__main__':
    n,procs=int(sys.argv[1]),int(sys.argv[2])
    with ProcessPoolExecutor(procs) as ex: res=list(ex.map(job,[(k,s) for s in range(n) for k in ('old','new')]))
    o,w=(np.array([x for k,_,x in res if k==q]) for q in ('old','new')); lab=[f'{q} at {e//1000}k' for q in ('mean log2 A','mean grade') for e in range(EV,EP+1,EV)]
    for i,l in enumerate(lab):
        d=w[:,i].mean()-o[:,i].mean(); se=(w[:,i].var(ddof=1)/n+o[:,i].var(ddof=1)/n)**.5
        print(f'{l:20s} old {o[:,i].mean():.3f} sd {o[:,i].std(ddof=1):.3f} | new {w[:,i].mean():.3f} sd {w[:,i].std(ddof=1):.3f} | difference {d:+.3f} = {d/se:+.1f} standard errors')
