"""Three arms on identical parameter sets: soup start with the machine barrier, soup start without it, and no path (every encoding seeded at once)."""
import sys, json, numpy as np
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from engine2 import *
def draw(seed):
    r=np.random.default_rng(10_000+seed); lu=lambda a,b: float(np.exp(r.uniform(np.log(a),np.log(b))))
    pm=r.uniform(.3,2.5); odd=lu(1,5); c=r.uniform(.5,1.5); q=r.uniform(1,2)
    return dict(k4=lu(.002,.03),pmu=pm,odd=odd,mu={A:((A-1)/3)**pm*(odd if A%2 else 1) for A in (2,3,4,6,8,12)},delta=lu(1.5,30),hill=r.uniform(1,3),nh=r.uniform(4,14),
        dir=r.uniform(.2,.8),greq={L:1.5+c*(L-2)**q for L in (2,3,4,5)},c=c,q=q,sharp=r.uniform(1.5,4),
        oA=lu(.02,.3),oG=lu(.02,.5),oH=lu(.02,.3),oM=lu(.01,.15),tau=lu(.002,.1),nu=1e-6,dz=.05,chiL=r.uniform(0,1))
ALL=[(0,a,l,m,g) for a in range(len(AS)) for l in range(len(LS)) for m in range(len(MS)) for g in range(G) if MS[m]<=int(AS[a])**int(LS[l])]
def job(a):
    seed,arm,epochs,every=a; p=draw(seed)
    if arm=='nobarrier': p['greq']={L:1.5 for L in (2,3,4,5)}
    s,f=simulate(p,epochs=epochs,dt=8,every=every,seed=seed,starts=ALL if arm=='nopath' else None); path=[]
    d=[[x if isinstance(x,str) else float(x) for x in r] for r in describe(s,f,every)]
    for r in d:
        if r[1]=='extinct' or not path or path[-1][1:5]!=r[1:5]: path.append(r)
    ka,_,_,_=build(p); b=np.unravel_index(ka.argmax(),SHAPE)
    return dict(seed=seed,arm=arm,p=p,path=path,end=d[-1],opt=[int(AS[b[1]]),int(LS[b[2]]),int(MS[b[3]]),int(b[4]),float(Z[b[0]])])
if __name__=='__main__':
    n,epochs,every,procs,out=int(sys.argv[1]),int(sys.argv[2]),int(sys.argv[3]),int(sys.argv[4]),sys.argv[5]
    jobs=[(s,a,epochs,every) for s in range(n) for a in ('barrier','nobarrier','nopath')]
    with ProcessPoolExecutor(procs) as ex: res=list(ex.map(job,jobs))
    json.dump(res,open(out,'w'))
    for arm in ('barrier','nobarrier','nopath'):
        R=[r for r in res if r['arm']==arm]; E=[r for r in R if r['end'][1]!='extinct']
        print(arm,'runs',len(R),'extinct',len(R)-len(E),'| end (A,L)',Counter((int(r['end'][1]),int(r['end'][2])) for r in E).most_common(8))
        print('   end L',sorted(Counter(int(r['end'][2]) for r in E).items()),'| optimum L',sorted(Counter(r['opt'][1] for r in E).items()),'| at optimum (A,L)',sum([int(r['end'][1]),int(r['end'][2])]==r['opt'][:2] for r in E))
