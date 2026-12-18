"""Arms on identical parameter sets: soup start with the machine barrier, soup start without it, and no path (every encoding seeded at once)."""
import sys, json, numpy as np
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from engine3 import *
def draw(seed):
    r=np.random.default_rng(30_000+seed); lu=lambda a,b: float(np.exp(r.uniform(np.log(a),np.log(b))))
    c=r.uniform(.5,1.5); q=r.uniform(1,2)
    return dict(a0=r.uniform(2.7,4.7),a1=r.uniform(6,9),odd=lu(1,5),bits=lu(5,100),core=lu(.02,.5),      # error 3-17% without a machine, 0.04-0.7% at top grade (A=4)
        hill=r.uniform(1.5,3),nh=r.uniform(6,14),dir=r.uniform(.2,.8),A0=r.uniform(2,4),ha=r.uniform(2,5),cap='usable',
        greq={L:1.5+c*(L-2)**q for L in range(2,8)},c=c,q=q,sharp=r.uniform(1.5,4),
        oA=lu(.02,.3),oG=lu(.02,.5),oH=lu(.02,.3),oM=lu(.01,.15),tau=lu(.002,.1),nu=1e-6,dz=.05,chiL=r.uniform(0,1))
# arm name = changes to the full model joined by '+': nofold (more letters do not improve the machine), nobarrier (reading longer words needs no
# better machine), nopath (every encoding seeded at once), step3 (word step is 3 from the start, only the meanings grow)
ARMS=('full','full+nopath','nofold','nofold+nobarrier','nofold+nopath','nofold+step3')
def job(a):
    seed,arm,epochs,every=a; p=draw(seed); on=arm.split('+')
    if 'nobarrier' in on: p['greq']={L:1.5 for L in range(2,8)}
    if 'nofold' in on: p['A0']=0
    ok=build(p)[1]
    starts=None
    if 'nopath' in on: starts=[(0,a,l,m,g) for a in range(len(AS)) for l in range(len(LS)) for m in range(len(MS)) for g in range(G) if ok[a,l,m]]
    if 'step3' in on: starts=[(0,5,2,4,0)]
    s,f=simulate(p,epochs=epochs,dt=8,every=every,seed=seed,starts=starts); path=[]
    d=[[x if isinstance(x,str) else float(x) for x in r] for r in describe(s,f,every)]
    for r in d:
        if r[1]=='extinct' or not path or path[-1][1:5]!=r[1:5]: path.append(r)
    ka,_,_,_=build(p); b=np.unravel_index(ka.argmax(),SHAPE)
    return dict(seed=seed,arm=arm,p=p,path=path,end=d[-1],opt=[int(AS[b[1]]),int(LS[b[2]]),int(MS[b[3]]),int(b[4]),float(Z[b[0]])])
if __name__=='__main__':
    n,epochs,every,procs,out=int(sys.argv[1]),int(sys.argv[2]),int(sys.argv[3]),int(sys.argv[4]),sys.argv[5]
    seeds=json.load(open('viable.json'))[:n]                      # written by static4.py: sets in which storing information can pay at all
    jobs=[(s,a,epochs,every) for s in seeds for a in ARMS]
    with ProcessPoolExecutor(procs) as ex: res=list(ex.map(job,jobs))
    json.dump(res,open(out,'w'))
    for arm in ARMS:
        R=[r for r in res if r['arm']==arm]; E=[r for r in R if r['end'][1]!='extinct']
        print(arm,'runs',len(R),'extinct',len(R)-len(E),'| end (A,L)',Counter((int(r['end'][1]),int(r['end'][2])) for r in E).most_common(8))
        print('   end L',sorted(Counter(int(r['end'][2]) for r in E).items()),'| optimum L',sorted(Counter(r['opt'][1] for r in E).items()),'| at optimum (A,L)',sum([int(r['end'][1]),int(r['end'][2])]==r['opt'][:2] for r in E))
