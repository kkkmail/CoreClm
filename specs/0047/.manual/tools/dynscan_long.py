"""Random parameter sets, full dynamics from the soup (A=12, L=1, M=12, sigma=0, zeta=0). Reports the path of the dominant encoding."""
import sys, json, numpy as np
from concurrent.futures import ProcessPoolExecutor
from engine import *
def draw(seed):
    r=np.random.default_rng(seed); lu=lambda a,b: float(np.exp(r.uniform(np.log(a),np.log(b))))
    pm=r.uniform(.3,2.5); odd=lu(1,5); Lon=r.uniform(.5,3); Loff=r.uniform(3,5.5); g=r.uniform(1.5,5)
    return dict(k4=lu(.002,.03),pmu=pm,mu={A:((A-1)/3)**pm*(odd if A%2 else 1) for A in (2,3,4,6,8,12)},delta=lu(1.5,30),hill=r.uniform(1,3),nh=r.uniform(4,14),
        dir=r.uniform(.2,.8),b={L:float(1/(1+np.exp(-(L-Lon)*g))/(1+np.exp((L-Loff)*g))) for L in (1,2,3,4,5)},
        oA=lu(.02,.3),oH=lu(.02,.3),oM=lu(.01,.15),tau=lu(.002,.1),nu=1e-6,dz=.05,chiL=r.uniform(0,1))
def job(seed):
    p=draw(seed); s,f=simulate(p,epochs=2_000_000,dt=8,every=10_000,seed=seed)
    path=[]
    for r in describe(s,f,10_000):
        if r[1]=='extinct': path.append(r); break
        if not path or path[-1][1:5]!=r[1:5]: path.append(tuple(float(x) for x in r))
    ka,_,_,_=build(p); best=np.unravel_index(ka.argmax(),SHAPE)
    last=describe(s[-1:],f[-1:],0)[0]
    return seed,p,path,[float(x) if not isinstance(x,str) else x for x in last],[int(AS[best[1]]),int(LS[best[2]]),int(MS[best[3]]),int(best[4]),float(Z[best[0]])]
if __name__=='__main__':
    a,b,out=int(sys.argv[1]),int(sys.argv[2]),sys.argv[3]
    with ProcessPoolExecutor(32) as ex: res=list(ex.map(job,range(a,b)))
    json.dump(res,open(out,'w'))
    from collections import Counter
    print('final (A,L):',Counter((int(r[3][1]),int(r[3][2])) for r in res if r[3][1]!='extinct').most_common(12))
    print('static optimum (A,L):',Counter((r[4][0],r[4][1]) for r in res).most_common(12))
    print('final != optimum:',sum((int(r[3][1]),int(r[3][2]))!=(r[4][0],r[4][1]) for r in res if r[3][1]!='extinct'),'of',len(res))
    for r in res[:14]: print(r[0],'->'.join(f"{int(x[1])}x{int(x[2])} M{int(x[3])} s{int(x[4])}@{int(x[0]/1000)}k" for x in r[2]),'| end zeta',r[3][6],'| optimum',r[4])
