"""Is there an uphill path from the soup? For random parameter sets: net multiplication G = ka*Q of every state relative to the soup (1), the best state, and for every code
whether the first tape pays at once and how many steps at G < 1 (a gap) must be crossed by luck before a state better than the soup, and then one within 10% of that code's best."""
import sys, json, heapq
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from ladder import *
NB=[(1,0,0),(-1,0,0),(0,1,0),(0,-1,0),(0,0,1),(0,0,-1)]
def gaps(H):
    """H: G over (c, r, z) for one code. Shortest path (0-1 search) where a step into a state worse than the best state already secured on the way costs 1.
    Simplified to two legs: soup -> any state better than the soup, and the worst run of downhill steps on the cheapest path to the top."""
    n=H.shape; top=H.max()
    if top<=1: return None
    # state = cell; secured level = best G seen so far on the path (greedy: keep the highest for the lowest cost)
    best={}; pq=[(0,0,-1.0,(0,0,0),1.0)]; first=None                             # total gap steps, current run, -secured, cell
    while pq:
        cost,run_,ms,x,sec=heapq.heappop(pq)
        if first is None and sec>1.0001: first=cost
        if sec>=.9*top: return dict(first=first,total=cost,top=float(top))
        key=(x,); old=best.get(key)
        if old is not None and any(o[0]<=cost and o[1]>=sec for o in old): continue
        best.setdefault(key,[]).append((cost,sec))
        for d in NB:
            y=tuple(x[k]+d[k] for k in range(3))
            if any(y[k]<0 or y[k]>=n[k] for k in range(3)): continue
            g=H[y]; up=g>=sec; heapq.heappush(pq,(cost+(0 if up else 1),0 if up else run_+1,-max(sec,g),y,max(sec,g)))
    return dict(first=first,total=None,top=float(top))
def job(seed):
    p=draw(seed); ka,Q,M=tables(p); G=ka*Q; b=np.unravel_index(G.argmax(),SHAPE); out=dict(seed=seed,p=p,best=[int(CS[b[0]]),int(RS[b[1]]),int(ZS[b[2]]),int(AS[b[3]]),int(LS[b[4]])],top=float(G.max()),codes={})
    if G.max()<=1.0001: return out
    for a in range(len(AS)):
        for l in range(len(LS)):
            g=gaps(G[:,:,:,a,l])
            if g: out['codes'][f'{AS[a]}x{LS[l]}']=g
    s=G[:2,:2,:3].copy(); s[0,0,0]=0; f=np.unravel_index(s.argmax(),s.shape); out['firstbest']=[float(s.max()),int(AS[f[3]]),int(LS[f[4]]),[int(CS[f[0]]),int(RS[f[1]]),int(ZS[f[2]])]]
    return out
if __name__=='__main__':
    n,procs,outf=int(sys.argv[1]),int(sys.argv[2]),sys.argv[3]
    with ProcessPoolExecutor(procs) as ex: R=list(ex.map(job,range(n),chunksize=2))
    json.dump(R,open(outf,'w')); V=[r for r in R if r['top']>1.0001]; print('sets',n,'information can pay in',len(V))
    print('best code',Counter(f"{r['best'][3]}x{r['best'][4]}" for r in V).most_common(8)); fs=Counter(min((g['first'] for g in r['codes'].values() if g['first'] is not None),default=None) for r in V); print('steps of luck to the first paying state (best code for it)',sorted(fs.items(),key=str))
    print('total gap steps to the top of the easiest code',sorted(Counter(min((g['total'] for g in r['codes'].values() if g['total'] is not None),default=None) for r in V).items(),key=str))
    print('first tape pays at once: code',Counter(f"{r['firstbest'][1]}x{r['firstbest'][2]}" for r in V if r['firstbest'][0]>1.0001).most_common(8),'content c,r,z',Counter(tuple(r['firstbest'][3]) for r in V if r['firstbest'][0]>1.0001).most_common(5))
