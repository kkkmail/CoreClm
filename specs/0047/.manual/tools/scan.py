import sys, json, numpy as np
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from landscape import draw, winner
def job(seed):
    r=np.random.default_rng(seed); p=draw(r); R,w=winner(p); return p,w
if __name__=='__main__':
    n=int(sys.argv[1])
    with ProcessPoolExecutor(48) as ex: res=list(ex.map(job,range(n),chunksize=8))
    c=Counter((w[0],w[1]) for _,w in res)
    print('n',n)
    for k,v in c.most_common(14): print(k,round(100*v/n,1),'%')
    print('A marginal',{int(k):round(100*v/n,1) for k,v in sorted(Counter(w[0] for _,w in res).items())})
    print('L marginal',{int(k):round(100*v/n,1) for k,v in sorted(Counter(w[1] for _,w in res).items())})
    m=[w[2] for _,w in res if (w[0],w[1])==(4,3)]
    if m: print('M at (4,3): median',np.median(m),'quartiles',np.percentile(m,[25,75]))
    # what separates (4,3) from the rest
    for k in res[0][0]:
        a=np.array([p[k] for p,w in res]); hit=np.array([(w[0],w[1])==(4,3) for _,w in res])
        if hit.any(): print(f'{k:5s} median all {np.median(a):.3g}  when (4,3) wins {np.median(a[hit]):.3g}')
    json.dump([(p,list(w)) for p,w in res],open('scan.json','w'))
