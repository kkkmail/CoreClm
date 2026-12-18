"""Static optimum, wider grid (A 2..12, L 1..7, finer M), one change at a time. 'viable' = the best encoding stores information (zeta > 2)."""
import numpy as np, sys, json
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from engine3 import *
from arms3 import draw
AA=(2,3,4,5,6,8,10,12); LL=range(1,8); MM=(2,3,4,5,6,7,8,10,11,12,13,14,16,18,20,21,23,25,28,32,36,42,50,59,64)
flat={L:1.5 for L in range(2,8)}
V={'full':{}, 'no barrier':{'greq':flat}, 'raw A^L cap':{'cap':'raw'}, 'no fold benefit':{'A0':0}, 'odd letters free':{'odd':1.0}, 'no barrier, raw cap':{'greq':flat,'cap':'raw'}, 'no fold, raw cap':{'A0':0,'cap':'raw'}, 'no fold, no barrier':{'A0':0,'greq':flat}}
def job(seed):
    out=[]
    for ch in V.values():
        p={**draw(seed),**ch}; best=(-1,)
        for A in AA:
            for L in LL:
                lim=limit(A,L,p)
                for M in MM:
                    if M>lim: break
                    for g in range(G):
                        R=R_of(A,L,M,g,p); i=int(R.argmax())
                        if R[i]>best[0]: best=(float(R[i]),A,L,M,g,float(Z[i]))
        out.append(best)
    return seed,out
if __name__=='__main__':
    n=int(sys.argv[1])
    with ProcessPoolExecutor(48) as ex: res=list(ex.map(job,range(n),chunksize=4))
    json.dump([s for s,o in res if o[0][5]>2],open('viable.json','w')); json.dump(res,open('static4.json','w'))
    for j,k in enumerate(V):
        up=[o[j] for _,o in res if o[j][5]>2]; N=len(up); pc=lambda i:{x:round(100*c/N) for x,c in sorted(Counter(w[i] for w in up).items())}
        se=lambda q:100*(q*(1-q)/N)**.5; q=sum((w[1],w[2])==(4,3) for w in up)/N
        print(f'{k:20s} viable {100*N/n:.0f}% | (4,3) {100*q:.0f}+-{se(q):.0f}% | top',[(x,round(100*c/N)) for x,c in Counter((w[1],w[2]) for w in up).most_common(5)],'| L',pc(2),'| A',pc(1),'| median M,g,zeta',[float(np.median([w[i] for w in up])) for i in (3,4,5)])
