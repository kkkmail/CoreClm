"""Static optimum over the literature-based priors, one change at a time. No dynamics, no path."""
import numpy as np, sys
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from engine3 import *
from arms3 import draw
V={'full':{}, 'nobarrier':{'greq':{L:1.5 for L in (2,3,4,5)}}, 'rawcap':{'cap':'raw'}, 'nofold':{'A0':0}}
def job(seed):
    out=[]
    for k,ch in V.items():
        p={**draw(seed),**ch}; best=(-1,)
        for A in AS:
            for L in LS:
                for M in MS:
                    if M>limit(int(A),int(L),p): continue
                    for g in range(G):
                        R=R_of(int(A),int(L),int(M),g,p); i=int(R.argmax())
                        if R[i]>best[0]: best=(float(R[i]),int(A),int(L),int(M),g,float(Z[i]))
        out.append(best)
    return out
if __name__=='__main__':
    n=int(sys.argv[1])
    with ProcessPoolExecutor(48) as ex: res=list(ex.map(job,range(n),chunksize=8))
    for j,k in enumerate(V):
        W=[r[j] for r in res]; up=[w for w in W if w[5]>2]
        print(f'{k:10s} information pays in {100*len(up)/n:.0f}% of sets; among those (A,L):',[(x,round(100*c/len(up))) for x,c in Counter((w[1],w[2]) for w in up).most_common(7)],'| L',{l:round(100*c/len(up)) for l,c in sorted(Counter(w[2] for w in up).items())},'| A',{l:round(100*c/len(up)) for l,c in sorted(Counter(w[1] for w in up).items())},'| median M, grade, zeta',[float(np.median([w[i] for w in up])) for i in (3,4,5)])
