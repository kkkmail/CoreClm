"""Best encoding without any path (static optimum) on the engine4 landscape: one assumption changed at a time, then a map over k and r.
Writes viable6.json (sets in which the best encoding stores information), static6.json, static6_map.json."""
import sys, json
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from engine4 import *
AA=(2,3,4,5,6,8,10,12); LL=range(1,8); MM=(2,4,7,11,12,13,16,18,21,23,25,28,32,36,42,50,59,64)
flat={L:1.5 for L in range(2,8)}
V={'full':{},'no machine barrier':{'greq':flat},'raw A^L cap':{'cap':'raw'},'no barrier, raw cap':{'greq':flat,'cap':'raw'},'letters beyond 4 useless (r=1)':{'r':1.0},'error law k=1':{'k':1.0},
   'single letters bind well':{'b1':1.0},'odd alphabets free':{'odd':1.0},'benefit saturates at 10x':{'hmax':10.0}}
KK=(1.0,1.5,2.0,2.5,3.0); RR=(1.0,1.1,1.25,1.5,2.0)
def best(p):
    b=(-1,)
    for A in AA:
        for L in LL:
            lim=limit(A,L,p)
            for M in MM:
                if M>lim: break
                for g in range(G):
                    R=R_of(A,L,M,g,p); i=int(R.argmax())
                    if R[i]>b[0]: b=(float(R[i]),A,L,M,g,float(Z[i]))
    return b
def job(a): seed,ch=a; return best({**draw(seed),**ch})
def line(name,W,n):
    up=[w for w in W if w[5]>2]; N=len(up); q=sum((w[1],w[2])==(4,3) for w in up)/N; pc=lambda i:{x:round(100*c/N) for x,c in sorted(Counter(w[i] for w in up).items())}
    print(f"{name:32s} viable {100*N/n:3.0f}%, at grid end {100*sum(w[5]>4900 for w in up)/N:2.0f}% | 4x3 {100*q:3.0f} +- {100*(q*(1-q)/N)**.5:.0f}% | top",[(x,round(100*c/N)) for x,c in Counter((w[1],w[2]) for w in up).most_common(5)],'| L',pc(2),'| A',pc(1),'| median M',float(np.median([w[3] for w in up])))
if __name__=='__main__':
    n,nm,procs=(int(x) for x in sys.argv[1:4])
    with ProcessPoolExecutor(procs) as ex:
        res=list(ex.map(job,[(s,ch) for ch in V.values() for s in range(n)],chunksize=8)); B={k:res[i*n:(i+1)*n] for i,k in enumerate(V)}
        for k,W in B.items(): line(k,W,n)
        seeds=[s for s in range(n) if B['full'][s][5]>2]; json.dump(seeds,open('viable6.json','w')); json.dump(B,open('static6.json','w')); seeds=seeds[:nm]
        res=list(ex.map(job,[(s,{'k':k,'r':r}) for r in RR for k in KK for s in seeds],chunksize=8))
    m=len(seeds); cell={(r,k):res[(i*len(KK)+j)*m:(i*len(KK)+j+1)*m] for i,r in enumerate(RR) for j,k in enumerate(KK)}; json.dump([(r,k,w) for (r,k),w in cell.items()],open('static6_map.json','w'))
    for name,f in (('4 x 3',lambda w:(w[1],w[2])==(4,3)),('4 letters, any length',lambda w:w[1]==4),('length 3, any alphabet',lambda w:w[2]==3),('2 or 3 letters',lambda w:w[1]<4),('5 or more letters',lambda w:w[1]>4)):
        print('\nshare of viable sets:',name); print('  r \\ k '+''.join(f'{k:>7}' for k in KK))
        for r in RR: print(f'{r:7.2f} '+''.join(f'{100*np.mean([f(w) for w in cell[r,k] if w[5]>2]):6.0f}%' for k in KK))
