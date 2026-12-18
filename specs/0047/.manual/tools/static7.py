"""Best encoding without any path (static optimum) on the engine5 landscape: one assumption changed at a time, then a map over k and r.
Writes viable7.json (sets in which the best encoding stores information), static7.json, static7_map.json."""
import sys, json
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from engine5 import *
AA=[int(x) for x in AS]; LL=[int(x) for x in LS]; MM=[int(x) for x in MS]
V={'full':{},'no machine barrier':{'barrier':False},'odd alphabets not penalised':{'odd':1.0},'no barrier, odd not penalised':{'barrier':False,'odd':1.0},'machine runs for free':{'cG':0.0},'meanings limited by A^L only':{'cap':'raw'},
   'no gain beyond 4 letters (r=1)':{'r':1.0},'r=1.25':{'r':1.25},'r=1.25, no barrier':{'r':1.25,'barrier':False},'benefit never levels off':{'Bmax':1e9}}
KK=(1.0,1.5,2.0,3.0,4.0); RR=(1.0,1.1,1.25,1.5,2.0)
def best(p):
    b=(-1,)
    for A in AA:
        for L in LL:
            lim=limit(A,L,p)
            for M in MM:
                if M>lim: break
                for g in range(G):
                    R=rate(A,L,M,g,p); i=int(R.argmax())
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
        seeds=[s for s in range(n) if B['full'][s][5]>2]; json.dump(seeds,open('viable7.json','w')); json.dump(B,open('static7.json','w')); seeds=seeds[:nm]
        res=list(ex.map(job,[(s,{'k':k,'r':r}) for r in RR for k in KK for s in seeds],chunksize=8))
    m=len(seeds); cell={(r,k):res[(i*len(KK)+j)*m:(i*len(KK)+j+1)*m] for i,r in enumerate(RR) for j,k in enumerate(KK)}; json.dump([(r,k,w) for (r,k),w in cell.items()],open('static7_map.json','w'))
    for name,f in (('4 x 3',lambda w:(w[1],w[2])==(4,3)),('4 letters, any length',lambda w:w[1]==4),('length 3, any alphabet',lambda w:w[2]==3),('2 or 3 letters',lambda w:w[1]<4),('5 or more letters',lambda w:w[1]>4)):
        print('\nshare of viable sets:',name); print('  r \\ k '+''.join(f'{k:>7}' for k in KK))
        for r in RR: print(f'{r:7.2f} '+''.join(f'{100*np.mean([f(w) for w in cell[r,k] if w[5]>2]):6.0f}%' for k in KK))
