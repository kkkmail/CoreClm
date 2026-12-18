"""Where does 4 x 3 win? Two measurable numbers are varied: r = how much better the machine gets from 4 to 6 letters (w(6)/w(4)), and
k = how fast copying error grows with the alphabet, error ~ ((A-1)/3)^k at fixed error for A=4 (k = 1 is the published equal-specificity law)."""
import numpy as np, sys, json, math
import engine3 as E
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from arms3 import draw
AA=(2,3,4,5,6,8,10,12); LL=range(1,8); MM=(2,4,7,11,13,16,21,25,28,36,42,50,64)
RR=(1.0,1.05,1.1,1.2,1.3,1.5); KK=(1.0,1.25,1.5,2.0,3.0)
def job(a):
    r,k,seed=a; p=draw(seed); e=math.log(r)/math.log(1.5)
    E.fold=lambda A,p: (A/4)**e
    def err(A,g,p):
        x=p['a0']+(p['a1']-p['a0'])*g/(E.G-1); w=3*math.exp(-x)*((A-1)/3)**k*(p['odd'] if A%2 else 1.0); return w/(1+w)
    E.err=err; best=(-1,)
    for A in AA:
        for L in LL:
            lim=E.limit(A,L,p)
            for M in MM:
                if M>lim: break
                for g in range(E.G):
                    R=E.R_of(A,L,M,g,p); i=int(R.argmax())
                    if R[i]>best[0]: best=(float(R[i]),A,L,M,g,float(E.Z[i]))
    return r,k,best
if __name__=='__main__':
    n,procs=int(sys.argv[1]),int(sys.argv[2]); seeds=json.load(open('viable.json'))[:n]
    with ProcessPoolExecutor(procs) as ex: res=list(ex.map(job,[(r,k,s) for r in RR for k in KK for s in seeds],chunksize=16))
    json.dump(res,open('static5_map.json','w'))
    def table(name,f):
        print(name); print('   r \\ k '+''.join(f'{k:>8}' for k in KK))
        for r in RR: print(f'{r:8.2f} '+''.join(f"{100*np.mean([f(b) for a,c,b in res if a==r and c==k and b[5]>2]):7.0f}%" for k in KK))
    table('share of viable sets won by 4 x 3',lambda b:(b[1],b[2])==(4,3)); table('share with 4 letters (any length)',lambda b:b[1]==4)
    table('share with word length 3 (any alphabet)',lambda b:b[2]==3); table('share with 6 or more letters',lambda b:b[1]>=6)
