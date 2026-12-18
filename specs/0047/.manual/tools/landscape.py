"""Static landscape: which encoding (A, L, M, sigma) has the largest R = ka/gamma, over many random parameter sets.
No parameter is tuned to the standard code; the priors are wide on purpose."""
import numpy as np
from numba import njit, prange
import sys
AS=np.array([2,3,4,5,6,8,10,12]); LS=np.array([1,2,3,4,5,6]); MS=np.array([2,3,4,6,8,10,12,14,16,18,21,24,28,32,40,48,64]); SG=np.array([0.,1/3,2/3,1.])
Z=np.linspace(0,25,126); Z0=50/3
def h(x): x=np.maximum(x,0)/Z0; return 1+x+x*x/2

def winner(p, sigmas=(3,), As=range(len(AS)), full=False):
    best=(-1,None)
    for si in sigmas:
        s=SG[si]
        for ai in As:
            A=AS[ai]
            mu=p['k4']*2.0*((A-1)/3.0)**p['pmu']*p['delta']**(1-s)      # harmful load per zeta unit times log2 A; k4 = load at A=4, s=1
            if A%2: mu*=p['odd']
            load=mu/np.log2(A)
            for L in LS:
                vL=1.0 if L==1 else 0
                b=1/(1+np.exp(-(L-p['Lon'])*p['g']))/(1+np.exp((L-p['Loff'])*p['g']))
                for M in MS:
                    if M>A**int(L): continue
                    O=p['oA']*A+s*(p['oH']*A*L+p['oM']*M)
                    phi=(1-s)*A/(A+p['nh'])*p['dir']+s*b*M/(M+p['nh'])
                    N=Z*((1-s)/np.log2(A)+s*L/np.log2(M))
                    R=h(phi*np.maximum(Z-O,0))*np.exp(-load*Z)/(1+p['tau']*N)
                    k=int(np.argmax(R))
                    if R[k]>best[0]: best=(R[k],(int(A),int(L),int(M),si,round(Z[k],1)))
    return best

def draw(r):
    lu=lambda a,b: float(np.exp(r.uniform(np.log(a),np.log(b))))
    return dict(k4=lu(.005,.1), pmu=r.uniform(.5,3), delta=lu(3,300), odd=lu(1,10),
                Lon=r.uniform(1,3.5), Loff=r.uniform(3,6), g=r.uniform(1,5),
                oA=lu(.02,.5), oH=lu(.01,.5), oM=lu(.01,.3), nh=lu(2,20), dir=r.uniform(.2,.8), tau=lu(.002,.2))

if __name__=='__main__':
    from concurrent.futures import ProcessPoolExecutor
    from collections import Counter
    n=int(sys.argv[1])
    def job(seed): pass
