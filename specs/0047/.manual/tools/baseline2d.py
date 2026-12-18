"""Re-implementation of EeInfIntModel for d500k1e005g01a002i10f1E, to validate the scratch engine against the animation.
Optional argument C > 0 adds the proposed chirality-information coupling: ka is multiplied by exp(-C * zeta * (1 - |eta|) / 2). C = 0 is the existing model."""
import numpy as np, time, sys
C=float(sys.argv[1]) if len(sys.argv)>1 else 0.0
from numba import njit
D=500; n=D+1; EPS=0.005; T=10**18; U0=1000; EP=200_000
eta=np.linspace(-1,1,n); zeta=np.linspace(0,25,n); xs=1/((2/3)*25)
z=zeta*xs
ka=0.1*np.outer(1+eta**2/2, 1+z+z*z/2)/T
ka*=np.exp(-C*np.outer((1-np.abs(eta))/2,zeta))
ga=0.01*np.outer(1-0.002*eta, 1+1000*z**8/40320)
w=EPS*n/2; H=8
P=np.zeros((n,2*H+1))                       # P[i,d]: from i to i+d-H, normalised over the domain, as in MutationProbability (discrete)
for i in range(n):
    for d in range(-H,H+1):
        j=i+d
        if 0<=j<n:
            v=np.exp(-(d/w)**2)
            if v>1e-5: P[i,d+H]=v            # sparse zero threshold
    P[i]/=P[i].sum()
@njit
def pois(l):
    if l<=0: return 0
    if l>1e7: return int(l+np.sqrt(l)*np.random.normal()+0.5)
    return np.random.poisson(l)
@njit
def run(ka,ga,P,H,n,T,U0,EP,every,seed):
    np.random.seed(seed)
    u=np.zeros((n,n),np.int64); u[n//2,0]=U0; f=T-U0; w=0
    out=[]
    lo0,hi0,lo1,hi1=n//2,n//2,0,0
    for e in range(EP+1):
        du=np.zeros((n,n),np.int64) if False else None
        r=min(pois(1.0*w),w)
        b=np.zeros((n,n),np.int64); tb=0; td=0
        for i in range(n):
            for j in range(n):
                v=u[i,j]
                if v<=0: continue
                base=v*ka[i,j]*max(f,0)
                for a in range(2*H+1):
                    pa=P[i,a]
                    if pa==0: continue
                    for c in range(2*H+1):
                        pc=P[j,c]
                        if pc==0: continue
                        k=pois(base*pa*pc)
                        if k>0: b[i+a-H,j+c-H]+=k; tb+=k
        if f+r-tb<0:                              # food exhausted within the step: rescale, as the model does
            s=(f+r)/tb; tb=0
            for i in range(n):
                for j in range(n):
                    if b[i,j]>0: b[i,j]=int(b[i,j]*s); tb+=b[i,j]
        for i in range(n):
            for j in range(n):
                v=u[i,j]
                if v>0:
                    g=min(pois(v*ga[i,j]),v); td+=g; b[i,j]-=g
        u+=b; f+=r-tb; w+=td-r
        if e%every==0:
            s=0.0; m0=0.0; m1=0.0
            for i in range(n):
                for j in range(n):
                    if u[i,j]>0: s+=u[i,j]; m0+=u[i,j]*(2*i/(n-1)-1); m1+=u[i,j]*(25*j/(n-1))
            out.append((e,m0/s,m1/s,s/T,f/T,w/T))
    return out
t=time.time(); o=run(ka,ga,P,H,n,T,U0,EP,4000,1)
for r in o: print('%7d ee=%+.3f inf=%6.2f u=%.4f food=%.4f waste=%.4f'%r)
print('minutes',(time.time()-t)/60)
