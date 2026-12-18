"""The existing 2D ee x information model (d500k1e005g01a002i10f1E), one Poisson draw per destination cell: same distribution as baseline2d.py, much faster.
Usage: fast2d.py C seed. C = 0 is the existing model; C > 0 multiplies ka by exp(-C * zeta * (1 - |eta|) / 2), the proposed chirality-information coupling."""
import numpy as np, sys
from numba import njit
C=float(sys.argv[1]); SEED=int(sys.argv[2])
n=501; T=10**18; U0=1000; EP=200_000; w=0.005*n/2; H=8
eta=np.linspace(-1,1,n); zeta=np.linspace(0,25,n); z=zeta/(50/3)
ka=0.1*np.outer(1+eta**2/2,1+z+z*z/2)*np.exp(-C*np.outer((1-np.abs(eta))/2,zeta)); ga=0.01*np.outer(1-0.002*eta,1+1000*z**8/40320)
P=np.zeros((n,2*H+1))
for i in range(n):
    for d in range(-H,H+1):
        if 0<=i+d<n:
            v=np.exp(-(d/w)**2)
            if v>1e-5: P[i,d+H]=v
    P[i]/=P[i].sum()
@njit
def pois(l):
    if l<=0: return 0.0
    if l<1e-3: return 1.0 if np.random.random()<l else 0.0
    if l>1e6: return np.floor(l+np.sqrt(l)*np.random.normal()+0.5)
    return float(np.random.poisson(l))
@njit
def run(seed,every):
    np.random.seed(seed); u=np.zeros((n,n)); u[n//2,0]=U0; f=float(T-U0); w=0.0; out=[]; a0,a1,c0,c1=n//2,n//2,0,0; t=np.zeros((n,n)); b=np.zeros((n,n))
    for e in range(EP+1):
        r=min(pois(w),w); p0,p1,q0,q1=max(a0-H,0),min(a1+H,n-1),max(c0-H,0),min(c1+H,n-1); t[p0:p1+1,q0:q1+1]=0; b[p0:p1+1,q0:q1+1]=0; ff=max(f,0.0)/T
        for i in range(a0,a1+1):
            for j in range(c0,c1+1):
                if u[i,j]>0:
                    x=u[i,j]*ka[i,j]*ff
                    for d in range(2*H+1):
                        if P[j,d]>0: t[i,j+d-H]+=x*P[j,d]
        for i in range(a0,a1+1):
            for d in range(2*H+1):
                if P[i,d]>0:
                    for j in range(q0,q1+1): b[i+d-H,j]+=t[i,j]*P[i,d]
        s=b[p0:p1+1,q0:q1+1].sum(); sc=1.0 if s<=f+r else (f+r)/s; tb=0.0; td=0.0; m0,m1,k0,k1=n,-1,n,-1
        for i in range(p0,p1+1):
            for j in range(q0,q1+1):
                v=u[i,j]; g=min(pois(v*ga[i,j]),v) if v>0 else 0.0; x=pois(b[i,j]*sc); td+=g; tb+=x; v=v-g+x; u[i,j]=v
                if v>0: m0=min(m0,i); m1=max(m1,i); k0=min(k0,j); k1=max(k1,j)
        a0,a1,c0,c1=m0,m1,k0,k1; f+=r-tb; w+=td-r
        if e%every==0:
            s=0.0; x0=0.0; x1=0.0
            for i in range(a0,a1+1):
                for j in range(c0,c1+1): s+=u[i,j]; x0+=u[i,j]*eta[i]; x1+=u[i,j]*zeta[j]
            out.append((e,x0/s,x1/s,s/T,f/T,w/T))
    return out
for r in run(SEED,4000): print('%7d ee=%+.3f inf=%6.2f u=%.4f food=%.4f waste=%.4f'%r)
