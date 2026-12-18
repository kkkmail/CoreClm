"""Scratch engine: Poisson (tau-leap) evolution on zeta x A x L x M x sigma, same food/waste scheme as SimpleEvolutionModel.
Only ka(x), gamma(x) and the sparse mutation kernel differ from the existing model."""
import numpy as np, math
from numba import njit
from tlusty import cap
AS=np.array([2,3,4,6,8,12]); LS=np.array([1,2,3,4,5,6,7]); MS=np.array([2,4,7,11,12,16,21,25,36,64]); G=6; SG=np.minimum(1.0,np.arange(G)/2.0)   # machine grade 0..5; share of function done by coded products saturates at grade 2
NZ=101; Z=np.linspace(0,25,NZ); Z0=50/3; K0=0.1; G0=0.01
SHAPE=(NZ,len(AS),len(LS),len(MS),len(SG))
def h(x): x=np.maximum(x,0)/Z0; return 1+x+x*x/2
def err(A,g,p):                                   # Wills-Carter / Genthon: (A-1)e^-a / (1+(A-1)e^-a), a = specificity in kT, grows with machine grade
    a=p['a0']+(p['a1']-p['a0'])*g/(G-1); w=(A-1)*math.exp(-a)*(p['odd'] if A%2 else 1.0); return w/(1+w)
def fold(A,p): return 1.0 if p['A0']==0 else A**p['ha']/(A**p['ha']+p['A0']**p['ha'])   # the machine is folded from the same letters
def limit(A,L,p): return cap((A,)*L) if p['cap']=='usable' else A**L
def phi(n,p): return n**p['hill']/(n**p['hill']+p['nh']**p['hill'])
def bind(L,g,p): return 1.0 if L==1 else 1/(1+math.exp(-p['sharp']*(g-p['greq'][L])))   # reading L letters needs grade greq[L]
def R_of(A,L,M,g,p):
    sg=SG[g]; load=err(A,g,p)*p['bits']/math.log2(A)                 # harmful errors per zeta unit; M and L cancel (unread letters are silent)
    O=p['oA']*A+p['oG']*g+sg*(p['oH']*A*L+p['oM']*M)
    f=(1-sg)*p['dir']*phi(A,p)+sg*bind(L,g,p)*fold(A,p)*phi(M,p)
    N=Z*((1-sg)/math.log2(A)+sg*L/math.log2(M))
    return h(f*np.maximum(Z-O,0))*np.exp(-load*(Z+p['core']))/(1+p['tau']*N)
_last=[None,None]
def build(p):                                      # same parameters -> same tables, so keep the last result
    if _last[0]!=repr(p): _last[0]=None; _last[1]=_build(p); _last[0]=repr(p)
    return _last[1]
def _build(p):
    ka=np.zeros(SHAPE); ok=np.zeros(SHAPE[1:4],bool)
    for a,A in enumerate(AS):
        for l,L in enumerate(LS):
            for m,M in enumerate(MS):
                if M>limit(int(A),int(L),p): continue
                ok[a,l,m]=True
                for s in range(len(SG)): ka[:,a,l,m,s]=R_of(int(A),int(L),int(M),s,p)
    def top(a,l): return max(i for i,M in enumerate(MS) if M<=limit(int(AS[a]),int(LS[l]),p))
    cells=np.prod(SHAPE); nd=3+8
    dest=-np.ones((cells,nd),np.int64); pr=np.zeros((cells,nd))
    nu=p['nu']; st=p['dz']
    ix=lambda *t: int(np.ravel_multi_index(t,SHAPE))
    zi=lambda z,c: int(round(z*c))
    for a in range(SHAPE[1]):
        for l in range(SHAPE[2]):
            for m in range(SHAPE[3]):
                if not ok[a,l,m]: continue
                for s in range(SHAPE[4]):
                    sg=SG[s]
                    mv=[]
                    if a+1<SHAPE[1]: mv.append((a+1,l,m,s,1.0))
                    if a>0:
                        m2=min(m,top(a-1,l)); keep=(AS[a-1]/AS[a])*(MS[m2]/MS[m]); mv.append((a-1,l,m2,s,keep))
                    if l+1<SHAPE[2]: mv.append((a,l+1,m,s,1-sg*(1-p['chiL'])))
                    if l>0:
                        m2=min(m,top(a,l-1)); mv.append((a,l-1,m2,s,(1-sg*(1-p['chiL']))*(1-sg*(1-MS[m2]/MS[m]))))
                    if m+1<SHAPE[3] and ok[a,l,m+1]: mv.append((a,l,m+1,s,1-sg/MS[m]))
                    if m>0: mv.append((a,l,m-1,s,1-sg/MS[m]))
                    if s+1<SHAPE[4]: mv.append((a,l,m,s+1,1.0))
                    if s>0: mv.append((a,l,m,s-1,1.0))
                    for z in range(NZ):
                        i=ix(z,a,l,m,s); stay=1-nu*len(mv)
                        zl,zr=max(z-1,0),min(z+1,NZ-1)
                        dest[i,0]=i; pr[i,0]=stay*(1-2*st); dest[i,1]=ix(zl,a,l,m,s); pr[i,1]=stay*st; dest[i,2]=ix(zr,a,l,m,s); pr[i,2]=stay*st
                        for k,(a2,l2,m2,s2,c) in enumerate(mv): dest[i,3+k]=ix(zi(z,c),a2,l2,m2,s2); pr[i,3+k]=nu
    return ka,ok,dest,pr
@njit
def pois(l):
    if l<=0: return 0.0
    if l>1e6: return np.floor(l+np.sqrt(l)*np.random.normal()+0.5)
    return float(np.random.poisson(l))
@njit
def run(ka,ga,dest,pr,starts,U0,T,epochs,dt,every,seed):
    np.random.seed(seed)
    n=ka.size; u=np.zeros(n); f=T-U0*len(starts); w=0.0; b=np.zeros(n)
    occ=np.zeros(n,np.int64); flag=np.zeros(n,np.uint8); no=0
    for q0 in starts: u[q0]=U0; occ[no]=q0; flag[q0]=1; no+=1
    ns=epochs//every+1; snap=np.zeros((ns,n)); fs=np.zeros(ns); si=0
    for e in range(0,epochs+1,dt):
        if e%every==0 and si<ns: snap[si]=u; fs[si]=f/T; si+=1
        r=min(pois(dt*1.0*w) if dt*1.0<1 else w,w); tb=0.0; td=0.0; n0=no; exp=0.0
        for q in range(n0): exp+=u[occ[q]]*ka[occ[q]]
        exp*=dt*max(f,0.0)/T
        sc=1.0 if exp<=f+r else (f+r)/exp
        for q in range(n0):
            i=occ[q]; v=u[i]
            if v<=0: continue
            base=v*ka[i]*dt*max(f,0.0)/T*sc
            for k in range(dest.shape[1]):
                j=dest[i,k]
                if j<0: continue
                x=pois(base*pr[i,k])
                if x>0:
                    if flag[j]==0: flag[j]=1; occ[no]=j; no+=1
                    b[j]+=x; tb+=x
        for q in range(n0):
            i=occ[q]; v=u[i]
            if v>0: g=min(pois(v*ga[i]*dt),v); u[i]=v-g; td+=g
        for q in range(no):
            i=occ[q]; u[i]+=b[i]; b[i]=0
        q=0
        while q<no:                                  # drop empty cells from the occupied list
            if u[occ[q]]<=0: flag[occ[q]]=0; no-=1; occ[q]=occ[no]
            else: q+=1
        f+=r-tb; w+=td-r
        if no==0: break
    return snap[:si],fs[:si]
def simulate(p,epochs=200_000,dt=2,every=4000,seed=1,T=1e18,U0=1000,starts=None):
    ka,ok,dest,pr=build(p)
    ga=np.full(ka.size,G0)
    snap,fs=run((K0*ka).ravel(),ga,dest,pr,np.array([np.ravel_multi_index(t,SHAPE) for t in (starts or [(0,5,0,4,0)])],np.int64),U0,T,epochs,dt,every,seed)
    return snap.reshape((-1,)+SHAPE),fs
def describe(snap,fs,every):
    out=[]
    for k in range(len(snap)):
        u=snap[k]; t=u.sum()
        if t==0: out.append((k*every,'extinct')); break
        g=u.sum(0); a,l,m,s=np.unravel_index(g.argmax(),g.shape)
        out.append((k*every,int(AS[a]),int(LS[l]),int(MS[m]),int(s),round(100*g.max()/t,1),round(float((u.sum((1,2,3,4))*Z).sum()/t),1),round(fs[k],4)))
    return out
