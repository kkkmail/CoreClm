"""The proposed model on information x A x L x M x machine grade: landscape and Poisson evolution (same food/waste scheme as SimpleEvolutionModel).
Differs from engine3 in four ways: information runs over a wide logarithmic axis, so its limit comes from copying errors and not from the end of the grid;
copying error grows as ((A-1)/3)^k with k scanned over the measured range; r = w(6)/w(4) says how much a machine gains from letters beyond four;
b1 says how well an adaptor holds on to a one-letter word."""
import numpy as np, math
from numba import njit
from tlusty import cap
AS=np.array([2,3,4,6,8,12]); LS=np.array([1,2,3,4,5,6,7]); MS=np.array([2,4,7,11,12,16,21,25,36,64])
G=6; SG=np.minimum(1.0,np.arange(G)/2.0)              # machine grade 0..5; share of function done by coded products
Z=np.concatenate([[0.0],np.geomspace(0.1,5000.0,139)]); NZ=len(Z); Z0=50/3; K0=0.1; G0=0.01
SHAPE=(NZ,len(AS),len(LS),len(MS),G)
def h(x,p):
    x=np.maximum(x,0)/Z0; q=x+x*x/2; return 1+q if p['hmax']==0 else 1+q/(1+q/p['hmax'])
def err(A,g,p):
    a=p['a0']+(p['a1']-p['a0'])*g/(G-1); w=3*math.exp(-a)*((A-1)/3)**p['k']*(p['odd'] if A%2 else 1.0); return w/(1+w)
def wfold(A,p): return (A/4)**(math.log(p['r'])/math.log(1.5))
def phi(n,p): return n**p['hill']/(n**p['hill']+p['nh']**p['hill'])
def bind(L,g,p): return p['b1'] if L==1 else 1/(1+math.exp(-p['sharp']*(g-p['greq'][L])))
def limit(A,L,p): return cap((A,)*L) if p['cap']=='usable' else A**L
def R_of(A,L,M,g,p):
    sg=SG[g]; load=err(A,g,p)*p['bits']/math.log2(A)
    O=p['oA']*A+p['oG']*g+sg*(p['oH']*A*L+p['oM']*M)
    f=(1-sg)*p['dir']*phi(A,p)+sg*bind(L,g,p)*wfold(A,p)*phi(M,p)
    N=Z*((1-sg)/math.log2(A)+sg*L/math.log2(M))
    return h(f*np.maximum(Z-O,0),p)*np.exp(-load*(Z+p['core']))/(1+p['tau']*N)
def draw(seed):
    r=np.random.default_rng(50_000+seed); lu=lambda a,b: float(np.exp(r.uniform(np.log(a),np.log(b)))); c=r.uniform(.5,1.5); q=r.uniform(1,2)
    return dict(a0=r.uniform(2.7,4.7),a1=r.uniform(6,9),k=r.uniform(1,3),r=r.uniform(1,1.5),odd=lu(1,5),bits=lu(5,100),core=lu(.02,.5),b1=lu(.05,.5),
        hill=r.uniform(1.5,3),nh=r.uniform(6,14),dir=r.uniform(.2,.8),cap='usable',hmax=0.0,greq={L:1.5+c*(L-2)**q for L in range(2,8)},c=c,q=q,sharp=r.uniform(1.5,4),
        oA=lu(.02,.3),oG=lu(.02,.5),oH=lu(.02,.3),oM=lu(.01,.15),tau=lu(.002,.1),nu=1e-6,dz=.05,chiL=r.uniform(0,1))
def build(p):
    ok=np.array([[[M<=limit(int(A),int(L),p) for M in MS] for L in LS] for A in AS]); ka=np.zeros(SHAPE)
    n=int(np.prod(SHAPE)); dest=-np.ones((n,11),np.int64); pr=np.zeros((n,11)); nu,st=p['nu'],p['dz']; zs=np.arange(NZ)
    top=lambda a,l:int(np.nonzero(ok[a,l])[0].max()); ix=lambda z,a,l,m,g:np.ravel_multi_index((z,np.full_like(z,a),np.full_like(z,l),np.full_like(z,m),np.full_like(z,g)),SHAPE)
    near=lambda c:np.abs(Z[:,None]*c-Z[None,:]).argmin(1) if c<1 else zs
    for a,l,m in zip(*np.nonzero(ok)):
        for g in range(G):
            ka[:,a,l,m,g]=R_of(int(AS[a]),int(LS[l]),int(MS[m]),g,p); sg=SG[g]; mv=[]
            if a+1<len(AS) and ok[a+1,l,m]: mv.append((a+1,l,m,g,1.0))
            if a>0: m2=min(m,top(a-1,l)); mv.append((a-1,l,m2,g,(AS[a-1]/AS[a])*(MS[m2]/MS[m])))          # dropping a letter spoils the words that used it
            if l+1<len(LS) and ok[a,l+1,m]: mv.append((a,l+1,m,g,1-sg*(1-p['chiL'])))                       # changing the step spoils coded messages
            if l>0: m2=min(m,top(a,l-1)); mv.append((a,l-1,m2,g,(1-sg*(1-p['chiL']))*(1-sg*(1-MS[m2]/MS[m]))))
            if m+1<len(MS) and ok[a,l,m+1]: mv.append((a,l,m+1,g,1-sg/MS[m]))
            if m>0: mv.append((a,l,m-1,g,1-sg/MS[m]))
            if g+1<G: mv.append((a,l,m,g+1,1.0))
            if g>0: mv.append((a,l,m,g-1,1.0))
            i=ix(zs,a,l,m,g); stay=1-nu*len(mv)
            for c,(z2,w) in enumerate(((zs,1-2*st),(np.maximum(zs-1,0),st),(np.minimum(zs+1,NZ-1),st))): dest[i,c]=ix(z2,a,l,m,g); pr[i,c]=stay*w
            for c,(a2,l2,m2,g2,keep) in enumerate(mv): dest[i,3+c]=ix(near(keep),a2,l2,m2,g2); pr[i,3+c]=nu
    return ka,ok,dest,pr
@njit
def pois(l):
    if l<=0: return 0.0
    if l<1e-3: return 1.0 if np.random.random()<l else 0.0
    if l>1e6: return np.floor(l+np.sqrt(l)*np.random.normal()+0.5)
    return float(np.random.poisson(l))
@njit
def run(ka,ga,dest,pr,starts,U0,T,epochs,dt,every,seed):
    """One Poisson draw per destination cell: the flows into a cell are independent Poisson numbers, so their sum is Poisson with the summed rate.
    Same distribution as drawing every flow separately (which SimpleEvolutionModel does), far fewer draws."""
    np.random.seed(seed)
    n=ka.size; u=np.zeros(n); f=T-U0*len(starts); w=0.0; b=np.zeros(n)
    occ=np.zeros(n,np.int64); flag=np.zeros(n,np.uint8); no=0
    for q0 in starts: u[q0]=U0; occ[no]=q0; flag[q0]=1; no+=1
    ns=epochs//every+1; snap=np.zeros((ns,n),np.float32); fs=np.zeros(ns); si=0
    for e in range(0,epochs+1,dt):
        if e%every==0 and si<ns: snap[si]=u; fs[si]=f/T; si+=1
        r=w if dt>=1 else 0.0; n0=no; tb=0.0; td=0.0; ex=0.0
        for q in range(n0): ex+=u[occ[q]]*ka[occ[q]]
        ex*=dt*max(f,0.0)/T; sc=1.0 if ex<=f+r else (f+r)/ex
        for q in range(n0):
            i=occ[q]; base=u[i]*ka[i]*dt*max(f,0.0)/T*sc
            for k in range(dest.shape[1]):
                j=dest[i,k]
                if j<0: continue
                if flag[j]==0: flag[j]=1; occ[no]=j; no+=1
                b[j]+=base*pr[i,k]
        for q in range(n0):
            i=occ[q]; v=u[i]; g=min(pois(v*ga[i]*dt),v); u[i]=v-g; td+=g
        for q in range(no):
            i=occ[q]; x=pois(b[i]); b[i]=0.0; u[i]+=x; tb+=x
        q=0
        while q<no:
            if u[occ[q]]<=0: flag[occ[q]]=0; no-=1; occ[q]=occ[no]
            else: q+=1
        f+=r-tb; w+=td-r
        if no==0: break
    return snap[:si],fs[:si]
def simulate(p,epochs,dt,every,seed=1,starts=None,T=1e18,U0=1000):
    ka,ok,dest,pr=build(p); s0=[(0,5,0,4,0)] if starts is None else starts(ok)
    snap,fs=run((K0*ka).ravel(),np.full(ka.size,G0),dest,pr,np.array([np.ravel_multi_index(t,SHAPE) for t in s0],np.int64),U0,T,epochs,dt,every,seed)
    return ka,snap.reshape((-1,)+SHAPE),fs
