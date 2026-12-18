"""The model exactly as written in 002-encoding-evolution-model-proposal.md, section 5: rates, axes and mutation kernel. The stepping is engine4.run (one Poisson draw per
destination cell). Changes from engine4, all from the review: the machine costs time even when nothing is stored (cG); Q is the exact chance of no harmful error; a step on the A or M
axis spoils the share of words it really changes; nine machine grades, so that long words are limited by cost and not by the end of the axis; ranges for k, r and the error
without a machine cover the published measurements; the dynamics use the same A axis as the scan; the benefit levels off."""
import numpy as np, math
from tlusty import cap
from engine4 import run
AS=np.array([2,3,4,5,6,8,10,12]); LS=np.array([1,2,3,4,5,6,7]); MS=np.array([2,4,7,11,12,16,21,25,36,64]); G=9
Z=np.concatenate([[0.0],np.geomspace(0.1,5000.0,139)]); NZ=len(Z); Z0=50/3; K0=0.1; G0=0.01; SHAPE=(NZ,len(AS),len(LS),len(MS),G)
share=lambda g:min(1.0,g/2)                                                     # s: share of function done by coded products
def draw(seed):
    r=np.random.default_rng(70_000+seed); lu=lambda a,b: float(np.exp(r.uniform(np.log(a),np.log(b)))); c=r.uniform(.5,1.5); q=r.uniform(1,2)
    return dict(a0=r.uniform(2.4,3.7),a1=r.uniform(6,9),k=r.uniform(1,4),r=r.uniform(1,2),odd=lu(1,5),beta=lu(5,100),core=lu(.02,.5),Bmax=10.0,
        d=r.uniform(.2,.8),n0=r.uniform(5,12),h=r.uniform(1.5,3),b1=lu(.05,.5),c=c,q=q,sharp=r.uniform(1.5,4),barrier=True,cap='usable',
        oA=lu(.02,.3),oG=lu(.02,.5),oH=lu(.02,.3),oM=lu(.01,.15),tau=lu(.002,.1),cG=lu(.03,.28),chi=r.uniform(0,1),nu=1e-6,dz=.05,freezeL=False)
def odds(A,g,p): return 3*math.exp(-(p['a0']+(p['a1']-p['a0'])*g/(G-1)))*((A-1)/3)**p['k']*(p['odd'] if A%2 else 1.0)   # omega; error per letter = omega/(1+omega)
def W(A,p): return (A/4)**(math.log(p['r'])/math.log(1.5))                       # machine gain from letters: 1 at A = 4, r at A = 6, extrapolated beyond
def phi(n,p): return n**p['h']/(n**p['h']+p['n0']**p['h'])
def need(L,p): return 1.5+(p['c']*(L-2)**p['q'] if p['barrier'] else 0.0)        # machine grade at which words of L letters are read half as well as possible
def b(L,g,p): return p['b1'] if L==1 else 1/(1+math.exp(-p['sharp']*(g-need(L,p))))
def limit(A,L,p): return cap((A,)*L) if p['cap']=='usable' else A**L
def rate(A,L,M,g,p):
    """ka / k0 at eta = 0 along the whole information axis."""
    s=share(g); O=p['oA']*A+p['oG']*g+s*(p['oH']*A*L+p['oM']*M); F=(1-s)*p['d']*phi(A,p)+s*b(L,g,p)*W(A,p)*phi(M,p)
    X=F*np.maximum(Z-O,0)/Z0; q=X+X*X/2; B=1+q/(1+q/p['Bmax'])
    Q=np.exp(-p['beta']*(Z+p['core'])/math.log2(A)*math.log1p(odds(A,g,p)))
    N=Z*((1-s)/math.log2(A)+s*L/math.log2(M)); return B*Q/(1+p['tau']*N+p['cG']*g)
def build(p):
    ok=np.array([[[M<=limit(int(A),int(L),p) for M in MS] for L in LS] for A in AS]); ka=np.zeros(SHAPE)
    n=int(np.prod(SHAPE)); dest=-np.ones((n,11),np.int64); pr=np.zeros((n,11)); nu,st=p['nu'],p['dz']; zs=np.arange(NZ)
    top=lambda a,l:int(np.nonzero(ok[a,l])[0].max()); ix=lambda z,a,l,m,g:np.ravel_multi_index((z,np.full_like(z,a),np.full_like(z,l),np.full_like(z,m),np.full_like(z,g)),SHAPE)
    near=lambda c:np.abs(Z[:,None]*c-Z[None,:]).argmin(1) if c<1 else zs
    for a,l,m in zip(*(x.tolist() for x in np.nonzero(ok))):
        for g in range(G):
            ka[:,a,l,m,g]=rate(int(AS[a]),int(LS[l]),int(MS[m]),g,p); s=share(g); mv=[]
            def step(a2,l2,m2,g2,keep): m3=min(m2,top(a2,l2)); mv.append((a2,l2,m3,g2,keep*(MS[m3]/MS[m] if m3<m2 else 1.0)))   # meanings that no longer fit are lost with their words
            if a+1<len(AS): step(a+1,l,m,g,1.0)
            if a>0: step(a-1,l,m,g,AS[a-1]/AS[a])
            if not p['freezeL']:
                if l+1<len(LS): step(a,l+1,m,g,1-s*(1-p['chi']))
                if l>0: step(a,l-1,m,g,1-s*(1-p['chi']))
            if m+1<len(MS) and ok[a,l,m+1]: mv.append((a,l,m+1,g,1-s*(1-MS[m]/MS[m+1])))
            if m>0: mv.append((a,l,m-1,g,1-s*(1-MS[m-1]/MS[m])))
            if g+1<G: mv.append((a,l,m,g+1,1.0))
            if g>0: mv.append((a,l,m,g-1,1.0))
            i=ix(zs,a,l,m,g); stay=1-nu*len(mv)
            for j,(z2,w) in enumerate(((zs,1-2*st),(np.maximum(zs-1,0),st),(np.minimum(zs+1,NZ-1),st))): dest[i,j]=ix(z2,a,l,m,g); pr[i,j]=stay*w
            for j,(a2,l2,m2,g2,keep) in enumerate(mv): dest[i,3+j]=ix(near(keep),a2,l2,m2,g2); pr[i,3+j]=nu
    return ka,ok,dest,pr
def simulate(p,epochs,dt,every,seed=1,starts=None,T=1e18,U0=1000):
    ka,ok,dest,pr=build(p); s0=[(0,7,0,4,0)] if starts is None else starts(ok)                                    # the soup: 12 letters x length 1, 12 meanings, no machine, no information
    snap,fs=run((K0*ka).ravel(),np.full(ka.size,G0),dest,pr,np.array([np.ravel_multi_index(t,SHAPE) for t in s0],np.int64),U0,T,epochs,dt,every,seed)
    return ka,snap.reshape((-1,)+SHAPE),fs
