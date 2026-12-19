"""Tape, copier and replicator as three separate sizes that start at zero (the soup) and grow one step at a time.

State: c, r, z = parts in the copier, in the replicator (reader and builder) and in everything else the tape describes; A letters, L letters per word. c = r = z = 0 is the soup,
which is its own replicator. L = 1 means that the tape works by its own shape (as ribozymes, rRNA and tRNA do): the letters are the working parts, nothing is read, so there is no
reading error. L >= 2 means that words are read by the replicator into chains of other blocks. Everything is per unit of k0, the growth constant of a plain soup. See 003 proposal, section 6, for the formulas. Stand-alone: nothing is imported
from the first round."""
import math, numpy as np
from numba import njit
CS=np.array([0,5,8,12,18,27,40,60,90,135,200,300,450,675]); RS=CS.copy(); ZS=np.array([0,5,8,12,18,27,40,60,90,135,200,300,450,675,1000,1500])
AS=np.array([2,3,4,5,6,8,10,12]); LS=np.array([1,2,3,4,5]); SHAPE=(len(CS),len(RS),len(ZS),len(AS),len(LS)); K0,G0=0.1,0.01
def cap(A,L):
    """Usable meanings (Heawood bound on the word-confusion graph, Tlusty 2007, extended to any A x L in round 1)."""
    if L==1: return A
    V=A**L; E=V*L*(A-1)/2; g=max(1-(V-E+E/2)/2,0); return int((7+math.sqrt(1+48*g))/2)
RANGES=dict(w0=('log',.06,.25),k=('lin',1,4),odd=('log',1,5),dc=('log',15,300),ds=('log',10,200),                  # copier
            e0=('log',.5,10),gb=('lin',0,3),hb=('log',.01,.5),hq=('lin',1,2),dr=('log',15,300),r1=('log',3,60),Y=('log',1,30),kap=('lin',.2,.6),mod=('log',15,60),M0=('lin',2,6),rm=('log',2,20),   # replicator
            s1=('log',.1,10),Bmax=('log',10,300),d=('lin',.2,1),n0=('lin',4,12),h=('lin',1.5,3),                                     # benefit
            mu=('log',1e-6,1e-2),tau=('log',1e-4,.3),chi=('lin',0,1),keep=('lin',.5,1),nu=('log',1e-7,1e-5))     # costs and mutation
def draw(seed):
    g=np.random.default_rng(90_000+seed); return dict({k:float(np.exp(g.uniform(np.log(a),np.log(b)))) if t=='log' else float(g.uniform(a,b)) for k,(t,a,b) in RANGES.items()},W=1.0,Mtop=20,floor=1e-6)
def phi(M,p): return M**p['h']/(M**p['h']+p['n0']**p['h'])
def tables(p):
    """Relative growth ka, chance Q that all letters that matter are copied right, for every state."""
    c,r,z,A,L=np.meshgrid(CS,RS,ZS,AS,LS,indexing='ij'); top=np.array([[min(cap(int(a),int(l)),p['Mtop']) for l in LS] for a in AS],float)[None,None,None]; one=L==1; M=np.where(one,A,np.minimum(top,p['M0']+r/p['rm']))   # meanings: the letters themselves, or limited by the code and by the replicator
    w=phi(M,p)/phi(p['Mtop'],p)*(A/4)**(math.log(p['W'])/math.log(1.5)); ce,re=c*w,r*w; P=c+r+z
    om=(p['w0']*10**(-ce/p['dc'])+p['floor'])*((A-1)/3)**p['k']*np.where(A%2,p['odd'],1.0)                          # odds of a wrong letter; error = om/(1+om)
    Q=np.exp(-p['kap']*P*np.log(M)/np.log(A)*np.log1p(om))                                                        # only the share kap of the parts matters, on the tape as in the product
    ow=p['e0']*(np.exp(-p['gb']*(L-1))+p['hb']*(L-1)**p['hq'])*10**(-re/p['dr'])+p['floor']                          # odds of a wrong word: weak pairing of short words + handling of long ones
    ow=np.where(one,0.0,ow); ok=lambda m:np.exp(-p['kap']*np.minimum(m,p['mod'])*np.log1p(ow))                                                # share of working products of size m
    y=1+(p['Y']-1)*re/(re+p['r1']); q=p['s1']*(z/5)*phi(M,p)/phi(4.0,p)*np.where(one,p['d'],1.0)*y*ok(z); q=np.where(~one&(r<p.get('rmin',0)),0.0,q); B=1+q/(1+q/p['Bmax'])   # optional rmin: words mean nothing without a replicator of that size
    cost=1+p['mu']*(c/ok(c)+r/ok(r)+z/ok(z))+p['tau']*L*P*10**(-ce/p['ds']); return B/cost,Q,top[0,0,0]
def moves(p,ka,Q,M,free=True,freezeL=False,step=False):
    """step: reading can only start with two-letter words; otherwise it can start with any length, because nothing is written in words yet."""
    n=ka.size; dest=-np.ones((n,14),np.int64); pr=np.zeros((n,14)); I=np.indices(SHAPE).reshape(5,-1); S=[CS,RS,ZS]; parts=np.stack([S[k][I[k]] for k in range(3)]); P=parts.sum(0); nu=p['nu']
    ix=lambda J:np.ravel_multi_index(tuple(J),SHAPE); near=lambda G,x:np.abs(G[None,:]-x[:,None]).argmin(1); q=Q.ravel(); stay=q.copy()
    for k in range(3):
        J=I.copy(); can=J[k]+1<SHAPE[k]; J[k]=np.minimum(J[k]+1,SHAPE[k]-1); dest[:,1+k]=np.where(can,ix(J),-1); pr[:,1+k]=np.where(can,nu*q,0)
        J=I.copy(); can=J[k]>0; J[k]=np.maximum(J[k]-1,0); d=(1-q)*parts[k]/np.maximum(P,1); dest[:,4+k]=np.where(can,ix(J),-1); pr[:,4+k]=np.where(can,nu*q+d,0)
    direct=I[4]==0; Mx=np.where(direct,M[I[3],0],np.minimum(M[I[3],I[4]],p['M0']+parts[1]/p['rm'])); code=(P>0)|free
    for s,(ax,st) in enumerate(((3,1),(3,-1),(4,1),(4,-1),(4,2),(4,3),(4,4))):
        J=I.copy(); t=J[ax]+st; can=code&(t>=0)&(t<SHAPE[ax])&~(freezeL and ax==4)&((direct&(not step)) if st>1 else True); J[ax]=np.clip(t,0,SHAPE[ax]-1); kept=np.minimum(1.0,M[J[3],J[4]]/Mx)
        if ax==4: kept=np.where(direct,1.0,kept*p['chi'])                  # parts that work by shape go on working when reading starts; a change of word length spoils what is written
        elif st<0: kept=kept*p['keep']
        if ax==4 and st>0: can=can&~(direct&(parts[1]<p.get('rmin',0)))                                          # optional rmin: reading cannot start without it
        for k in range(3): J[k]=near(S[k],parts[k]*kept)
        if p.get('only3') and ax==4: can=can&direct&(J[4]==2)                                                       # words have three letters from the first word on
        dest[:,7+s]=np.where(can,ix(J),-1); pr[:,7+s]=np.where(can,nu*q,0)
    dest[:,0]=np.arange(n); pr[:,0]=1-pr[:,1:].sum(1); assert (pr[:,0]>=-1e-12).all(); return dest,np.maximum(pr,0)
@njit
def pois(l):
    if l<=0: return 0.0
    if l<1e-3: return 1.0 if np.random.random()<l else 0.0
    if l>1e6: return np.floor(l+np.sqrt(l)*np.random.normal()+0.5)
    return float(np.random.poisson(l))
@njit
def run(ka,dest,pr,starts,U0,T,epochs,dt,every,seed):
    """Births and deaths as in the CLM Poisson solver, with one Poisson draw per destination cell (shown equivalent in round 1). Keeps only the totals per c, r, z, code."""
    np.random.seed(seed); n=ka.size; u=np.zeros(n); f=T-U0*len(starts); w=0.0; b=np.zeros(n); occ=np.zeros(n,np.int64); flag=np.zeros(n,np.uint8); no=0; hi=0
    for q0 in starts: u[q0]=U0; occ[no]=q0; flag[q0]=1; no+=1
    ns=epochs//every+1; snap=np.zeros((ns,n),np.float32); si=0
    for e in range(0,epochs+1,dt):
        if e%every==0 and si<ns: snap[si]=u; si+=1
        n0=no; tb=0.0; td=0.0; ex=0.0; rec=w
        for q in range(n0): ex+=u[occ[q]]*ka[occ[q]]
        ex*=dt*max(f,0.0)/T; sc=1.0 if ex<=f+rec else (f+rec)/ex
        for q in range(n0):
            i=occ[q]; base=u[i]*ka[i]*dt*max(f,0.0)/T*sc
            for k in range(dest.shape[1]):
                j=dest[i,k]
                if j<0 or pr[i,k]<=0: continue
                if flag[j]==0: flag[j]=1; occ[no]=j; no+=1
                b[j]+=base*pr[i,k]
        for q in range(n0): i=occ[q]; g=min(pois(u[i]*0.01*dt),u[i]); u[i]-=g; td+=g
        for q in range(no): i=occ[q]; x=pois(b[i]); b[i]=0.0; u[i]+=x; tb+=x
        q=0
        while q<no:
            if u[occ[q]]<=0: flag[occ[q]]=0; no-=1; occ[q]=occ[no]
            else: q+=1
        hi=max(hi,no); f+=rec-tb; w+=td-rec
        if no==0: break
    return snap[:si],hi
def simulate(p,epochs,dt,every,seed,free=False,freezeL=False,step=False,start=((7,0),),T=1e18,U0=1000.0):
    ka,Q,M=tables(p); dest,pr=moves(p,ka,Q,M,free,freezeL,step); s,hi=run((K0*ka).ravel(),dest,pr,np.array([np.ravel_multi_index(tuple(x) if len(x)==5 else (0,0,0)+tuple(x),SHAPE) for x in start],np.int64),U0,T,epochs,dt,every,seed)
    return ka,Q,M,s.reshape((-1,)+SHAPE),hi
