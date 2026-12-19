"""Independent checks. 1: Monte Carlo of dividing compartments against the eigenvalue answer of first_step.py. 2: when does a better copier start to pay (rule: the rest of the
tape is longer than d/ln 10 parts) and where is the gap (a*P*w < ln sigma), by direct search."""
import numpy as np, math
from first_step import growth
def mc(K,Q,s,v,form,n=4000,gens=60,seed=1):
    g=np.random.default_rng(seed); i=np.full(n,K); lr=[]
    for t in range(gens):
        i=g.binomial(i,v); r=i.copy()
        for m in range(K,2*K): r=r+(g.random(n)<r/m*Q)
        f=1+s*((i0>0) if form=='any' else i0/K) if t else np.ones(n)*1.0
        d=np.concatenate([g.hypergeometric(r,2*K-r,K),]); d2=r-d; kids=np.concatenate([d,d2]); w=np.concatenate([f,f])/2; w=w*(kids>0)
        if t>20: lr.append(math.log(w.sum()/n))
        if w.sum()==0: return 0.0
        i=kids[g.choice(2*n,n,p=w/w.sum())]; i0=i.copy()
    return math.exp(np.mean(lr))
if __name__=='__main__':
    print('growth of the tape-bearing line per soup generation: simulation vs eigenvalue')
    for K,Q,s,v,form in ((1,.5,1,.8,'any'),(5,.6,1,.8,'share'),(10,.9,1,.8,'share'),(10,.3,2,.8,'any'),(30,.9,3,.5,'share')): print(f'  K={K} Q={Q} s={s} v={v} {form}: {mc(K,Q,s,v,form):.3f} vs {growth(K,Q,s,v,form):.3f}')
    print('copier starts to pay: shortest rest-of-tape P0 at which some small copier (1 part) raises Q, by search, vs d/ln10')
    for d in (15,40,100,300):
        for w0 in (.05,.5):
            lnQ=lambda c,P0:-(P0+c)*math.log1p(w0*10**(-c/d)); P0=next(x for x in range(1,2000) if lnQ(1,x)>lnQ(0,x)); print(f'  d={d} w0={w0}: {P0} vs {d/math.log(10):.1f}')
    print('gap: copier-only tape, largest d with no gap, by search, vs e*ln10*ln(sigma)/(a*w0)  (small-error formula)')
    for a,w0,ls in ((1,.1,1),(2.2,.1,1),(2.2,.1,2.3),(1,.2,2.3)):
        ok=lambda d:max(a*c*w0*10**(-c/d) for c in np.arange(1,4000,1.0))<ls; d=1
        while ok(d): d+=.5
        print(f'  a={a} w0={w0} ln sigma={ls}: {d} vs {math.e*math.log(10)*ls/(a*w0):.1f}')
