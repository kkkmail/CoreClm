"""How good must the first copier be? Exact answer for dividing compartments, no simulation.

A compartment holds K tapes, i of them right. During one generation each right tape is spoiled by decay with probability 1 - v. Then the pool is copied up to 2K: the copier takes
ANY tape that is there, right or wrong, and a copy of a right tape is right with probability Q = q^n (n letters that matter, q = chance that one letter is copied right). Each
daughter gets K of the 2K at random. A compartment with i right tapes grows (1 + s*g(i)) times as fast as a plain soup, per generation of the soup. The right tape is kept if the
largest eigenvalue of the growth matrix over i >= 1 exceeds 1, the growth of a soup without it. g: 'any' = one right tape is enough; 'share' = the gain is proportional to i / K."""
import numpy as np, math
from functools import lru_cache
lg=math.lgamma
def lch(n,k): return lg(n+1)-lg(k+1)-lg(n-k+1) if 0<=k<=n else -np.inf
@lru_cache(None)
def deal(K): return np.array([[math.exp(lch(r,j)+lch(2*K-r,K-j)-lch(2*K,K)) if j<=r and K-j<=2*K-r else 0.0 for j in range(K+1)] for r in range(2*K+1)])
@lru_cache(None)
def spoil(K,v): return np.array([[math.exp(lch(i,j))*v**j*(1-v)**(i-j) if j<=i else 0.0 for j in range(K+1)] for i in range(K+1)])
def transition(K,Q,v):
    """T[i,j]: chance that a daughter has j right tapes when the mother started with i."""
    P=np.eye(K+1,2*K+1); r=np.arange(2*K+1)                                      # P[i, r] = chance of r right tapes while the pool grows from K to 2K
    for n in range(K,2*K):
        up=np.clip(r/n,0,1)*Q; new=P*(1-up); new[:,1:]+=(P*up)[:,:-1]; P=new
    return spoil(K,v)@P@deal(K)
def growth(K,Q,s,v,form):
    i=np.arange(1,K+1); g=np.ones(K) if form=='any' else i/K
    return np.abs(np.linalg.eigvals((1+s*g)[:,None]*transition(K,Q,v)[1:,1:])).max()
def qmin(K,s,v,form):
    if growth(K,1.0,s,v,form)<=1: return float('nan')
    if growth(K,0.0,s,v,form)>1: return 0.0
    lo,hi=0.0,1.0
    for _ in range(30):
        m=(lo+hi)/2; lo,hi=(lo,m) if growth(K,m,s,v,form)>1 else (m,hi)
    return hi
if __name__=='__main__':
    print('check, K = 1: Q_min should be 2/((1+s)v) - 1')
    for s,v in ((.2,1),(.5,1),(.5,.8),(1,.7)): print(f'  s={s} v={v}: {qmin(1,s,v,"any"):.4f}  formula {2/((1+s)*v)-1:.4f}')
    S=(.1,.3,1,2,3,10)
    for v in (1.0,.8,.5):
        for form in ('any','share'):
            print(f'\nsmallest share of right copies Q that keeps the tape; tape survives a generation with v={v}; gain form: {form}   (nan = never kept, 0 = kept without copying)')
            print('   K  '+''.join(f'   s={s:<5}' for s in S))
            for K in (1,5,10,30): print(f'{K:4d}  '+''.join(f'{qmin(K,s,v,form):9.3f}' for s in S))
    for v in (.8,.5):
        print(f'\naccuracy per letter q = Q^(1/n) needed; K = 10, gain form share, v={v}'); print('   n  '+''.join(f'   s={s:<5}' for s in S))
        for n in (4,6,8,10,15,20,30,45): print(f'{n:4d}  '+''.join(f'{qmin(10,s,v,"share")**(1/n):9.3f}' for s in S))
