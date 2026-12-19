"""The formulas of the proposal (section 6) written out again one state at a time and compared with ladder.py at random points; then the mutation table: probabilities sum to 1, every
destination is on the grid, and the shares kept after a change of code are as written."""
import math, random
from ladder import *
def direct(c,r,z,A,L,p):
    P=c+r+z; phi=lambda n:n**p['h']/(n**p['h']+p['n0']**p['h']); M=A if L==1 else min(cap(A,L),20,p['M0']+r/p['rm']); ce,re=c*phi(M)/phi(20),r*phi(M)/phi(20)
    wc=(p['w0']*10**(-ce/p['dc'])+1e-6)*((A-1)/3)**p['k']*(p['odd'] if A%2 else 1); Q=(1+wc)**(-p['kap']*P*math.log(M)/math.log(A))
    wr=0 if L==1 else p['e0']*(math.exp(-p['gb']*(L-1))+p['hb']*(L-1)**p['hq'])*10**(-re/p['dr'])+1e-6; ok=lambda m:(1+wr)**(-p['kap']*min(m,p['mod']))
    y=1+(p['Y']-1)*re/(re+p['r1']); q=p['s1']*(z/5)*phi(M)/phi(4)*(p['d'] if L==1 else 1)*y*ok(z); B=1+q/(1+q/p['Bmax'])
    return B/(1+p['mu']*(c/ok(c)+r/ok(r)+z/ok(z))+p['tau']*L*P*10**(-ce/p['ds'])),Q
random.seed(5); worst=0
for s in range(200):
    p=draw(s); ka,Q,_=tables(p)
    for _ in range(20):
        i=tuple(random.randrange(n) for n in SHAPE); a=direct(*(float(G[j]) if n<3 else int(G[j]) for n,(G,j) in enumerate(zip((CS,RS,ZS,AS,LS),i))),p); worst=max(worst,abs(a[0]/ka[i]-1),abs(a[1]-Q[i])/max(a[1],1e-300) if a[1]>1e-200 else 0)
print('largest relative difference over 4000 points:',worst)
p=draw(3); ka,Q,top=tables(p); dest,pr=moves(p,ka,Q,top,True); print('rows sum to 1:',abs(pr.sum(1)-1).max(),'| destinations on grid:',((dest>=-1)&(dest<ka.size)).all(),'| no probability without destination:',(pr[dest<0]==0).all())
ix=lambda *t:np.ravel_multi_index(t,SHAPE); i=ix(6,5,8,2,2); D={tuple(int(x) for x in np.unravel_index(d,SHAPE)):w for d,w in zip(dest[i],pr[i]) if w>0}; S=lambda t:(int(CS[t[0]]),int(RS[t[1]]),int(ZS[t[2]]),f'{AS[t[3]]}x{LS[t[4]]}')
print('from',S((6,5,8,2,2)),'chi',round(p['chi'],2),'keep',round(p['keep'],2)); [print('   ->',S(t),f'{w:.3g}') for t,w in D.items()]
i=ix(6,5,8,2,0); print('from shape 4x1:',[S(tuple(int(x) for x in np.unravel_index(d,SHAPE))) for d,w in zip(dest[i],pr[i]) if w>0][7:])
