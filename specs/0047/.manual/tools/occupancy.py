"""How many grid points does a population occupy? One viable set, dynamics on zeta x A x L x M x grade; the count sets the cost per step."""
import json, sys
from engine3 import *
from arms3 import draw
seed=json.load(open('viable.json'))[int(sys.argv[1])]; p={**draw(seed),'A0':0}
s,f=simulate(p,epochs=400_000,dt=8,every=40_000,seed=seed); n=int(build(p)[1].sum())*NZ*G
print('valid grid points',n)
for k in range(len(s)):
    u=s[k]; o=u>0; print(f'epoch {k*40_000:7d}: occupied {int(o.sum()):6d} ({100*o.sum()/n:4.1f}%), more than 1e-6 of the population {int((u>1e-6*u.sum()).sum()):5d}', describe(s[k:k+1],f[k:k+1],0)[0][1:7])
