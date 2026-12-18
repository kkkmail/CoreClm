import sys; sys.dont_write_bytecode=True
sys.path.insert(0,'C:/GitHub/CoreClm/specs/0047/.manual/tools')
import json,statistics as st,math
import numpy as np
src=open('C:/GitHub/CoreClm/specs/0047/.manual/tools/engine5.py').read().replace('from engine4 import run','')
exec(src)
V=json.load(open('C:/GitHub/CoreClm/specs/0047/.artifacts/viable7.json')); P=[draw(s) for s in V]
print('phi36/phi25 median',st.median([phi(36,p)/phi(25,p) for p in P]))
A=json.load(open('C:/GitHub/CoreClm/specs/0047/.artifacts/arms5_cost.json')); seeds=[r['seed'] for r in A if r['arm']=='soup@0']
low=0
for s in seeds:
    p=draw(s); p['cG']=0.0; x=K0*rate(12,1,12,0,p)[0]
    nb=max(K0*rate(a,1,m,g,p)[0] for a,m,g in ((10,7,0),(12,12,1)))
    if x<G0: low+=1; print(s,round(x,5),'neighbour',round(nb,5),'best soup any',round(max(K0*rate(int(a),1,2,g,p)[0] for a in AS for g in range(G)),4))
print('sets of 60 whose starting soup replicates slower than it decays at full food:',low)
print('all viable',sum(K0*rate(12,1,12,0,{**p,'cG':0.0})[0]<G0 for p in P),'of',len(P))
