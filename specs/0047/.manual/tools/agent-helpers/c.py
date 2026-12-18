import json,statistics as st
from collections import Counter
B=json.load(open('static7.json')); print({k:len(v) for k,v in B.items()})
for k,W in B.items():
    up=[w for w in W if w[5]>2]; c=Counter((w[1],w[2]) for w in up); N=len(up); print(k,N,'4x3',c[4,3],round(c[4,3]/N,4),'4x4',c[4,4],round(c[4,4]/N,4),[(x,round(100*v/N,1)) for x,v in c.most_common(6)],'meanL',round(sum(w[2] for w in up)/N,2))
f=B['full']; up=[w for w in f if w[5]>2]; 
print('M by code full',{c:Counter(w[3] for w in up if (w[1],w[2])==c) for c in [(2,5),(12,2),(10,2),(3,4),(4,3),(6,2),(4,4),(2,6),(2,7),(8,2)]})
print('static g',Counter(w[4] for w in up))
m=json.load(open('static7_map.json'))
print(len(m),len(m[0][2]))
for r,k,w in m:
    u=[x for x in w if x[5]>2]
    if (r,k) in ((2.0,1.0),(2.0,1.5),(1.5,1.0),(1.0,4.0),(1.0,3.0),(1.1,4.0)): print(r,k,len(u),'A',Counter(x[1] for x in u))
for r in (1.0,1.1,1.25,1.5,2.0): print(r,[round(100*sum((x[1],x[2])==(4,3) for x in w if x[5]>2)/sum(x[5]>2 for x in w)) for rr,k,w in m if rr==r])
