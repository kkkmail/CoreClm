import json,statistics as st
from collections import Counter
B=json.load(open('static7.json'))
for k,W in B.items():
    up=[w for w in W if w[5]>2]; c=Counter((w[1],w[2]) for w in up); n=len(up)
    print(k,n,'4x4 rank',[x for x,_ in c.most_common()].index((4,4))+1 if (4,4) in c else None,round(100*c[(4,4)]/n,1),[(x,round(100*v/n,1)) for x,v in c.most_common(9)], 'all',len(W))
R=json.load(open('arms5_cost.json'))
arms=list(dict.fromkeys(r['arm'] for r in R)); print(arms)
v=[r for r in R if r['arm']==arms[0]]
R2=json.load(open('arms5.json')); s=[r for r in R2 if r['arm']=='soup']
cg=[r['p']['cG'] for r in s]; print('cG median of 60',st.median(cg),min(cg),max(cg),'slow g1',st.median([c/(1+c) for c in cg]), 'per-grade at g8', st.median([1-(1+7*c)/(1+8*c) for c in cg]))
for a in arms:
    X=[r for r in R if r['arm']==a]; 
    ns=[r for r in X if r['end']['zeta']<2]
    print(a,'not stored',len(ns),Counter((r['end']['A'],r['end']['L'],min(r['end']['g'],9)) for r in ns).most_common(8))
for r in R:
    if r['arm']=='soup@0' and r['end']['zeta']>=2:
        Ls=[(q['L'],q['A'],q['M'],q['g'],round(q['zeta']),q['epoch']//1000) for q in r['path']]
        out=[]
        for q in Ls:
            if not out or out[-1][:2]!=q[:2]: out.append(q)
        print(r['seed'],round(r['p']['chi'],2),out,'best',r['opt']['A'],r['opt']['L'],r['end']['M'],r['end']['g'])
for r in R:
    if r['arm']=='fixed3@0' and r['end']['zeta']>=2:
        print('f3',r['seed'],[(q['A'],q['M'],q['g'],round(q['zeta']),q['epoch']//1000) for q in r['path']][-4:],'best',r['opt']['A'],r['opt']['L'])
