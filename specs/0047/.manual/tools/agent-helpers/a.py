import json,statistics as st
from collections import Counter
R=json.load(open('arms5_cost.json')); D=json.load(open('arms5.json'))
by={}
for r in R: by.setdefault(r['arm'],{})[r['seed']]=r
by2={}
for r in D: by2.setdefault(r['arm'],{})[r['seed']]=r
print(R[0].keys(), R[0]['end'])
for a,d in by.items(): print(a,'median cG',round(st.median(r['p']['cG'] for r in d.values()),5), 'occ max',max(r['occupied'] for r in d.values()))
print('full','median cG',st.median(r['p']['cG'] for r in by2['soup'].values()))
s=by['soup@0']
print('--- soup@0 stored')
for k,r in s.items():
    if r['end']['zeta']>=2:
        print(k,'chi',round(r['p']['chi'],2),'end',r['end']['A'],r['end']['L'],r['end']['M'],'g',r['end']['g'],'z',round(r['end']['zeta']),'sh',round(r['end']['share'],2),'best',tuple(r['opt'].values())[:4],'fit',round(r['fitness'],3))
        print('    ',' -> '.join(f"{x['A']}x{x['L']} M{x['M']} g{x['g']} z{x['zeta']:.0f} @{x['epoch']//1000}k" for x in r['path']))
print('--- soup@0 not stored')
for k,r in s.items():
    if r['end']['zeta']<2:
        print(k,r['end']['A'],r['end']['L'],r['end']['M'],'g',r['end']['g'],'share',round(r['end']['share'],2),'food',r['end']['food'],'z',round(r['end']['zeta'],2),'beta*core',round(r['p']['beta']*r['p']['core'],2),'best',tuple(r['opt'].values())[:4],'npath',len(r['path']),'nopath z',round(by['nopath@0'][k]['end']['zeta'],1))
