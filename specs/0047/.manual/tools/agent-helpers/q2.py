import re,glob,json,statistics as st,sys
from collections import Counter
for f in sorted(glob.glob('fast2d_*.txt')):
    rows=[(int(m[1]),float(m[2]),float(m[3])) for m in re.finditer(r'(\d+) ee=([+-][\d.]+) inf=\s*([\d.]+)',open(f).read())]
    out=[]
    for th in (.05,.1,.25,.5,.8,.9):
        r=next((r for r in rows if abs(r[1])>=th),None); out.append((th,r[0]//1000,r[2]) if r else None)
    e60=next(r for r in rows if r[0]==60000); print(f,out,'60k',e60[1:],'end',rows[-1])
R=json.load(open('arms5_cost.json'))
S=[r for r in R if r['arm']=='soup@0']
for r in S:
    if r['end']['A']==12 and r['end']['L']==1 and r['end']['g']==0: print('stuck',r['seed'],r['end'],'k',round(r['p']['k'],2),'core',round(r['p']['core'],2),'beta',round(r['p']['beta'],1))
stuck={r['seed'] for r in S if r['end']['A']==12 and r['end']['L']==1 and r['end']['g']==0}
N=[r for r in R if r['arm']=='nopath@0']; print(len(stuck),'stuck sets in nopath stored:',sum(r['end']['zeta']>=2 for r in N if r['seed'] in stuck))
for a in ('soup@0','soup@0.03','soup@0.1','soup@0.3'):
    X=[r for r in R if r['arm']==a]; print(a,'2x1',sum(r['end']['A']==2 and r['end']['L']==1 for r in X),'2x1 g0',sum(r['end']['A']==2 and r['end']['L']==1 and r['end']['g']==0 for r in X),'occ',max(r['occupied'] for r in X))
