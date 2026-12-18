import sys,json,statistics as st,math
sys.path.insert(0,'C:/GitHub/CoreClm/specs/0047/.manual/tools')
from collections import Counter
from engine5 import *
R=json.load(open('arms5_cost.json')); D=json.load(open('arms5.json')); by={}
for r in R+D: by.setdefault(r['arm'],{})[r['seed']]=r
code=lambda q:(q['A'],q['L'])
for a,d in by.items():
    dead=[k for k,r in d.items() if r['end']['epoch']<600000]
    print(a,'n',len(d),'end epoch<600k:',len(dead),Counter(d[k]['end']['epoch'] for k in dead).most_common(3),'food~1',sum(r['end']['food']>.99 for r in d.values()))
dead={k for k,r in by['soup@0'].items() if r['end']['food']>.99}
for k in sorted(by['soup@0']):
    p=dict(by['soup@0'][k]['p']); ks=rate(12,1,12,0,p)[0]
    if k in dead or ks<.1: print(k,'dead' if k in dead else 'alive','k0*ka soup',round(.1*ks,5),'vs gamma0 .01; best 1-letter any A g=0',round(.1*max(rate(int(A),1,2,0,p)[0] for A in AS),4))
print('dead sets same across arms', {a:{k for k,r in d.items() if r['end']['food']>.99}==dead for a,d in by.items()})
for a in ('soup@0','nobarrier@0','keep0@0','keep1@0','fixed3@0','nopath@0'):
    up=[r for r in by[a].values() if r['end']['zeta']>=2]
    print('\n',a,len(up),'end L2',sum(r['end']['L']==2 for r in up),'of them best L2',sum(r['end']['L']==2 and r['opt']['L']==2 for r in up),'of them best code',sum(r['end']['L']==2 and code(r['end'])==code(r['opt']) for r in up))
    print('  fitness of non-best',sorted(round(r['fitness'],3) for r in up if code(r['end'])!=code(r['opt'])))
    print('  best codes',Counter(code(r['opt']) for r in up).most_common(8))
    print('  end g',Counter(r['end']['g'] for r in up),' end M',Counter((code(r['end']),r['end']['M']) for r in up).most_common(12))
    first=[next(q['epoch'] for q in r['path'] if q['zeta']>=2)//1000 for r in up]; print('  first storage (k)',sorted(first), 'g then',Counter(next(q['g'] for q in r['path'] if q['zeta']>=2) for r in up))
    print('  4x3 end: best', [(r['seed'],code(r['opt'])) for r in up if code(r['end'])==(4,3)])
    print('  4x3 best among stored', sum(code(r['opt'])==(4,3) for r in up),'ended there',sum(code(r['opt'])==(4,3)==code(r['end']) for r in up))
for a,b_ in (('soup@0','nobarrier@0'),('soup@0','nopath@0')):
    s=[k for k in by[a] if by[a][k]['end']['zeta']>=2]; print(a,b_,[(k,code(by[a][k]['end']),code(by[b_][k]['end']),code(by[a][k]['opt'])) for k in s])
print('end state, alive and not stored, per arm (A,L,g):')
for a in ('soup','soup@0.3','soup@0.1','soup@0.03','soup@0'):
    X=[r for r in by[a].values() if r['end']['food']<.99 and r['end']['zeta']<2]; print(a,len(X),'A',Counter(r['end']['A'] for r in X),'g=0',sum(r['end']['g']==0 for r in X),'A2&g0',sum(r['end']['g']==0 and r['end']['A']==2 for r in X))
print('barrier: required grade at L=3, 4 over 60 sets', [ (L,round(min(need(L,r['p']) for r in by['soup@0'].values()),2),round(max(need(L,r['p']) for r in by['soup@0'].values()),2), 'b at g=8 min',round(min(b(L,8,r['p']) for r in by['soup@0'].values()),3)) for L in (3,4,5,6,7)])
