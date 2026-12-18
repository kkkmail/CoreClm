import sys,json,re,glob,time
sys.path.insert(0,'C:/GitHub/CoreClm/specs/0047/.manual/tools')
from collections import Counter
from engine5 import *
R=json.load(open('arms5_cost.json'))+json.load(open('arms5.json')); by={}
for r in R: by.setdefault(r['arm'],{})[r['seed']]=r
code=lambda q:(q['A'],q['L'])
print('cG of those that left', {a:sorted((round(r['p']['cG'],4)) for r in by[a].values() if r['end']['zeta']>=2) for a in ('soup@0.03','soup@0.1')})
allc=[(r['p']['cG'],r['end']['zeta']>=2) for a in ('soup@0.03','soup@0.1','soup@0.3','soup') for r in by[a].values()]
for lo,hi in ((0,.002),(.002,.005),(.005,.01),(.01,1)): q=[x for c,x in allc if lo<=c<hi]; print('cG',lo,hi,len(q),sum(q))
print('short of best in soup@0 -> keep1, fixed3:')
for k in (12,22,53,64,103,107,114):
    print(k,{a:(code(by[a][k]['end']),round(by[a][k]['end']['zeta']),round(by[a][k]['fitness'],3)) for a in ('soup@0','keep1@0','keep0@0','fixed3@0','nopath@0')},'best',code(by['soup@0'][k]['opt']))
print('full-cost nopath stored',sum(r['end']['zeta']>=2 for r in by['nopath'].values()))
print('fixed3 4x3 routes')
for k in (12,22,34,53): print(k,' -> '.join(f"{x['A']}x{x['L']} M{x['M']} g{x['g']} z{x['zeta']:.0f} @{x['epoch']//1000}k" for x in by['fixed3@0'][k]['path'][-6:]))
# section 6 item 2
B=lambda z:1+(z+z*z/2)/(1+(z+z*z/2)/10)
zz=np.linspace(0,20000,2000001)/Z0
for kap in (.1,.06,.05,.04,.03,.02,.01,.005,.002,.001):
    v=np.log(B(zz))-kap*zz*Z0; i=v.argmax(); print('kappa',kap,'zeta*',round(zz[i]*Z0,1),end=' | ')
print()
# section 6 item 5: information without machine
t=time.time(); n=0; pays={g:0 for g in range(9)}
for k in by['soup@0']:
    p=draw(k)
    for g in range(9):
        best=0
        for A in AS:
            for L in (LS if g else LS[:1]):
                for M in MS:
                    if M<=limit(int(A),int(L),p):
                        v=rate(int(A),int(L),int(M),g,p)
                        if v[Z>2].max()>v[0]: best=1; break
                if best: break
            if best: break
        pays[g]+=best
    n+=1
    if time.time()-t>25: break
print('sets',n,'some code in which storing info beats storing none, by grade',pays)
for f in sorted(glob.glob('fast2d_C*.txt')):
    rows=[tuple(float(x) for x in re.findall(r'[-+]?\d+\.?\d*',l)[:3]) for l in open(f) if 'ee=' in l]
    d={int(a):(b,c) for a,b,c in rows}; cr={}
    for th in (.1,.5,.9):
        for (a,b,c),(a2,b2,c2) in zip(rows,rows[1:]):
            if abs(b2)>=th: w=(th-abs(b))/(abs(b2)-abs(b)); cr[th]=(round(a+w*(a2-a)),round(c+w*(c2-c),1)); break
    print(f,'60k',d.get(60000),'200k',d.get(200000),'cross |ee|',cr)
print(open('fast2d_C0_seed4.txt').read()[600:1700])
