import sys,json,math
sys.path.insert(0,'C:/GitHub/CoreClm/specs/0047/.manual/tools')
from collections import Counter
from engine5 import *
R=json.load(open('arms5_cost.json')); by={}
for r in R: by.setdefault(r['arm'],{})[r['seed']]=r
for a0 in (2.4,3.7): w=3*math.exp(-a0); print('err g0',w/(1+w))
for a1 in (6,9): w=3*math.exp(-a1); print('err g8',w/(1+w))
def bestL3(p):
    b=(-1,)
    for A in AS:
        for M in MS:
            if M<=limit(int(A),3,p):
                v=rate(int(A),3,int(M),8,p).max()
                if v>b[0]: b=(float(v),int(A),int(M))
    return b
c=Counter(); e=Counter(); same=0
for k,r in by['fixed3@0'].items():
    q=bestL3(r['p']); up=r['end']['zeta']>=2
    if up: c[q[1]]+=1; e[r['end']['A']]+=1; same+=q[1]==r['end']['A']
print('fixed3 stored: best alphabet among 3-letter codes',c,'ended',e,'same',same)
allL3=Counter(bestL3(r['p'])[1] for r in by['fixed3@0'].values()); print('all 60 best alphabet given L=3',allL3)
for a in ('soup@0','fixed3@0'):
    print(a,'median fitness of end, stored',np.median([r['fitness'] for r in by[a].values() if r['end']['zeta']>=2]))
s=[k for k in by['soup@0'] if by['soup@0'][k]['end']['zeta']>=2 and by['fixed3@0'][k]['end']['zeta']>=2]
print('same 21: fitter end soup / fixed3 / equal',sum(by['soup@0'][k]['fitness']>by['fixed3@0'][k]['fitness']+1e-9 for k in s),sum(by['soup@0'][k]['fitness']<by['fixed3@0'][k]['fitness']-1e-9 for k in s),len(s))
print('both 4x3 best & not reached: soup',[k for k in s if (by['soup@0'][k]['opt']['A'],by['soup@0'][k]['opt']['L'])==(4,3)])
u=[r for r in by['soup@0'].values() if r['end']['zeta']>=2]
f=lambda r:next(q['epoch'] for q in r['path'] if q['zeta']>=2)//1000
print('per 100k',Counter(f(r)//100 for r in u))
print('L2 enders: epochs since first storage',sorted((600-f(r),r['seed'],r['opt']['L']) for r in u if r['end']['L']==2))
