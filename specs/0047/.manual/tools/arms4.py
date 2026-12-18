"""Full dynamics on the engine4 model for sets in which information can pay (viable6.json, written by static6.py). Each arm changes one thing:
soup       start from the soup, 12 letters x length 1, no machine, no information
nobarrier  as soup, but reading longer words needs no better machine
keep0/keep1  as soup, but a change of word length destroys all / none of the coded information (soup draws the retained share at random)
step3      as soup, but words are 3 letters long from the start and only the number of meanings grows
nopath     every encoding is seeded at once, so nothing depends on the route"""
import sys, json
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from engine4 import *
ARMS=('soup','nobarrier','keep0','keep1','step3','nopath')
def job(a):
    seed,arm,epochs,every,hmax=a; p=draw(seed); p['hmax']=hmax; starts=None
    if arm=='nobarrier': p['greq']={L:1.5 for L in range(2,8)}
    if arm=='keep0': p['chiL']=0.0
    if arm=='keep1': p['chiL']=1.0
    if arm=='step3': starts=lambda ok:[(0,5,2,4,0)]
    if arm=='nopath': starts=lambda ok:[(0,a,l,m,g) for a,l,m in zip(*(x.tolist() for x in np.nonzero(ok))) for g in range(G)]
    ka,s,f=simulate(p,epochs,8,every,seed=seed,starts=starts); path=[]; occ=0; last=None
    for k,u in enumerate(s):
        t=u.sum()
        if t==0: last=dict(epoch=k*every,A=0,L=0,M=0,g=0,share=0,zeta=0,food=1.0); path.append(last); break
        c=u.sum(0); a,l,m,g=np.unravel_index(c.argmax(),c.shape); occ=max(occ,int((u>0).sum()))
        last=dict(epoch=k*every,A=int(AS[a]),L=int(LS[l]),M=int(MS[m]),g=int(g),share=float(c.max()/t),zeta=float((u.sum((1,2,3,4))*Z).sum()/t),food=float(f[k]))
        if not path or any(path[-1][q]!=last[q] for q in 'ALMg'): path.append(last)
    b=np.unravel_index(ka.argmax(),SHAPE); Ralong=ka.max(0); e=(int(np.nonzero(AS==last['A'])[0][0]),int(last['L'])-1) if last['A'] else None
    return dict(seed=seed,arm=arm,p=p,path=path,end=last,occupied=occ,opt=dict(A=int(AS[b[1]]),L=int(LS[b[2]]),M=int(MS[b[3]]),g=int(b[4]),zeta=float(Z[b[0]])),
                fitness=float(Ralong[e].max()/ka.max()) if e else 0.0)              # best possible with the final A x L, relative to the best encoding
if __name__=='__main__':
    n,epochs,every,procs,out=int(sys.argv[1]),int(sys.argv[2]),int(sys.argv[3]),int(sys.argv[4]),sys.argv[5]
    skip,hmax=(int(sys.argv[6]),float(sys.argv[7])) if len(sys.argv)>7 else (0,0.0)          # sets to skip, and the level at which the benefit of information levels off (0 = never)
    if len(sys.argv)>8: ARMS=tuple(sys.argv[8].split(','))
    seeds=json.load(open('viable6.json'))[skip:skip+n]
    with ProcessPoolExecutor(procs) as ex: res=list(ex.map(job,[(s,a,epochs,every,hmax) for s in seeds for a in ARMS]))
    json.dump(res,open(out,'w')); cnt=lambda R,w,q:sorted(Counter(r[w][q] for r in R).items())
    for arm in ARMS:
        R=[r for r in res if r['arm']==arm]; N=len(R)
        print(f"{arm:10s} runs {N} | end A x L",[(f'{a}x{l}',c) for (a,l),c in Counter((r['end']['A'],r['end']['L']) for r in R).most_common(8)],'| end L',cnt(R,'end','L'),'| end A',cnt(R,'end','A'),
              '| best L',cnt(R,'opt','L'),'| reached best A x L',sum((r['end']['A'],r['end']['L'])==(r['opt']['A'],r['opt']['L']) for r in R),'| median end zeta',round(float(np.median([r['end']['zeta'] for r in R])),1),'| median relative fitness',round(float(np.median([r['fitness'] for r in R])),2),'| max occupied',max(r['occupied'] for r in R))
    print('\nroutes from the soup (length changes and where they happened):')
    for r in [r for r in res if r['arm']=='soup'][:16]: print(r['seed'],' -> '.join(f"{x['A']}x{x['L']} M{x['M']} g{x['g']} z{x['zeta']:.0f} @{x['epoch']//1000}k" for x in r['path']),'| best',tuple(r['opt'].values()))
