"""Reads one or more arms4 / arms5 result files. Per arm: how many populations ever stored information, where those ended, whether that is the best code for the set,
when the last change of letters or length happened, and how the end depends on the share of messages kept when the length changes."""
import json, sys, statistics as st
from collections import Counter
R=[r for f in sys.argv[1:] for r in json.load(open(f))]; arms=list(dict.fromkeys(r['arm'] for r in R)); med=lambda v:round(st.median(v),2) if v else None
code=lambda q:(q['A'],q['L']); stored=lambda r:r['end']['zeta']>=2; kept=lambda r:r['p'].get('chi',r['p'].get('chiL'))
def lastchange(r):
    t=0
    for a,b in zip(r['path'],r['path'][1:]):
        if code(a)!=code(b): t=b['epoch']
    return t/1000
for arm in arms:
    X=[r for r in R if r['arm']==arm]; up=[r for r in X if stored(r)]; n=len(up); L=Counter(r['end']['L'] for r in up); c=Counter(code(r['end']) for r in up)
    print(f"{arm:10s} stored information {n}/{len(X)} | ended at 4x3 {c[4,3]}/{n} | L=1 {L[1]}, L=2 {L[2]}, L=3 {L[3]}, L>=4 {sum(v for k,v in L.items() if k>=4)} | A x L",[(f'{a}x{l}',v) for (a,l),v in c.most_common(8)],
          '| 4x3 is best in',sum(code(r['opt'])==(4,3) for r in up),'| ended at the best code',sum(code(r['end'])==code(r['opt']) for r in up),'| median relative fitness',med([r['fitness'] for r in up]),
          '| last change of A or L, median and max (thousand epochs)',med([lastchange(r) for r in up]),max([lastchange(r) for r in up],default=None),'| most grid points filled',max(r['occupied'] for r in X))
S=[r for r in R if r['arm'] in ('soup','soup@0') and stored(r)]
print('\nsoup runs that stored information, by share of messages kept when the length changes (end length; best length in brackets):')
for lo,hi in ((0,.25),(.25,.5),(.5,.75),(.75,1.01)):
    q=[r for r in S if lo<=kept(r)<hi]; print(f'  kept {lo:.2f}-{min(hi,1):.2f}: {len(q):2d} runs, end',dict(sorted(Counter(r['end']['L'] for r in q).items())),'(',dict(sorted(Counter(r['opt']['L'] for r in q).items())),')')
first=[next((code(q) for q in r['path'] if q['zeta']>=2),None) for r in S]; print('code in use when stored information first shows (soup):',Counter(first).most_common(8))
by={a:{r['seed']:r for r in R if r['arm']==a} for a in arms}
print('\nsame sets compared, only sets that stored information in both arms:')
for a,b in [(x+t,y+t) for t in ('','@0') for x,y in (('soup','nobarrier'),('soup','keep0'),('soup','keep1'),('soup','fixed3'),('soup','nopath'),('keep0','fixed3'))]:
    if a in by and b in by:
        s=[k for k in by[a] if k in by[b] and stored(by[a][k]) and stored(by[b][k])]; f=lambda r:code(r['end'])==(4,3)
        print(f'  {a} / {b}: {len(s)} sets; 4x3 in {sum(f(by[a][k]) for k in s)} / {sum(f(by[b][k]) for k in s)}; only in {a} {sum(f(by[a][k]) and not f(by[b][k]) for k in s)}, only in {b} {sum(f(by[b][k]) and not f(by[a][k]) for k in s)}')
A=[r for r in R if r['arm'] in ('soup','soup@0') and code(r['end'])==(4,3) and stored(r)]; print('soup arrivals at 4x3 (thousand epochs):',sorted(lastchange(r) for r in A))
