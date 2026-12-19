"""Tables from jumps.json for the proposal: share of sets whose easiest code needs at most 5 or 40 parts at once, where the largest jump sits, and the number of letters and word length of
the easiest code among the sets that are open (at most 5)."""
import json, sys, numpy as np
from collections import Counter, defaultdict
D=defaultdict(list); [D[r['variant']].append(r) for r in json.load(open(sys.argv[1]))]
print('variant, open (<=5), within 40, of all sets; among the closed ones (>5) the largest jump starts from the soup; letters and word length of the easiest code of the open ones')
for v,R in D.items():
    E=[min(r['codes'].items(),key=lambda kv:(kv[1]['luck'],-kv[1]['top'])) if r['codes'] else None for r in R]; L=np.array([e[1]['luck'] if e else 10**6 for e in E]); o=[e for e in E if e and e[1]['luck']<=5]; c=[e for e in E if e and e[1]['luck']>5]
    s=lambda k:Counter(int(e[0].split('x')[k]) for e in o); pc=lambda C:{k:f'{100*x/len(o):.0f}%' for k,x in sorted(C.items())}
    print(f"{v:18s} {100*(L<=5).mean():3.0f}% {100*(L<=40).mean():3.0f}% | closed at the first step {100*np.mean([e[1]['frm'][:3]==[0,0,0] for e in c]):3.0f}% | letters {pc(s(0))} | length {pc(s(1))}")
R=D['main']; best=Counter(max(r['codes'].items(),key=lambda kv:kv[1]['top'])[0] for r in R); print('\nmain: best code ignoring history',[(k,f'{100*x/len(R):.1f}%') for k,x in best.most_common(9)])
P=lambda k:np.array([r['p'][k] for r in R]); L=np.array([min(c['luck'] for c in r['codes'].values()) for r in R]); rk=lambda x:np.argsort(np.argsort(x)).astype(float); RL=np.array([np.mean(np.where(np.sort(L)==x)[0]) for x in L])
print('main: rank correlation of the luck needed with each parameter',sorted([(round(float(np.corrcoef(RL,rk(P(k)))[0,1]),2),k) for k in R[0]['p'] if len(set(P(k)))>1],key=lambda t:-abs(t[0]))[:9])
