"""Second reading of results, after the review of the draft. (1) The luck scan counted a path to 90% of the best of SOME code; here a path counts only if that code reaches at least half of the best of all
codes, the same yardstick as 'climbed' in arms.py. (2) Which part of the rule x = P1/P2 does the predicting. (3) 3 x 4 against 4 x 3 with and without the penalty for an odd number of letters.
Usage: python yardstick.py <jumps.json> <arms.json>"""
import sys, json
from ladder import *
from rule import number, auc
J=json.load(open(sys.argv[1])); A=json.load(open(sys.argv[2])); ix=lambda G,v:int(np.abs(G-v).argmin())
print('1. share of 1000 sets open in steps of 5 / within 40 parts: any code | a code that reaches half of the best of all')
strict={}
for v in dict.fromkeys(r['variant'] for r in J):
    R=[r for r in J if r['variant']==v]; a=[]; b=[]
    for r in R:
        C=list(r['codes'].values()); top=max((c['top'] for c in C),default=1); a.append(min((c['luck'] for c in C),default=9999)); b.append(min((c['luck'] for c in C if c['top']>=.5*top),default=9999))
        if v=='main': strict[r['seed']]=b[-1]
    f=lambda x,k:f'{100*np.mean(np.array(x)<=k):.0f}%'; print(f'   {v:18s} {f(a,5)} {f(a,40)} | {f(b,5)} {f(b,40)}')
print('2. runs: climbed, by whether the set has a strict path; chance that a random success ranks higher by x, by P1 alone, by 1/P2 alone')
for arm in [a for a in dict.fromkeys(r['arm'] for r in A) if not a.startswith('from')]:
    R=[r for r in A if r['arm']==arm and r['end']['A']]; Y=[r['end']['w']>.5*r['best']['G'] for r in R]; C=[r['end']['c']>0 for r in R]; s=[strict[r['seed']]<=5 for r in R]; X=[];P1=[];P2=[]
    for r in R:
        p=draw(r['seed']); top=tables(p)[2]; f=next(x for x in r['path'] if x['A']); m=f['A'] if f['L']==1 else min(top[ix(AS,f['A']),ix(LS,f['L'])],p['M0']); P2.append(p['dc']*phi(p['Mtop'],p)/phi(float(m),p)/math.log(10)); X.append(number(p,f['A'],f['L'],top)); P1.append(X[-1]*P2[-1])
    if sum(C)<2: continue
    print(f'   {arm:8s} with strict path {sum(s)}: climbed {sum(y for y,t in zip(Y,s) if t)} | without {len(R)-sum(s)}: climbed {sum(y for y,t in zip(Y,s) if not t)} | climbed: x {auc(X,Y):.2f} P1 {auc(P1,Y):.2f} 1/P2 {auc([1/q for q in P2],Y):.2f} | copier: x {auc(X,C):.2f} P1 {auc(P1,C):.2f} 1/P2 {auc([1/q for q in P2],C):.2f}')
print('3. best 3x4 over best 4x3, 120 sets'); seeds=list(dict.fromkeys(r['seed'] for r in A))
for odd in (None,1.0):
    q=[]; b=[]
    for s in seeds:
        p=draw(s); p['odd']=p['odd'] if odd is None else odd; ka,Q,M=tables(p); t=(ka*Q).max((0,1,2)); q.append(t[1,3]/t[2,2]); i=np.unravel_index(t.argmax(),t.shape); b.append(f'{AS[i[0]]}x{LS[i[1]]}')
    q=np.array(q); from collections import Counter; print('   penalty','as drawn' if odd is None else 'removed','| 3x4 ahead in',int((q>1).sum()),'by >1% in',int((q>1.01).sum()),'by >5% in',int((q>1.05).sum()),'| behind by >1% in',int((q<.99).sum()),'| median difference, absolute',round(float(np.median(np.abs(q-1))),4),'| best of all',Counter(b).most_common(5))
