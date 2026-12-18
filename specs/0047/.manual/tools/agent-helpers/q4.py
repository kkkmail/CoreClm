import json
from collections import Counter
R=json.load(open('arms5_cost.json'))
dead=lambda r:r['end']['epoch']==0
for a in dict.fromkeys(r['arm'] for r in R):
    X=[r for r in R if r['arm']==a]; d={r['seed'] for r in X if dead(r)}; st=[r for r in X if r['end']['zeta']>=2]
    print(a,'died before epoch 12000:',len(d),'alive',len(X)-len(d),'stored',len(st),'dead and stored',sum(r['seed'] in d for r in st), 'end epochs',Counter(r['end']['epoch'] for r in X).most_common(3))
X=[r for r in R if r['arm']=='soup@0']
# does word length ever shrink on the soup path
n=0
for r in X:
    L=[q['L'] for q in r['path']]
    if any(b<a for a,b in zip(L,L[1:])): n+=1
print('soup@0 runs where the leading length shrank',n)
R2=json.load(open('arms5.json')); X=[r for r in R2 if r['arm']=='soup']; print('full cost dead',sum(dead(r) for r in X))
